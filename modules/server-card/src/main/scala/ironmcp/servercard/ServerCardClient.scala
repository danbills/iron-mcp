package ironmcp
package servercard

import cats.effect.Concurrent
import cats.syntax.all.*
import io.circe.{Decoder, JsonObject, parser}
import org.http4s.*
import org.http4s.client.Client
import org.typelevel.ci.CIString

import java.nio.charset.StandardCharsets.UTF_8

/** Errors raised by [[ServerCardClient]] during URI validation, HTTP retrieval, or decoding. */
enum ServerCardError(message: String) extends RuntimeException(message):
  case InvalidUri(uri: String, reason: String)
      extends ServerCardError(s"invalid server card URI '$uri': $reason")
  case RedirectNotAllowed(uri: Uri, status: Int, location: Option[String])
      extends ServerCardError(
        s"redirect ($status) not allowed when fetching server card from $uri${location.fold("")(l => s" -> $l")}"
      )
  case UnexpectedStatus(uri: Uri, status: Int, body: String)
      extends ServerCardError(s"server card request to $uri failed with HTTP $status")
  case UnexpectedContentType(uri: Uri, contentType: String)
      extends ServerCardError(s"unexpected Content-Type '$contentType' from $uri")
  case BodyTooLarge(uri: Uri, maxBytes: Int)
      extends ServerCardError(s"server card response from $uri exceeded maximum size of $maxBytes bytes")
  case InvalidJson(uri: Uri, detail: String)
      extends ServerCardError(s"invalid server card JSON from $uri: $detail")

/** Result of a conditional or unconditional Server Card fetch. */
enum ServerCardFetchResult:
  case Card(
      card: ServerCard,
      etag: Option[String],
      cacheControl: Option[String],
      sourceUri: Uri
  )
  case NotModified(
      etag: Option[String],
      cacheControl: Option[String]
  )

/** http4s `Client`-backed discovery client for MCP Server Cards (`GET <url>/server-card`)
  * and AI Catalogs (`GET /.well-known/ai-catalog.json`).
  *
  * Enforces the security and caching rules from `modelcontextprotocol/ext-server-card`
  * (`docs/discovery.md`):
  *   - HTTPS required by default (`http://` permitted only on loopback for local development)
  *   - Rejects redirects (`3xx` other than `304`) rather than silently following them across origins
  *   - Caps response body size before buffering into memory
  *   - Sends `Accept: application/mcp-server-card+json, application/json;q=0.9`
  *   - Supports `If-None-Match` ETag revalidation (`304 Not Modified`)
  *   - Provides [[isSameOriginHttps]] and [[trustedExtensionsInfo]] to enforce the same-origin
  *     trust rule for security-sensitive `Remote.extensionsInfo` (webhook signing keys, egress IPs)
  */
object ServerCardClient:

  private val AcceptHeader: CIString       = CIString("Accept")
  private val IfNoneMatchHeader: CIString  = CIString("If-None-Match")
  private val ETagHeader: CIString         = CIString("ETag")
  private val CacheControlHeader: CIString = CIString("Cache-Control")
  private val LocationHeader: CIString     = CIString("Location")

  private val ServerCardAccept: String =
    s"${ServerCardExtension.MediaType: String}, application/json;q=0.9"

  private val AiCatalogAccept: String =
    s"${ServerCardExtension.AiCatalogMediaType: String}, application/json;q=0.9"

  private val LoopbackHosts: Set[String] = Set("localhost", "127.0.0.1", "::1", "[::1]")
  private val ErrorBodyPreviewBytes: Int = 4096

  final case class Config(
      maxBodyBytes: Int = ServerCardExtension.DefaultMaxBodyBytes,
      allowInsecureHttp: Boolean = false,
      allowLoopbackHttp: Boolean = true
  ):
    require(maxBodyBytes > 0, s"maxBodyBytes must be positive, got $maxBodyBytes")

  private def isLoopbackHost(host: String): Boolean =
    LoopbackHosts.contains(host.toLowerCase)

  /** Validates that `uri` has an allowed HTTP/HTTPS scheme, a host, and no embedded userinfo. */
  def validateUri(uri: Uri, config: Config = Config()): Either[ServerCardError, Uri] =
    val raw = uri.renderString
    uri.authority match
      case None =>
        Left(ServerCardError.InvalidUri(raw, "URI must include a host authority"))
      case Some(auth) if auth.userInfo.isDefined =>
        Left(ServerCardError.InvalidUri(raw, "URI must not contain userinfo credentials"))
      case Some(auth) if auth.host.value.isEmpty =>
        Left(ServerCardError.InvalidUri(raw, "URI host must not be empty"))
      case Some(auth) =>
        uri.scheme match
          case Some(s) if s == Uri.Scheme.https =>
            Right(uri)
          case Some(s) if s == Uri.Scheme.http =>
            if config.allowInsecureHttp || (config.allowLoopbackHttp && isLoopbackHost(auth.host.value)) then
              Right(uri)
            else
              Left(ServerCardError.InvalidUri(raw, "HTTPS is required for non-loopback Server Card endpoints"))
          case Some(other) =>
            Left(ServerCardError.InvalidUri(raw, s"unsupported URI scheme '${other.value}'"))
          case None =>
            Left(ServerCardError.InvalidUri(raw, "URI must specify an https (or loopback http) scheme"))

  /** Builds the reserved `<streamable-http-url>/server-card` URI from a Streamable HTTP endpoint URI. */
  def serverCardUri(streamableHttpUrl: Uri, config: Config = Config()): Either[ServerCardError, Uri] =
    validateUri(streamableHttpUrl, config).map { valid =>
      val basePath = valid.path.renderString.stripSuffix("/")
      val cardPath = Uri.Path.unsafeFromString(s"$basePath${ServerCardExtension.DefaultCardSuffix}")
      valid.copy(path = cardPath, query = Query.empty, fragment = None)
    }

  /** Builds the domain-level `/.well-known/ai-catalog.json` URI for an origin URI. */
  def aiCatalogUri(origin: Uri, config: Config = Config()): Either[ServerCardError, Uri] =
    validateUri(origin, config).map { valid =>
      val catalogPath = Uri.Path.unsafeFromString(ServerCardExtension.WellKnownAiCatalogPath: String)
      valid.copy(path = catalogPath, query = Query.empty, fragment = None)
    }

  /** Checks whether `cardSourceUri` and `remoteUri` share the exact same HTTPS origin
    * (scheme `https`, case-insensitive host, and effective port).
    *
    * Per `docs/discovery.md`, security-sensitive `Remote.extensionsInfo` entries (such as
    * webhook signing keys or egress IP ranges) MUST only be trusted when this returns `true`.
    */
  def isSameOriginHttps(cardSourceUri: Uri, remoteUri: Uri): Boolean =
    (cardSourceUri.scheme, remoteUri.scheme, cardSourceUri.authority, remoteUri.authority) match
      case (Some(s1), Some(s2), Some(a1), Some(a2))
          if s1 == Uri.Scheme.https && s2 == Uri.Scheme.https &&
            a1.userInfo.isEmpty && a2.userInfo.isEmpty &&
            a1.host.value.nonEmpty && a2.host.value.nonEmpty =>
        val hostMatches = a1.host.value.equalsIgnoreCase(a2.host.value)
        val portMatches = a1.port.getOrElse(443) == a2.port.getOrElse(443)
        hostMatches && portMatches
      case _ => false

  /** Returns `remote.extensionsInfo` only when `cardSourceUri` is the same HTTPS origin as
    * `resolvedRemoteUri` (or `remote.url` when concrete), enforcing the spec's same-origin rule.
    */
  def trustedExtensionsInfo(
      cardSourceUri: Uri,
      remote: Remote,
      resolvedRemoteUri: Option[Uri] = None
  ): Option[Map[ExtensionKey, JsonObject]] =
    val targetUri = resolvedRemoteUri.orElse(Uri.fromString(remote.url).toOption)
    targetUri match
      case Some(target) if isSameOriginHttps(cardSourceUri, target) => remote.extensionsInfo
      case _                                                        => None

  private def firstHeader[F[_]](response: Response[F], name: CIString): Option[String] =
    response.headers.get(name).map(_.head.value)

  private def readBounded[F[_]](response: Response[F], uri: Uri, maxBytes: Int)(using
      F: Concurrent[F]
  ): F[Array[Byte]] =
    response.body
      .take(maxBytes.toLong + 1L)
      .compile
      .to(Array)
      .flatMap { bytes =>
        if bytes.length > maxBytes then F.raiseError(ServerCardError.BodyTooLarge(uri, maxBytes))
        else F.pure(bytes)
      }

  private def readPreview[F[_]: Concurrent](response: Response[F]): F[String] =
    response.body
      .take(ErrorBodyPreviewBytes.toLong)
      .compile
      .to(Array)
      .map(bytes => new String(bytes, UTF_8))

  private def isAllowedContentType(mediaType: MediaType, primary: MediaType): Boolean =
    mediaType == primary || mediaType == MediaType.application.json

  private def decodeJson[F[_], A: Decoder](uri: Uri, bytes: Array[Byte])(using F: Concurrent[F]): F[A] =
    val text = new String(bytes, UTF_8)
    parser.decode[A](text) match
      case Right(value) => F.pure(value)
      case Left(err)    => F.raiseError(ServerCardError.InvalidJson(uri, err.getMessage))

  /** Fetches an MCP Server Card from an explicit `cardUri` (e.g., from an AI Catalog entry or
    * [[serverCardUri]]). Pass `ifNoneMatch` with a previously received `ETag` to enable
    * `304 Not Modified` revalidation.
    */
  def fetch[F[_]](
      client: Client[F],
      cardUri: Uri,
      ifNoneMatch: Option[String] = None,
      config: Config = Config()
  )(using F: Concurrent[F]): F[ServerCardFetchResult] =
    validateUri(cardUri, config) match
      case Left(err) => F.raiseError(err)
      case Right(validUri) =>
        val headers =
          Header.Raw(AcceptHeader, ServerCardAccept) ::
            ifNoneMatch.map(etag => Header.Raw(IfNoneMatchHeader, etag)).toList
        val request = Request[F](org.http4s.Method.GET, validUri).putHeaders(headers)

        client.run(request).use { response =>
          val etag         = firstHeader(response, ETagHeader)
          val cacheControl = firstHeader(response, CacheControlHeader)

          if response.status == Status.NotModified then
            F.pure(ServerCardFetchResult.NotModified(etag = etag, cacheControl = cacheControl))
          else if response.status.responseClass == Status.Redirection then
            val location = firstHeader(response, LocationHeader)
            F.raiseError(ServerCardError.RedirectNotAllowed(validUri, response.status.code, location))
          else if response.status == Status.Ok then
            response.contentType match
              case Some(ct) if !isAllowedContentType(ct.mediaType, ServerCardRoutes.ServerCardMediaType) =>
                F.raiseError(ServerCardError.UnexpectedContentType(validUri, ct.mediaType.show))
              case _ =>
                readBounded(response, validUri, config.maxBodyBytes)
                  .flatMap(bytes => decodeJson[F, ServerCard](validUri, bytes))
                  .map(card => ServerCardFetchResult.Card(card, etag, cacheControl, validUri))
          else
            readPreview(response).flatMap { body =>
              F.raiseError(ServerCardError.UnexpectedStatus(validUri, response.status.code, body))
            }
        }

  /** Convenience wrapper that derives `<streamable-http-url>/server-card` and fetches the card. */
  def fetchFromEndpoint[F[_]](
      client: Client[F],
      streamableHttpUrl: Uri,
      ifNoneMatch: Option[String] = None,
      config: Config = Config()
  )(using F: Concurrent[F]): F[ServerCardFetchResult] =
    serverCardUri(streamableHttpUrl, config) match
      case Left(err)      => F.raiseError(err)
      case Right(cardUri) => fetch(client, cardUri, ifNoneMatch, config)

  /** Fetches an AI Catalog document (typically `https://{domain}/.well-known/ai-catalog.json`). */
  def fetchCatalog[F[_]](
      client: Client[F],
      catalogUri: Uri,
      config: Config = Config()
  )(using F: Concurrent[F]): F[AiCatalog] =
    validateUri(catalogUri, config) match
      case Left(err) => F.raiseError(err)
      case Right(validUri) =>
        val request = Request[F](org.http4s.Method.GET, validUri)
          .putHeaders(Header.Raw(AcceptHeader, AiCatalogAccept))

        client.run(request).use { response =>
          if response.status.responseClass == Status.Redirection then
            val location = firstHeader(response, LocationHeader)
            F.raiseError(ServerCardError.RedirectNotAllowed(validUri, response.status.code, location))
          else if response.status == Status.Ok then
            response.contentType match
              case Some(ct) if !isAllowedContentType(ct.mediaType, ServerCardRoutes.AiCatalogMediaType) =>
                F.raiseError(ServerCardError.UnexpectedContentType(validUri, ct.mediaType.show))
              case _ =>
                readBounded(response, validUri, config.maxBodyBytes)
                  .flatMap(bytes => decodeJson[F, AiCatalog](validUri, bytes))
          else
            readPreview(response).flatMap { body =>
              F.raiseError(ServerCardError.UnexpectedStatus(validUri, response.status.code, body))
            }
        }
