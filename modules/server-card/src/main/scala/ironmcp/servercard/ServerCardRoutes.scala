package ironmcp
package servercard

import cats.Applicative
import cats.data.{Kleisli, OptionT}
import cats.syntax.all.*
import io.circe.Encoder
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.EndpointPath
import org.http4s.*
import org.http4s.headers.{Accept, `Content-Length`, `Content-Type`}
import org.typelevel.ci.CIString

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest

/** http4s routes for serving MCP Server Cards (`GET <streamable-http-url>/server-card`)
  * and AI Catalogs (`GET /.well-known/ai-catalog.json`).
  *
  * Implements the normative HTTP requirements from `modelcontextprotocol/ext-server-card`
  * (`docs/discovery.md`):
  *   - `application/mcp-server-card+json` media type (with `Accept` negotiation to `application/json`)
  *   - Deterministic SHA-256 `ETag` and RFC 9110 `If-None-Match` -> `304 Not Modified`
  *   - Configurable `Cache-Control` (default `public, max-age=3600`)
  *   - CORS headers enabled by default (`Access-Control-Allow-Origin: *`,
  *     `Access-Control-Allow-Methods: GET, HEAD`,
  *     `Access-Control-Allow-Headers: Accept, Content-Type, If-None-Match`,
  *     `Access-Control-Expose-Headers: ETag`)
  *   - `GET` and `HEAD` support, `OPTIONS` preflight when CORS is enabled, `405` on all other methods
  */
object ServerCardRoutes:

  val ServerCardMediaType: MediaType = new MediaType("application", "mcp-server-card+json")
  val AiCatalogMediaType: MediaType  = new MediaType("application", "ai-catalog+json")

  private val ETagHeader: CIString            = CIString("ETag")
  private val IfNoneMatchHeader: CIString     = CIString("If-None-Match")
  private val CacheControlHeader: CIString    = CIString("Cache-Control")
  private val VaryHeader: CIString            = CIString("Vary")
  private val AllowHeader: CIString           = CIString("Allow")
  private val AllowOriginHeader: CIString     = CIString("Access-Control-Allow-Origin")
  private val AllowMethodsHeader: CIString    = CIString("Access-Control-Allow-Methods")
  private val AllowHeadersHeader: CIString    = CIString("Access-Control-Allow-Headers")
  private val ExposeHeadersHeader: CIString   = CIString("Access-Control-Expose-Headers")
  private val AcceptHeader: CIString          = CIString("Accept")

  final case class Config(
      path: EndpointPath = ServerCardExtension.DefaultCardPath,
      cacheControl: String = ServerCardExtension.DefaultCacheControl,
      cors: Boolean = true,
      allowOrigin: String = "*"
  )

  object Config:
    /** Derives the recommended `<streamable-http-path>/server-card` route path from an
      * MCP Streamable HTTP endpoint path (e.g., `/mcp` -> `/mcp/server-card`).
      */
    def forMcpPath(
        mcpPath: EndpointPath,
        cacheControl: String = ServerCardExtension.DefaultCacheControl,
        cors: Boolean = true,
        allowOrigin: String = "*"
    ): Config =
      val base    = (mcpPath: String).stripSuffix("/")
      val rawPath = s"$base${ServerCardExtension.DefaultCardSuffix}"
      // `rawPath` always starts with `/` because either `base` starts with `/` or `base` is empty
      // and `DefaultCardSuffix` starts with `/`.
      val cardPath = rawPath.assume[StartWith["/"] & Not[Empty]]
      Config(path = cardPath, cacheControl = cacheControl, cors = cors, allowOrigin = allowOrigin)

  /** Computes a deterministic strong HTTP `ETag` (`"<sha256-hex>"`) from serialized payload bytes. */
  def computeEtag(bytes: Array[Byte]): String =
    val digest = MessageDigest.getInstance("SHA-256").digest(bytes)
    val sb     = new StringBuilder(digest.length * 2 + 2)
    val _      = sb.append('"')
    var i      = 0
    while i < digest.length do
      val b = digest(i) & 0xff
      val _ = sb.append(Character.forDigit((b >>> 4) & 0xf, 16))
      val _ = sb.append(Character.forDigit(b & 0xf, 16))
      i += 1
    val _ = sb.append('"')
    sb.toString

  /** Splits a comma-separated `If-None-Match` header value into individual entity-tag tokens,
    * preserving commas inside quoted opaque-tags.
    */
  private[servercard] def splitEntityTags(headerValue: String): List[String] =
    val out      = List.newBuilder[String]
    val current  = new StringBuilder
    var inQuotes = false
    var escaped  = false
    var i        = 0
    while i < headerValue.length do
      val ch = headerValue.charAt(i)
      if escaped then
        val _ = current.append(ch)
        escaped = false
      else if ch == '\\' && inQuotes then
        val _ = current.append(ch)
        escaped = true
      else if ch == '"' then
        inQuotes = !inQuotes
        val _ = current.append(ch)
      else if ch == ',' && !inQuotes then
        val token = current.toString.trim
        if token.nonEmpty then out += token
        current.clear()
      else
        val _ = current.append(ch)
      i += 1
    val tail = current.toString.trim
    if tail.nonEmpty then out += tail
    out.result()

  private def stripWeakPrefix(tag: String): String =
    if tag.startsWith("W/") then tag.substring(2) else tag

  /** RFC 9110 §13.1.2 weak comparison for `If-None-Match`. */
  def etagMatches(ifNoneMatchHeader: String, currentEtag: String): Boolean =
    val normalizedCurrent = stripWeakPrefix(currentEtag.trim)
    splitEntityTags(ifNoneMatchHeader).exists { token =>
      token == "*" || stripWeakPrefix(token) == normalizedCurrent
    }

  private def requestMatchesEtag[F[_]](request: Request[F], currentEtag: String): Boolean =
    request.headers.get(IfNoneMatchHeader).exists { nel =>
      nel.toList.exists(h => etagMatches(h.value, currentEtag))
    }

  private def negotiateMediaType[F[_]](request: Request[F], primary: MediaType): Option[MediaType] =
    if request.headers.get(AcceptHeader).isEmpty then Some(primary)
    else
      request.headers.get[Accept] match
        case None => Some(primary)
        case Some(accept) =>
          val ranges = accept.values.toList
          val primaryQ = ranges
            .filter(_.mediaRange.satisfiedBy(primary))
            .map(_.qValue.thousandths)
            .maxOption
            .getOrElse(0)
          val jsonQ = ranges
            .filter(_.mediaRange.satisfiedBy(MediaType.application.json))
            .map(_.qValue.thousandths)
            .maxOption
            .getOrElse(0)
          if primaryQ <= 0 && jsonQ <= 0 then None
          else if primaryQ >= jsonQ then Some(primary)
          else Some(MediaType.application.json)

  private def corsHeaders(config: Config): List[Header.Raw] =
    if !config.cors then Nil
    else
      List(
        Header.Raw(AllowOriginHeader, config.allowOrigin),
        Header.Raw(AllowMethodsHeader, "GET, HEAD"),
        Header.Raw(AllowHeadersHeader, "Accept, Content-Type, If-None-Match"),
        Header.Raw(ExposeHeadersHeader, "ETag")
      )

  private def commonHeaders(etag: String, config: Config): List[Header.Raw] =
    val base = List(
      Header.Raw(ETagHeader, etag),
      Header.Raw(VaryHeader, "Accept")
    )
    val cc = Option.when(config.cacheControl.nonEmpty)(Header.Raw(CacheControlHeader, config.cacheControl)).toList
    base ++ cc ++ corsHeaders(config)

  private def serveBytes[F[_]](
      request: Request[F],
      bytes: Array[Byte],
      etag: String,
      primaryMediaType: MediaType,
      config: Config
  ): Response[F] =
    request.method match
      case org.http4s.Method.GET | org.http4s.Method.HEAD =>
        negotiateMediaType(request, primaryMediaType) match
          case None =>
            Response[F](Status.NotAcceptable)
              .putHeaders(Header.Raw(VaryHeader, "Accept") :: corsHeaders(config))
          case Some(mediaType) =>
            if requestMatchesEtag(request, etag) then
              Response[F](Status.NotModified)
                .putHeaders(commonHeaders(etag, config))
            else
              val base = Response[F](Status.Ok)
                .withContentType(`Content-Type`(mediaType))
                .putHeaders(commonHeaders(etag, config))
                .putHeaders(`Content-Length`.unsafeFromLong(bytes.length.toLong))
              if request.method == org.http4s.Method.HEAD then base
              else base.withBodyStream(fs2.Stream.chunk(fs2.Chunk.array(bytes)))

      case org.http4s.Method.OPTIONS if config.cors =>
        Response[F](Status.NoContent).putHeaders(corsHeaders(config))

      case _ =>
        Response[F](Status.MethodNotAllowed)
          .putHeaders(Header.Raw(AllowHeader, "GET, HEAD") :: corsHeaders(config))

  private def encodeDocument[A: Encoder](doc: A): (Array[Byte], String) =
    val bytes = doc.asJson.noSpaces.getBytes(UTF_8)
    (bytes, computeEtag(bytes))

  /** Serves a static [[ServerCard]] at `config.path` (default `/mcp/server-card`).
    *
    * Serializes the card and computes its `ETag` once at route construction time.
    */
  def routes[F[_]: Applicative](card: ServerCard, config: Config = Config()): HttpRoutes[F] =
    val (bytes, etag) = encodeDocument(card)
    val targetPath    = config.path: String
    Kleisli { (request: Request[F]) =>
      if request.uri.path.renderString != targetPath then OptionT.none
      else OptionT.liftF(Applicative[F].pure(serveBytes(request, bytes, etag, ServerCardMediaType, config)))
    }

  /** Serves a dynamically loaded [[ServerCard]] (e.g., when webhook signing keys rotate
    * at runtime), recomputing the `ETag` from each loaded card.
    */
  def dynamicRoutes[F[_]: Applicative](loadCard: F[ServerCard], config: Config = Config()): HttpRoutes[F] =
    val targetPath = config.path: String
    Kleisli { (request: Request[F]) =>
      if request.uri.path.renderString != targetPath then OptionT.none
      else
        OptionT.liftF {
          loadCard.map { card =>
            val (bytes, etag) = encodeDocument(card)
            serveBytes(request, bytes, etag, ServerCardMediaType, config)
          }
        }
    }

  /** Serves a static [[AiCatalog]] at `/.well-known/ai-catalog.json` (or `config.path`)
    * with media type `application/ai-catalog+json`, `ETag`, `Cache-Control`, and CORS.
    */
  def aiCatalogRoutes[F[_]: Applicative](
      catalog: AiCatalog,
      config: Config = Config(path = ServerCardExtension.WellKnownAiCatalogPath)
  ): HttpRoutes[F] =
    val (bytes, etag) = encodeDocument(catalog)
    val targetPath    = config.path: String
    Kleisli { (request: Request[F]) =>
      if request.uri.path.renderString != targetPath then OptionT.none
      else OptionT.liftF(Applicative[F].pure(serveBytes(request, bytes, etag, AiCatalogMediaType, config)))
    }
