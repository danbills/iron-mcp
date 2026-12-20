package ironmcp
package auth

import cats.effect.{Async, Resource, Sync}
import cats.syntax.all.*
import fs2.Chunk
import io.circe.*
import io.circe.syntax.*
import ironmcp.protocol.WireCodec
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.headers.{Accept, Location, `Cache-Control`, `Content-Type`}

import java.net.{InetAddress, URI}
import java.nio.charset.StandardCharsets.UTF_8
import javax.net.ssl.SSLContext
import scala.concurrent.duration.*
import scala.util.Try
import scala.util.control.NonFatal

/** A Client ID Metadata Document (`draft-ietf-oauth-client-id-metadata-document-03`):
  * a client's registration, published at an `https` URL that is itself the
  * `client_id`. An authorization server that supports them
  * (`client_id_metadata_document_supported`) fetches it, so the client needs
  * no registration step and no shared secret.
  *
  * Per `draft-03` §5, clients SHOULD advertise supported token endpoint
  * authentication methods via `token_endpoint_auth_methods_supported` (defaulting
  * to `Some(List("none"))` for newly constructed documents). The singular
  * `token_endpoint_auth_method` property is NOT RECOMMENDED in `draft-03` and is
  * retained as `Option[String]` for backwards compatibility with legacy metadata
  * documents.
  */
final case class ClientMetadataDocument(
    client_id: String,
    client_name: String,
    redirect_uris: List[String],
    grant_types: List[String] = List("authorization_code", "refresh_token"),
    response_types: List[String] = List("code"),
    token_endpoint_auth_methods_supported: Option[List[String]] = Some(List("none")),
    token_endpoint_auth_method: Option[String] = None,
    jwks_uri: Option[String] = None,
    jwks: Option[Json] = None,
    client_uri: Option[String] = None,
    logo_uri: Option[String] = None,
    scope: Option[String] = None,
    dpop_bound_access_tokens: Option[Boolean] = None
):
  /** Effective token endpoint authentication methods per `draft-03` §5:
    * uses `token_endpoint_auth_methods_supported` when present, falls back to
    * legacy `token_endpoint_auth_method`, and assumes `List("none")` when
    * neither is present (never the RFC 7591 default `client_secret_basic`).
    */
  def effectiveAuthMethods: List[String] =
    token_endpoint_auth_methods_supported
      .orElse(token_endpoint_auth_method.map(List(_)))
      .getOrElse(List("none"))

  /** Picks an acceptable authentication method shared by this document and
    * an authorization server (`draft-03` §5 / §5.1). Prefers asymmetric methods
    * (such as `private_key_jwt`) over `"none"` when both sides support them,
    * and never selects a shared-secret method.
    */
  def selectAuthMethod(serverSupported: Seq[String]): Option[String] =
    val serverSet = serverSupported.toSet
    val common    = effectiveAuthMethods.filter(m => !ClientMetadataDocument.isDisallowedAuthMethod(m) && serverSet.contains(m))
    common.find(_ != "none").orElse(common.headOption)

  /** The rules a server will check under `draft-ietf-oauth-client-id-metadata-document-03`,
    * checked here first.
    */
  def validate: Either[String, ClientMetadataDocument] =
    val needsRedirect = grant_types.exists(g => g == "authorization_code" || g == "implicit")
    for
      _ <- ClientMetadataDocument.validateClientId(client_id)
      _ <- Either.cond(client_name.trim.nonEmpty, (), "client_name must not be blank")
      _ <- Either.cond(grant_types.nonEmpty, (), "at least one grant type")
      _ <- Either.cond(!needsRedirect || redirect_uris.nonEmpty, (), "at least one redirect URI")
      _ <- ClientMetadataDocument.validateAuthMethods(token_endpoint_auth_methods_supported, token_endpoint_auth_method)
      _ <- Either.cond(!(jwks.isDefined && jwks_uri.isDefined), (), "jwks and jwks_uri must not both be present")
      _ <- Either.cond(
        !effectiveAuthMethods.contains("private_key_jwt") || jwks.isDefined || jwks_uri.isDefined,
        (),
        "private_key_jwt needs jwks or jwks_uri"
      )
      _ <- jwks.traverse_(ClientMetadataDocument.validatePublicJwks)
      _ <- jwks_uri.traverse_(ClientMetadataDocument.validateHttpsUri("jwks_uri", _))
      _ <- client_uri.traverse_(ClientMetadataDocument.validateHttpOrHttpsUri("client_uri", _))
      _ <- logo_uri.traverse_(ClientMetadataDocument.validateHttpOrHttpsUri("logo_uri", _))
    yield this

object ClientMetadataDocument:

  /** Recommended maximum response body size when fetching a Client ID Metadata
    * Document (`draft-03` §10.11: 5 kilobytes).
    */
  val DefaultMaxResponseBytes: Int = 5 * 1024

  /** Shared-secret client authentication methods forbidden in CIMD (`draft-03` §4.1). */
  val DisallowedAuthMethods: Set[String] =
    Set("client_secret_post", "client_secret_basic", "client_secret_jwt")

  private val PrivateJwkParams: Set[String] =
    Set("d", "p", "q", "dp", "dq", "qi", "oth", "k")

  private[auth] def isDisallowedAuthMethod(method: String): Boolean =
    DisallowedAuthMethods.contains(method) || method.startsWith("client_secret_")

  /** Validates a Client Identifier URL per `draft-ietf-oauth-client-id-metadata-document-03` §3.
    *
    * Enforces:
    *   - `https` scheme
    *   - non-empty host, no IP literal
    *   - no userinfo
    *   - non-empty path component other than `/`
    *   - no single-dot or double-dot path segments (including percent-encoded)
    *   - no query component
    *   - no fragment component
    */
  def validateClientId(clientId: String): Either[String, URI] =
    for
      _   <- ResourceIdentity.requireSecure(clientId).filterOrElse(_ => clientId.startsWith("https://"), "client_id must be an https URL")
      uri <- Try(new URI(clientId)).toEither.left.map(_ => "client_id is not a valid URI")
      _   <- Either.cond(uri.getScheme == "https", (), "client_id must use the https scheme")
      host <- Option(uri.getHost).filter(_.nonEmpty).toRight("client_id must have a host")
      _   <- Either.cond(uri.getRawUserInfo == null, (), "client_id must not have userinfo")
      _   <- Either.cond(!isIpLiteral(host), (), "client_id must not use an IP literal")
      _   <- Either.cond(uri.getRawQuery == null, (), "client_id must not have a query")
      _   <- Either.cond(uri.getRawFragment == null, (), "client_id must not have a fragment")
      rawPath = Option(uri.getRawPath).getOrElse("")
      _   <- Either.cond(rawPath.startsWith("/") && rawPath.length > 1, (), "client_id must have a non-root path")
      _   <- Either.cond(!hasDotSegment(rawPath), (), "client_id must not contain dot segments")
    yield uri

  private[auth] def validateAuthMethods(
      supported: Option[List[String]],
      legacy: Option[String]
  ): Either[String, Unit] =
    for
      _ <- supported.traverse_ { methods =>
        for
          _ <- Either.cond(methods.nonEmpty, (), "token_endpoint_auth_methods_supported must not be empty")
          _ <- Either.cond(methods.forall(_.trim.nonEmpty), (), "token_endpoint_auth_methods_supported must not contain blank values")
          _ <- Either.cond(!methods.exists(isDisallowedAuthMethod), (), "a published document cannot use a shared secret")
        yield ()
      }
      _ <- legacy.traverse_ { method =>
        for
          _ <- Either.cond(method.trim.nonEmpty, (), "token_endpoint_auth_method must not be blank")
          _ <- Either.cond(!isDisallowedAuthMethod(method), (), "a published document cannot use a shared secret")
        yield ()
      }
      _ <- (supported, legacy) match
        case (Some(methods), Some(method)) =>
          Either.cond(
            methods.contains(method),
            (),
            "token_endpoint_auth_method must be included in token_endpoint_auth_methods_supported"
          )
        case _ => Right(())
    yield ()

  private[auth] def validatePublicJwks(jwks: Json): Either[String, Unit] =
    jwks.asObject match
      case None => Left("jwks must be a JSON object")
      case Some(obj) =>
        obj("keys") match
          case None => Left("jwks must contain a keys array")
          case Some(keysJson) =>
            keysJson.asArray match
              case None => Left("jwks.keys must be a JSON array")
              case Some(keys) =>
                keys.toList.traverse_ { keyJson =>
                  keyJson.asObject match
                    case None => Left("each jwks key must be a JSON object")
                    case Some(k) =>
                      val isOct           = k("kty").flatMap(_.asString).exists(_.equalsIgnoreCase("oct"))
                      val hasPrivateParam = PrivateJwkParams.exists(param => k(param).exists(!_.isNull))
                      Either.cond(!isOct && !hasPrivateParam, (), "jwks must not contain private or symmetric key material")
                }

  private def validateHttpsUri(field: String, raw: String): Either[String, Unit] =
    for
      uri <- Try(new URI(raw)).toEither.left.map(_ => s"$field is not a valid URI")
      _   <- Either.cond(Option(uri.getScheme).exists(_.equalsIgnoreCase("https")), (), s"$field must use the https scheme")
      _   <- Either.cond(Option(uri.getHost).exists(_.nonEmpty), (), s"$field must have a host")
      _   <- Either.cond(uri.getRawUserInfo == null, (), s"$field must not have userinfo")
      _   <- Either.cond(uri.getRawFragment == null, (), s"$field must not have a fragment")
    yield ()

  private def validateHttpOrHttpsUri(field: String, raw: String): Either[String, Unit] =
    for
      uri <- Try(new URI(raw)).toEither.left.map(_ => s"$field is not a valid URI")
      _ <- Either.cond(
        Option(uri.getScheme).exists(s => s.equalsIgnoreCase("https") || s.equalsIgnoreCase("http")),
        (),
        s"$field must use http or https"
      )
      _ <- Either.cond(Option(uri.getHost).exists(_.nonEmpty), (), s"$field must have a host")
    yield ()

  private[auth] def hasDotSegment(rawPath: String): Boolean =
    rawPath.split("/", -1).exists { segment =>
      val decoded = segment.replace("%2e", ".").replace("%2E", ".")
      decoded == "." || decoded == ".."
    }

  private[auth] def isIpLiteral(host: String): Boolean =
    if host == null || host.isEmpty then true
    else
      val h = host.stripSuffix(".")
      if h.isEmpty || h.startsWith("[") || h.contains(":") then true
      else
        val labels = h.split("\\.", -1)
        labels.nonEmpty && labels.forall { label =>
          label.nonEmpty && (
            label.forall(_.isDigit) ||
              (label.length > 2 && label.regionMatches(true, 0, "0x", 0, 2) &&
                label.drop(2).forall(c => c.isDigit || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')))
          )
        }

  private final case class Cidr(prefix: Array[Byte], bits: Int):
    def matches(addr: Array[Byte]): Boolean =
      if addr.length != prefix.length then false
      else
        val fullBytes = bits / 8
        val remBits   = bits % 8
        var i         = 0
        var eq        = true
        while i < fullBytes && eq do
          if addr(i) != prefix(i) then eq = false
          i += 1
        if !eq then false
        else if remBits == 0 then true
        else
          val mask = (0xff << (8 - remBits)) & 0xff
          (addr(fullBytes) & mask) == (prefix(fullBytes) & mask)

  private def cidr4(a: Int, b: Int, c: Int, d: Int, bits: Int): Cidr =
    Cidr(Array(a.toByte, b.toByte, c.toByte, d.toByte), bits)

  private def cidr6(h0: Int, h1: Int, h2: Int, h3: Int, h4: Int, h5: Int, h6: Int, h7: Int, bits: Int): Cidr =
    Cidr(
      Array(
        ((h0 >>> 8) & 0xff).toByte, (h0 & 0xff).toByte,
        ((h1 >>> 8) & 0xff).toByte, (h1 & 0xff).toByte,
        ((h2 >>> 8) & 0xff).toByte, (h2 & 0xff).toByte,
        ((h3 >>> 8) & 0xff).toByte, (h3 & 0xff).toByte,
        ((h4 >>> 8) & 0xff).toByte, (h4 & 0xff).toByte,
        ((h5 >>> 8) & 0xff).toByte, (h5 & 0xff).toByte,
        ((h6 >>> 8) & 0xff).toByte, (h6 & 0xff).toByte,
        ((h7 >>> 8) & 0xff).toByte, (h7 & 0xff).toByte
      ),
      bits
    )

  /** RFC 6890 / IANA IPv4 Special-Purpose Address Registry non-globally-routable ranges. */
  private val SpecialUseV4: List[Cidr] = List(
    cidr4(0, 0, 0, 0, 8),       // "This network" (RFC 1122)
    cidr4(10, 0, 0, 0, 8),      // Private-Use (RFC 1918)
    cidr4(100, 64, 0, 0, 10),   // Shared Address Space / CGNAT (RFC 6598)
    cidr4(127, 0, 0, 0, 8),     // Loopback (RFC 1122)
    cidr4(169, 254, 0, 0, 16),  // Link-Local & Cloud Metadata (RFC 3927)
    cidr4(172, 16, 0, 0, 12),   // Private-Use (RFC 1918)
    cidr4(192, 0, 0, 0, 24),    // IETF Protocol Assignments (RFC 6890)
    cidr4(192, 0, 2, 0, 24),    // Documentation TEST-NET-1 (RFC 5737)
    cidr4(192, 88, 99, 0, 24),  // Deprecated 6to4 Relay Anycast (RFC 7526)
    cidr4(192, 168, 0, 0, 16),  // Private-Use (RFC 1918)
    cidr4(198, 18, 0, 0, 15),   // Benchmarking (RFC 2544)
    cidr4(198, 51, 100, 0, 24), // Documentation TEST-NET-2 (RFC 5737)
    cidr4(203, 0, 113, 0, 24),  // Documentation TEST-NET-3 (RFC 5737)
    cidr4(224, 0, 0, 0, 4),     // Multicast (RFC 5771)
    cidr4(240, 0, 0, 0, 4)      // Reserved & Limited Broadcast (RFC 1112 / RFC 919)
  )

  private val LoopbackV4: Cidr   = cidr4(127, 0, 0, 0, 8)
  private val Ipv4MappedV6: Cidr = cidr6(0, 0, 0, 0, 0, 0xffff, 0, 0, 96)

  /** RFC 6890 / IANA IPv6 Special-Purpose Address Registry non-globally-routable ranges. */
  private val SpecialUseV6: List[Cidr] = List(
    cidr6(0, 0, 0, 0, 0, 0, 0, 0, 128),          // Unspecified ::/128
    cidr6(0, 0, 0, 0, 0, 0, 0, 1, 128),          // Loopback ::1/128
    cidr6(0, 0, 0, 0, 0, 0, 0, 0, 96),           // Deprecated IPv4-compatible ::/96 (RFC 4291)
    cidr6(0, 0, 0, 0, 0xffff, 0, 0, 0, 96),      // IPv4-translated ::ffff:0:0:0/96 (RFC 2765)
    cidr6(0x0064, 0xff9b, 0, 0, 0, 0, 0, 0, 96), // IPv4-IPv6 Translation 64:ff9b::/96 (RFC 6052)
    cidr6(0x0064, 0xff9b, 1, 0, 0, 0, 0, 0, 48), // Local-Use Translation 64:ff9b:1::/48 (RFC 8215)
    cidr6(0x0100, 0, 0, 0, 0, 0, 0, 0, 64),      // Discard-Only 100::/64 (RFC 6666)
    cidr6(0x2001, 0x0000, 0, 0, 0, 0, 0, 0, 23), // IETF Protocol Assignments 2001::/23 (RFC 2928)
    cidr6(0x2001, 0x0db8, 0, 0, 0, 0, 0, 0, 32), // Documentation 2001:db8::/32 (RFC 3849)
    cidr6(0x2002, 0x0000, 0, 0, 0, 0, 0, 0, 16), // 6to4 2002::/16 (RFC 3056)
    cidr6(0xfc00, 0, 0, 0, 0, 0, 0, 0, 7),       // Unique-Local fc00::/7 (RFC 4193)
    cidr6(0xfe80, 0, 0, 0, 0, 0, 0, 0, 10),      // Link-Local fe80::/10 (RFC 4291)
    cidr6(0xfec0, 0, 0, 0, 0, 0, 0, 0, 10),      // Deprecated Site-Local fec0::/10
    cidr6(0xff00, 0, 0, 0, 0, 0, 0, 0, 8)        // Multicast ff00::/8 (RFC 4291)
  )

  private def isGloballyRoutableV4(bytes: Array[Byte]): Boolean =
    bytes.length == 4 && !SpecialUseV4.exists(_.matches(bytes))

  private def isGloballyRoutableV6(bytes: Array[Byte]): Boolean =
    if bytes.length != 16 then false
    else if Ipv4MappedV6.matches(bytes) then
      isGloballyRoutableV4(Array(bytes(12), bytes(13), bytes(14), bytes(15)))
    else !SpecialUseV6.exists(_.matches(bytes))

  /** Returns `true` iff `addr` is globally routable (not a special-use IPv4/IPv6
    * address under RFC 6890 / `draft-03` §10.7).
    */
  def isGloballyRoutable(addr: InetAddress): Boolean =
    if addr.isAnyLocalAddress ||
      addr.isLoopbackAddress ||
      addr.isLinkLocalAddress ||
      addr.isSiteLocalAddress ||
      addr.isMulticastAddress
    then false
    else
      val bytes = addr.getAddress
      if bytes.length == 4 then isGloballyRoutableV4(bytes)
      else if bytes.length == 16 then isGloballyRoutableV6(bytes)
      else false

  /** Returns `true` iff `addr` is a loopback address (`127.0.0.0/8`, `::1`, or
    * IPv4-mapped loopback).
    */
  def isLoopbackAddress(addr: InetAddress): Boolean =
    if addr.isLoopbackAddress then true
    else
      val bytes = addr.getAddress
      bytes.length == 16 && Ipv4MappedV6.matches(bytes) &&
        LoopbackV4.matches(Array(bytes(12), bytes(13), bytes(14), bytes(15)))

  private[auth] def isAddressAllowed(
      addr: InetAddress,
      allowLoopback: Boolean,
      allowPrivateAddresses: Boolean
  ): Boolean =
    if allowPrivateAddresses then true
    else if isGloballyRoutable(addr) then true
    else allowLoopback && isLoopbackAddress(addr)

  /** Default blocking DNS resolver backed by `InetAddress.getAllByName`. */
  def defaultDnsResolver[F[_]: Sync](host: String): F[List[InetAddress]] =
    Sync[F].blocking(InetAddress.getAllByName(host).toList)

  /** Configuration for [[fetch]] (`draft-03` §6, §10.1, §10.7, §10.11).
    *
    * By default, all RFC 6890 special-use IP addresses (including loopback,
    * RFC 1918 private, link-local / cloud metadata, and ULA) are rejected.
    * Set `allowLoopback = true` only for local development/testing (`draft-03` §10.7).
    */
  final case class FetchConfig[F[_]](
      dnsResolver: String => F[List[InetAddress]],
      allowLoopback: Boolean = false,
      allowPrivateAddresses: Boolean = false,
      maxResponseBytes: Int = DefaultMaxResponseBytes,
      disallowedClientIds: Set[String] = Set.empty
  )

  object FetchConfig:
    def default[F[_]: Sync]: FetchConfig[F] =
      FetchConfig(dnsResolver = defaultDnsResolver[F])

  /** Why fetching a Client ID Metadata Document failed (`draft-03` §6 / §6.1 / §10.7). */
  enum FetchError(message: String) extends Exception(message):
    case InvalidClientId(reason: String)
      extends FetchError(s"invalid client_id URL: $reason")
    case DisallowedClientId(clientId: String)
      extends FetchError(s"client_id '$clientId' is disallowed")
    case DnsResolutionFailed(host: String, reason: String)
      extends FetchError(s"DNS resolution failed for '$host': $reason")
    case DisallowedAddress(host: String, address: String)
      extends FetchError(s"refusing to fetch '$host' resolving to special-use address $address")
    case RedirectNotAllowed(status: Int, location: Option[String])
      extends FetchError(
        s"redirects are not allowed when fetching Client ID Metadata Document (HTTP $status${location.fold("")(l => s" -> $l")})"
      )
    case UnexpectedStatus(status: Int)
      extends FetchError(s"Client ID Metadata Document must be served with HTTP 200 OK (got HTTP $status)")
    case InvalidContentType(contentType: Option[String])
      extends FetchError(s"Client ID Metadata Document must have JSON Content-Type (got ${contentType.getOrElse("none")})")
    case ResponseTooLarge(maxBytes: Int)
      extends FetchError(s"Client ID Metadata Document exceeded maximum size of $maxBytes bytes")
    case MalformedDocument(reason: String)
      extends FetchError(s"malformed Client ID Metadata Document: $reason")
    case ClientIdMismatch(expected: String, actual: String)
      extends FetchError(s"document client_id '$actual' does not match fetched URL '$expected'")
    case InvalidDocument(reason: String)
      extends FetchError(s"invalid Client ID Metadata Document: $reason")
    case NetworkError(reason: String)
      extends FetchError(s"failed to fetch Client ID Metadata Document: $reason")

    /** Per `draft-03` §6.1, distinguishes transient failures (network, DNS, 429/5xx)
      * from terminal failures (malformed, invalid, mismatch, SSRF, 4xx, redirects).
      */
    def isTransient: Boolean = this match
      case NetworkError(_) | DnsResolutionFailed(_, _) => true
      case UnexpectedStatus(s) if s >= 500 || s == 429 => true
      case _                                           => false

  /** Checks that `host` resolves to at least one IP address and that every
    * resolved address satisfies the SSRF policy in `config`.
    */
  def checkHost[F[_]: Async](host: String, config: FetchConfig[F]): F[Either[FetchError, List[InetAddress]]] =
    config
      .dnsResolver(host)
      .attempt
      .map {
        case Left(e) =>
          Left(FetchError.DnsResolutionFailed(host, Option(e.getMessage).getOrElse(e.getClass.getSimpleName)))
        case Right(Nil) =>
          Left(FetchError.DnsResolutionFailed(host, "no addresses resolved"))
        case Right(addrs) =>
          addrs.find(a => !isAddressAllowed(a, config.allowLoopback, config.allowPrivateAddresses)) match
            case Some(blocked) => Left(FetchError.DisallowedAddress(host, blocked.getHostAddress))
            case None          => Right(addrs)
      }

  /** Fetches and validates a Client ID Metadata Document with default SSRF and
    * size limits (`draft-03` §4, §6, §10.7, §10.11).
    */
  def fetch[F[_]: Async](clientId: String): F[Either[FetchError, ClientMetadataDocument]] =
    fetch(clientId, FetchConfig.default[F])

  /** Fetches and validates a Client ID Metadata Document per `draft-03` §4, §6,
    * §10.1, §10.7, and §10.11:
    *   - validates `clientId` syntax before issuing any network call;
    *   - rejects `clientId`s listed in `config.disallowedClientIds`;
    *   - resolves `clientId`'s host and rejects any RFC 6890 special-use IP
    *     unless explicitly permitted by `config`;
    *   - connects only to the addresses it checked, so a second DNS answer
    *     cannot redirect it (DNS rebinding);
    *   - sends `Accept: application/json`;
    *   - refuses all HTTP redirects (`3xx`) and non-`200 OK` statuses;
    *   - requires an `application/json` or `application/<subtype>+json` Content-Type;
    *   - bounds body reads to `config.maxResponseBytes` (5 KiB default);
    *   - verifies exact RFC 3986 §6.2.1 string equality between `doc.client_id`
    *     and `clientId`, then runs [[validate]].
    */
  def fetch[F[_]: Async](clientId: String, config: FetchConfig[F]): F[Either[FetchError, ClientMetadataDocument]] =
    fetchPinned(clientId, config, None)

  private[auth] def fetchPinned[F[_]: Async](
      clientId: String,
      config: FetchConfig[F],
      ssl: Option[SSLContext]
  ): F[Either[FetchError, ClientMetadataDocument]] =
    fetchWith(clientId, config) { (uri, addresses) =>
      Resource.eval(PinnedHttps.get[F](uri, "application/json", addresses, math.max(0, config.maxResponseBytes), ssl))
    }

  @deprecated("The client resolves the host again when it connects, so DNS rebinding can defeat the address check. Use fetch(clientId).", "0.15.1")
  def fetch[F[_]: Async](http: Client[F], clientId: String): F[Either[FetchError, ClientMetadataDocument]] =
    fetchUsing(http, clientId, FetchConfig.default[F])

  @deprecated("The client resolves the host again when it connects, so DNS rebinding can defeat the address check. Use fetch(clientId, config).", "0.15.1")
  def fetch[F[_]: Async](http: Client[F], clientId: String, config: FetchConfig[F]): F[Either[FetchError, ClientMetadataDocument]] =
    fetchUsing(http, clientId, config)

  /** [[fetch]] over any client, which must not follow redirects. Its connection is not pinned: for tests. */
  private[auth] def fetchUsing[F[_]: Async](
      http: Client[F],
      clientId: String,
      config: FetchConfig[F]
  ): F[Either[FetchError, ClientMetadataDocument]] =
    fetchWith(clientId, config) { (uri, _) =>
      Resource.eval(Uri.fromString(uri.toString).liftTo[F]).flatMap { target =>
        http.run(Request[F](Method.GET, target, headers = Headers(Accept(MediaType.application.json))))
      }
    }

  private def fetchWith[F[_]: Async](clientId: String, config: FetchConfig[F])(
      send: (URI, List[InetAddress]) => Resource[F, Response[F]]
  ): F[Either[FetchError, ClientMetadataDocument]] =
    validateClientId(clientId) match
      case Left(reason) => Async[F].pure(Left(FetchError.InvalidClientId(reason)))
      case Right(_) if config.disallowedClientIds.contains(clientId) =>
        Async[F].pure(Left(FetchError.DisallowedClientId(clientId)))
      case Right(uri) =>
        checkHost(uri.getHost, config).flatMap {
          case Left(err) => Async[F].pure(Left(err))
          case Right(addresses) =>
            send(uri, addresses)
              .use(resp => handleResponse(resp, clientId, config.maxResponseBytes))
              .recover { case NonFatal(e) =>
                Left(FetchError.NetworkError(Option(e.getMessage).getOrElse(e.getClass.getSimpleName)))
              }
        }

  private def isJsonContentType(ct: `Content-Type`): Boolean =
    val mt = ct.mediaType
    mt.mainType.equalsIgnoreCase("application") &&
      (mt.subType.equalsIgnoreCase("json") || mt.subType.toLowerCase.endsWith("+json"))

  private def handleResponse[F[_]: Async](
      resp: Response[F],
      expectedClientId: String,
      maxResponseBytes: Int
  ): F[Either[FetchError, ClientMetadataDocument]] =
    if resp.status.responseClass == Status.Redirection then
      val loc = resp.headers.get[Location].map(_.uri.renderString)
      Async[F].pure(Left(FetchError.RedirectNotAllowed(resp.status.code, loc)))
    else if resp.status != Status.Ok then
      Async[F].pure(Left(FetchError.UnexpectedStatus(resp.status.code)))
    else
      resp.headers.get[`Content-Type`] match
        case None =>
          Async[F].pure(Left(FetchError.InvalidContentType(None)))
        case Some(ct) if !isJsonContentType(ct) =>
          Async[F].pure(Left(FetchError.InvalidContentType(Some(s"${ct.mediaType.mainType}/${ct.mediaType.subType}"))))
        case Some(_) =>
          val limit = math.max(0, maxResponseBytes)
          resp.body
            .take(limit.toLong + 1L)
            .compile
            .to(Chunk)
            .map { chunk =>
              if chunk.size > limit then Left(FetchError.ResponseTooLarge(limit))
              else
                val body = new String(chunk.toArray, UTF_8)
                io.circe.parser.decode[ClientMetadataDocument](body) match
                  case Left(err) => Left(FetchError.MalformedDocument(err.getMessage))
                  case Right(doc) =>
                    if doc.client_id != expectedClientId then Left(FetchError.ClientIdMismatch(expectedClientId, doc.client_id))
                    else doc.validate.leftMap(FetchError.InvalidDocument(_))
            }

  private val baseEncoder: Encoder.AsObject[ClientMetadataDocument] = WireCodec.encoder[ClientMetadataDocument]
  private val baseDecoder: Decoder[ClientMetadataDocument]          = WireCodec.decoder[ClientMetadataDocument]

  given Codec.AsObject[ClientMetadataDocument] =
    Codec.AsObject.from(
      Decoder.instance { c =>
        if c.downField("client_secret").succeeded || c.downField("client_secret_expires_at").succeeded then
          Left(DecodingFailure("client_secret and client_secret_expires_at must not be used in a Client ID Metadata Document", c.history))
        else
          baseDecoder(c).map { doc =>
            val pluralField = c.downField("token_endpoint_auth_methods_supported")
            val hasPlural   = pluralField.succeeded
            val pluralNull  = pluralField.focus.exists(_.isNull)
            val hasSingular = c.downField("token_endpoint_auth_method").focus.exists(!_.isNull)
            if pluralNull || (!hasPlural && hasSingular) then
              doc.copy(token_endpoint_auth_methods_supported = None)
            else doc
          }
      },
      baseEncoder
    )

  /** Serves `doc` at the path of its own `client_id`. */
  def routes[F[_]: Async](doc: ClientMetadataDocument): Either[String, HttpRoutes[F]] =
    doc.validate.map { valid =>
      val path = new URI(valid.client_id).getRawPath
      HttpRoutes.of[F] {
        case req if req.method == Method.GET && req.uri.path.renderString == path =>
          Async[F].pure(
            Response[F](Status.Ok)
              .withEntity(valid.asJson)
              .withContentType(`Content-Type`(MediaType.application.json))
              .putHeaders(`Cache-Control`(CacheDirective.`max-age`(1.hour)))
          )
      }
    }
