package ironmcp
package events
package http

import cats.Applicative
import cats.effect.{Concurrent, Resource, Sync}
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.`Content-Type`
import org.typelevel.ci.CIString

import java.net.URI
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{KeyFactory, KeyPair, KeyPairGenerator, PrivateKey, PublicKey, Signature}
import java.security.spec.X509EncodedKeySpec
import java.util.Base64
import scala.util.Try

/** Outbound [[WebhookTransport]] backed by [[SsrfGuard]] for production HTTPS delivery
  * and http4s `Client` / `HttpApp` factories for hermetic offline testing.
  */
object HttpWebhookTransport:

  /** Builds a `/.well-known/mcp-webhook-receiver.json` URL for an HTTPS origin,
    * rejecting non-`https://` schemes, userinfo, and path/query injection.
    */
  private[http] def wellKnownUrl(origin: String): Either[WebhookErrorCategory, String] =
    val trimmed = origin.trim
    val candidate =
      if trimmed.contains("://") then
        if trimmed.toLowerCase(java.util.Locale.ROOT).startsWith("https://") then
          trimmed.stripSuffix("/") + EventsExtension.WellKnownReceiverPath
        else ""
      else if trimmed.nonEmpty then
        "https://" + trimmed.stripSuffix("/") + EventsExtension.WellKnownReceiverPath
      else ""

    if candidate.isEmpty then Left(WebhookErrorCategory.ConnectionRefused)
    else
      Try(new URI(candidate)).toEither.left.map(_ => WebhookErrorCategory.ConnectionRefused).flatMap { uri =>
        val valid =
          Option(uri.getScheme).exists(_.equalsIgnoreCase("https")) &&
            Option(uri.getHost).exists(_.nonEmpty) &&
            Option(uri.getRawUserInfo).isEmpty &&
            Option(uri.getRawPath).contains(EventsExtension.WellKnownReceiverPath) &&
            Option(uri.getRawQuery).isEmpty &&
            Option(uri.getRawFragment).isEmpty
        if valid then Right(uri.toASCIIString)
        else Left(WebhookErrorCategory.ConnectionRefused)
      }

  /** Production SSRF-hardened [[WebhookTransport]] backed by [[SsrfGuard]]. */
  def apply[F[_]: Sync](config: SsrfGuard.Config[F]): WebhookTransport[F] = new WebhookTransport[F]:

    def post(
        url: WebhookUrl,
        headers: List[(String, String)],
        body: Array[Byte]
    ): F[Either[WebhookErrorCategory, WebhookHttpResponse]] =
      val hasContentType = headers.exists((k, _) => k.equalsIgnoreCase("Content-Type"))
      val effectiveHeaders =
        if hasContentType then headers
        else ("Content-Type" -> "application/json") :: headers
      SsrfGuard.execute("POST", url: String, effectiveHeaders, Some(body), config)

    def getWellKnown(origin: String): F[Either[WebhookErrorCategory, WebhookHttpResponse]] =
      wellKnownUrl(origin) match
        case Left(cat) => Sync[F].pure(Left(cat))
        case Right(url) =>
          SsrfGuard
            .execute("GET", url, List("Accept" -> "application/json"), None, config)
            .map(_.flatMap(SsrfGuard.requireSuccess))

  /** Default SSRF-hardened [[WebhookTransport]] using JVM DNS resolution and strict public-IP filtering. */
  def default[F[_]: Sync]: WebhookTransport[F] = apply(SsrfGuard.Config[F]())

  /** Offline / test [[WebhookTransport]] backed by an http4s [[Client]].
    *
    * Still enforces `https://`, refuses `3xx` redirects without following, bounds response
    * body reads to `maxResponseBytes`, sanitizes `4xx`/`5xx` bodies/headers, and categorizes
    * failures strictly into [[WebhookErrorCategory]].
    */
  def fromClient[F[_]](
      client: Client[F],
      maxResponseBytes: Int = 65536
  )(using F: Concurrent[F]): WebhookTransport[F] = new WebhookTransport[F]:

    private def runRequest(req: Request[F], require2xx: Boolean): F[Either[WebhookErrorCategory, WebhookHttpResponse]] =
      client
        .run(req)
        .use { resp =>
          val status = resp.status.code
          val hdrMap = resp.headers.headers.map(h => h.name.toString -> h.value).toMap
          if status >= 300 && status < 400 then
            F.pure(Left(WebhookErrorCategory.Http4xx))
          else if status >= 400 && status < 600 then
            if require2xx then F.pure(Left(SsrfGuard.categorizeStatus(status).getOrElse(WebhookErrorCategory.Http5xx)))
            else F.pure(Right(SsrfGuard.sanitizeErrorResponse(status, hdrMap)))
          else if status >= 200 && status < 300 then
            resp.body.take(maxResponseBytes.toLong + 1).compile.to(Array).map { bytes =>
              if bytes.length > maxResponseBytes then Left(WebhookErrorCategory.Http5xx)
              else Right(WebhookHttpResponse(status, bytes, hdrMap))
            }
          else
            F.pure(Left(WebhookErrorCategory.ConnectionRefused))
        }
        .attempt
        .map {
          case Right(res) => res
          case Left(err)  => Left(SsrfGuard.categorizeThrowable(err))
        }

    def post(
        url: WebhookUrl,
        headers: List[(String, String)],
        body: Array[Byte]
    ): F[Either[WebhookErrorCategory, WebhookHttpResponse]] =
      Uri.fromString(url: String) match
        case Right(uri) if uri.scheme.contains(Uri.Scheme.https) =>
          val rawHeaders     = headers.map((k, v) => Header.Raw(CIString(k), v))
          val hasContentType = headers.exists((k, _) => k.equalsIgnoreCase("Content-Type"))
          val baseReq = Request[F](Method.POST, uri)
            .withEntity(body)
          val withCt =
            if hasContentType then baseReq
            else baseReq.withContentType(`Content-Type`(MediaType.application.json))
          runRequest(withCt.putHeaders(rawHeaders), require2xx = false)
        case _ =>
          F.pure(Left(WebhookErrorCategory.ConnectionRefused))

    def getWellKnown(origin: String): F[Either[WebhookErrorCategory, WebhookHttpResponse]] =
      wellKnownUrl(origin) match
        case Left(cat) => F.pure(Left(cat))
        case Right(url) =>
          Uri.fromString(url) match
            case Right(uri) =>
              val req = Request[F](Method.GET, uri).putHeaders(Header.Raw(CIString("Accept"), "application/json"))
              runRequest(req, require2xx = true)
            case Left(_) =>
              F.pure(Left(WebhookErrorCategory.ConnectionRefused))

  /** Offline / test [[WebhookTransport]] backed directly by an in-memory http4s [[HttpApp]]. */
  def fromHttpApp[F[_]: Concurrent](
      app: HttpApp[F],
      maxResponseBytes: Int = 65536
  ): WebhookTransport[F] =
    val client = Client[F] { req =>
      val withHost =
        if req.headers.get(CIString("Host")).isDefined then req
        else req.uri.host.fold(req)(h => req.putHeaders(Header.Raw(CIString("Host"), h.value)))
      Resource.eval(app.run(withHost))
    }
    fromClient(client, maxResponseBytes)

/** Optional Ed25519 asymmetric webhook signer (`v1a,<base64>`) and Server Card JWK helper
  * using the standard JDK `Ed25519` provider (zero external crypto dependencies, zero reflection).
  */
final class Ed25519WebhookSigner(val kid: String, val keyPair: KeyPair):

  def publicKey: PublicKey = keyPair.getPublic

  /** Signs `rawBody` with this signer's Ed25519 private key, returning `"v1a,<base64>"`. */
  def sign(webhookId: WebhookId, timestampSec: Long, rawBody: Array[Byte]): String =
    Ed25519WebhookSigner.sign(keyPair.getPrivate, webhookId, timestampSec, rawBody)

  /** Signs raw webhook bytes for a string `webhookId`, returning `"v1a,<base64>"`. */
  def signRaw(webhookId: String, timestampSec: Long, rawBody: Array[Byte]): String =
    Ed25519WebhookSigner.signRaw(keyPair.getPrivate, webhookId, timestampSec, rawBody)

  /** Public key formatted as an RFC 8037 OKP Ed25519 JWK for the MCP Server Card. */
  def jwk: JsonObject =
    Ed25519WebhookSigner.toJwk(kid, keyPair.getPublic)

  /** Adapter compatible with `WebhookDispatcher.Config.asymmetricSigner`. */
  def asDispatcherSigner[F[_]: Applicative]: (String, Long, Array[Byte]) => F[Option[String]] =
    (webhookId, timestampSec, rawBody) => Applicative[F].pure(Some(signRaw(webhookId, timestampSec, rawBody)))

object Ed25519WebhookSigner:

  /** Standard X.509 SubjectPublicKeyInfo 12-byte ASN.1 prefix for a 32-byte Ed25519 public key. */
  private val Ed25519SpkiPrefix: Array[Byte] =
    Array(0x30, 0x2a, 0x30, 0x05, 0x06, 0x03, 0x2b, 0x65, 0x70, 0x03, 0x21, 0x00).map(_.toByte)

  /** Generates a fresh Ed25519 key pair using the JDK provider. */
  def generateKeyPair(): KeyPair =
    KeyPairGenerator.getInstance("Ed25519").generateKeyPair()

  /** Generates a fresh [[Ed25519WebhookSigner]] with the given JWK key ID (`kid`). */
  def generate(kid: String): Ed25519WebhookSigner =
    new Ed25519WebhookSigner(kid, generateKeyPair())

  private def rawSigningInput(webhookId: String, timestampSec: Long, rawBody: Array[Byte]): Array[Byte] =
    val prefix = s"$webhookId.$timestampSec.".getBytes(UTF_8)
    val out    = new Array[Byte](prefix.length + rawBody.length)
    System.arraycopy(prefix, 0, out, 0, prefix.length)
    System.arraycopy(rawBody, 0, out, prefix.length, rawBody.length)
    out

  private def signPayload(privateKey: PrivateKey, payload: Array[Byte]): String =
    val sig = Signature.getInstance("Ed25519")
    sig.initSign(privateKey)
    sig.update(payload)
    "v1a," + Base64.getEncoder.encodeToString(sig.sign())

  /** Signs `rawBody` using Ed25519, returning `"v1a,<base64>"`. */
  def sign(privateKey: PrivateKey, webhookId: WebhookId, timestampSec: Long, rawBody: Array[Byte]): String =
    signPayload(privateKey, WebhookSigning.signingInput(webhookId, timestampSec, rawBody))

  /** Signs `rawBody` with a string `webhookId` using Ed25519, returning `"v1a,<base64>"`. */
  def signRaw(privateKey: PrivateKey, webhookId: String, timestampSec: Long, rawBody: Array[Byte]): String =
    signPayload(privateKey, rawSigningInput(webhookId, timestampSec, rawBody))

  /** Verifies an Ed25519 signature (`"<base64>"` or `"v1a,<base64>"`) over raw Standard Webhooks signing input. */
  def verifyPayload(publicKey: PublicKey, payload: Array[Byte], signatureB64: String): Boolean =
    val clean = signatureB64.stripPrefix("v1a,")
    Try {
      val sigBytes = Base64.getDecoder.decode(clean)
      val verifier = Signature.getInstance("Ed25519")
      verifier.initVerify(publicKey)
      verifier.update(payload)
      verifier.verify(sigBytes)
    }.getOrElse(false)

  /** Verifies an Ed25519 webhook signature (`"<base64>"` or `"v1a,<base64>"`) over `rawBody`. */
  def verify(
      publicKey: PublicKey,
      webhookId: WebhookId,
      timestampSec: Long,
      rawBody: Array[Byte],
      signatureB64: String
  ): Boolean =
    verifyPayload(publicKey, WebhookSigning.signingInput(webhookId, timestampSec, rawBody), signatureB64)

  /** Builds a `verifyAsymmetric` callback suitable for [[WebhookSigning.verify]] and [[WebhookReceiverRoutes.Config]]. */
  def asymmetricVerifier(publicKeys: List[PublicKey]): (String, Array[Byte]) => Boolean =
    (signatureB64, payload) => publicKeys.exists(key => verifyPayload(key, payload, signatureB64))

  /** Exports an Ed25519 [[PublicKey]] as a JWK (`{"kty":"OKP","crv":"Ed25519","x":"<base64url>","kid":"..."}`)
    * for publishing in Server Card `extensionsInfo["io.modelcontextprotocol/events"].webhooks.signingKeys`.
    */
  def toJwk(kid: String, publicKey: PublicKey): JsonObject =
    val encoded = publicKey.getEncoded
    require(
      encoded != null && encoded.length == Ed25519SpkiPrefix.length + 32 &&
        java.util.Arrays.equals(encoded, 0, Ed25519SpkiPrefix.length, Ed25519SpkiPrefix, 0, Ed25519SpkiPrefix.length),
      s"expected an Ed25519 X.509 public key, got algorithm '${publicKey.getAlgorithm}'"
    )
    val raw32 = java.util.Arrays.copyOfRange(encoded, Ed25519SpkiPrefix.length, encoded.length)
    val x     = Base64.getUrlEncoder.withoutPadding().encodeToString(raw32)
    JsonObject(
      "kty" -> Json.fromString("OKP"),
      "crv" -> Json.fromString("Ed25519"),
      "x"   -> Json.fromString(x),
      "kid" -> Json.fromString(kid)
    )

  /** Parses an RFC 8037 OKP Ed25519 public JWK back into a JDK [[PublicKey]]. */
  def fromJwk(jwk: JsonObject): Either[String, PublicKey] =
    for
      _   <- Either.cond(jwk("d").isEmpty, (), "JWK must not contain private key field 'd'")
      kty <- jwk("kty").flatMap(_.asString).toRight("missing 'kty'")
      _   <- Either.cond(kty == "OKP", (), s"expected kty 'OKP', got '$kty'")
      crv <- jwk("crv").flatMap(_.asString).toRight("missing 'crv'")
      _   <- Either.cond(crv == "Ed25519", (), s"expected crv 'Ed25519', got '$crv'")
      x   <- jwk("x").flatMap(_.asString).toRight("missing 'x'")
      raw <- Try(Base64.getUrlDecoder.decode(x)).toEither.left.map(_ => "invalid base64url in 'x'")
      _   <- Either.cond(raw.length == 32, (), s"Ed25519 'x' must be 32 bytes, got ${raw.length}")
      key <- Try {
               KeyFactory.getInstance("Ed25519").generatePublic(new X509EncodedKeySpec(Ed25519SpkiPrefix ++ raw))
             }.toEither.left.map(err => Option(err.getMessage).getOrElse("failed to decode Ed25519 public key"))
    yield key
