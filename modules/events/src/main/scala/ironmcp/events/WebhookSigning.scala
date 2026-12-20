package ironmcp
package events

import cats.Functor
import cats.effect.std.SecureRandom
import cats.syntax.all.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.NonEmptyString
import ironmcp.server.HmacSha256

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import scala.util.Try

/** Cross-platform Standard Webhooks signing, verification, and ID/challenge generation.
  *
  * Signatures are computed strictly over the raw HTTP body bytes (`webhook-id + "." + webhook-timestamp + "." + rawBody`)
  * using `HmacSha256` from `iron-mcp-core`, so this runs identically on the JVM and Scala Native.
  */
object WebhookSigning:

  val WebhookIdHeader: String        = "webhook-id"
  val WebhookTimestampHeader: String = "webhook-timestamp"
  val WebhookSignatureHeader: String = "webhook-signature"

  /** Builds the exact byte sequence signed by Standard Webhooks:
    * `utf8(webhookId + "." + timestampSec + ".") ++ rawBody`.
    */
  def signingInput(webhookId: WebhookId, timestampSec: Long, rawBody: Array[Byte]): Array[Byte] =
    val prefix = s"${webhookId: String}.$timestampSec.".getBytes(UTF_8)
    val out    = new Array[Byte](prefix.length + rawBody.length)
    System.arraycopy(prefix, 0, out, 0, prefix.length)
    System.arraycopy(rawBody, 0, out, prefix.length, rawBody.length)
    out

  /** Signs `rawBody` with one symmetric secret, returning `"v1,<base64>"`. */
  def sign(secret: WebhookSecret, webhookId: WebhookId, timestampSec: Long, rawBody: Array[Byte]): String =
    val mac = HmacSha256.hmac(secret.rawBytes, signingInput(webhookId, timestampSec, rawBody))
    "v1," + Base64.getEncoder.encodeToString(mac)

  /** Signs `rawBody` with all `secrets` (supporting dual-signing during secret rotation)
    * and appends any `extraSignatures` (such as optional `"v1a,<base64>"` Ed25519 signatures),
    * returning a space-delimited `webhook-signature` header value.
    */
  def signAll(
      secrets: List[WebhookSecret],
      webhookId: WebhookId,
      timestampSec: Long,
      rawBody: Array[Byte],
      extraSignatures: List[String] = Nil
  ): String =
    (secrets.map(sign(_, webhookId, timestampSec, rawBody)) ++ extraSignatures.filter(_.nonEmpty)).mkString(" ")

  /** Verifies a Standard Webhooks `webhook-signature` header against raw HTTP body bytes.
    *
    * Checks that `timestampSec` is within `toleranceSec` of `nowSec` (default 300s) and splits
    * space-delimited signatures:
    *   - When `verifyAsymmetric` is `None`, requires a valid `v1,` HMAC matching at least one secret
    *     in `secrets` (constant-time comparison) and ignores `v1a,` tokens.
    *   - When `verifyAsymmetric` is `Some(check)`, requires **both** a valid `v1,` HMAC (when
    *     `secrets.nonEmpty`) **and** a valid `v1a,` asymmetric signature passing `check`, preserving
    *     server-identity protection even if an HMAC secret leaks.
    */
  def verify(
      secrets: List[WebhookSecret],
      webhookId: WebhookId,
      timestampSec: Long,
      rawBody: Array[Byte],
      signatureHeader: String,
      nowSec: Long,
      toleranceSec: Long = EventsExtension.SignatureTimestampToleranceSeconds,
      verifyAsymmetric: Option[(String, Array[Byte]) => Boolean] = None
  ): Either[String, Unit] =
    val drift = (BigInt(nowSec) - BigInt(timestampSec)).abs
    if drift > BigInt(toleranceSec) then
      Left(s"webhook timestamp outside tolerance (${drift}s > ${toleranceSec}s)")
    else
      val payload = signingInput(webhookId, timestampSec, rawBody)
      val tokens  = signatureHeader.trim.split("\\s+").toList.filter(_.nonEmpty)
      val v1Valid: Boolean =
        if secrets.isEmpty then verifyAsymmetric.isDefined
        else
          tokens.exists { token =>
            token.startsWith("v1,") &&
            Try(Base64.getDecoder.decode(token.stripPrefix("v1,"))).toOption.exists { supplied =>
              secrets.exists { secret =>
                val expected = HmacSha256.hmac(secret.rawBytes, payload)
                constantTimeEquals(expected, supplied)
              }
            }
          }
      val v1aValid: Boolean =
        verifyAsymmetric match
          case None => true
          case Some(check) =>
            tokens.exists(token => token.startsWith("v1a,") && check(token.stripPrefix("v1a,"), payload))
      if v1Valid && v1aValid then Right(()) else Left("webhook signature verification failed")

  /** Constant-time byte array comparison. */
  def constantTimeEquals(a: Array[Byte], b: Array[Byte]): Boolean =
    HmacSha256.constantTimeEquals(a, b)

  /** Constant-time UTF-8 string comparison (for challenge nonces and tokens). */
  def constantTimeEquals(a: String, b: String): Boolean =
    constantTimeEquals(a.getBytes(UTF_8), b.getBytes(UTF_8))

  /** Generates a high-entropy ASCII `[A-Za-z0-9_-]+` `webhook-id`.
    *
    * When `controlType` is supplied (e.g. `"verification"`, `"gap"`, `"terminated"`),
    * formats as `msg_<controlType>_<random>`; otherwise `msg_<random>`.
    */
  def generateWebhookId[F[_]: Functor](random: SecureRandom[F], controlType: Option[String] = None): F[WebhookId] =
    random.nextBytes(16).map { bytes =>
      val token  = Base64.getUrlEncoder.withoutPadding().encodeToString(bytes)
      val prefix = controlType.fold("msg_")(kind => s"msg_${kind}_")
      (prefix + token).assume[WebhookIdC]
    }

  /** Generates a high-entropy single-use verification challenge nonce. */
  def generateChallenge[F[_]: Functor](random: SecureRandom[F]): F[NonEmptyString] =
    random.nextBytes(24).map { bytes =>
      Base64.getUrlEncoder.withoutPadding().encodeToString(bytes).assume[Not[Empty]]
    }
