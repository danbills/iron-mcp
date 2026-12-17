package ironmcp
package events

import cats.effect.IO
import cats.effect.std.SecureRandom
import io.github.iltotore.iron.autoRefine
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8

class WebhookSigningSuite extends CatsEffectSuite:

  private val secretA: WebhookSecret =
    WebhookSecret.fromBytes((0 until 32).map(_.toByte).toArray).fold(fail(_), identity)

  private val secretB: WebhookSecret =
    WebhookSecret.fromBytes((32 until 64).map(_.toByte).toArray).fold(fail(_), identity)

  private val msgId: WebhookId = "msg_test_12345"

  test("Standard Webhooks HMAC-SHA256 signing and verification over raw body bytes"):
    // Known Standard Webhooks vector shape: secret = whsec_<base64(24+ bytes)>, signed = id.ts.body
    val rawBody = """{"eventId":"e1","name":"order.created","timestamp":"2026-12-17T00:00:00Z","data":{"n":1}}""".getBytes(UTF_8)
    val ts      = 1765929600L
    val sig     = WebhookSigning.sign(secretA, msgId, ts, rawBody)

    assert(sig.startsWith("v1,"))
    assertEquals(WebhookSigning.verify(List(secretA), msgId, ts, rawBody, sig, nowSec = ts + 10), Right(()))

    // Modifying even a single whitespace byte in rawBody MUST fail verification
    val tampered = (String(rawBody, UTF_8) + " ").getBytes(UTF_8)
    assert(WebhookSigning.verify(List(secretA), msgId, ts, tampered, sig, nowSec = ts + 10).isLeft)

    // Wrong secret fails
    assert(WebhookSigning.verify(List(secretB), msgId, ts, rawBody, sig, nowSec = ts + 10).isLeft)

  test("dual-signing during secret rotation and optional v1a asymmetric signatures"):
    val rawBody = """{"ok":true}""".getBytes(UTF_8)
    val ts      = 1765929600L
    val header  = WebhookSigning.signAll(List(secretA, secretB), msgId, ts, rawBody, extraSignatures = List("v1a,CUSTOM_SIG"))

    assertEquals(header.split(" ").length, 3)
    assertEquals(WebhookSigning.verify(List(secretA), msgId, ts, rawBody, header, nowSec = ts), Right(()))
    assertEquals(WebhookSigning.verify(List(secretB), msgId, ts, rawBody, header, nowSec = ts), Right(()))

    // Verify v1a callback when symmetric secret does not match
    val asymOk = WebhookSigning.verify(
      secrets = Nil,
      webhookId = msgId,
      timestampSec = ts,
      rawBody = rawBody,
      signatureHeader = header,
      nowSec = ts,
      verifyAsymmetric = (sig, _) => sig == "CUSTOM_SIG"
    )
    assertEquals(asymOk, Right(()))

  test("rejects replay timestamps outside tolerance (>300s)"):
    val rawBody = """{"type":"gap","cursor":null}""".getBytes(UTF_8)
    val ts      = 1765929600L
    val sig     = WebhookSigning.sign(secretA, msgId, ts, rawBody)

    assertEquals(WebhookSigning.verify(List(secretA), msgId, ts, rawBody, sig, nowSec = ts + 300L), Right(()))
    assert(WebhookSigning.verify(List(secretA), msgId, ts, rawBody, sig, nowSec = ts + 301L).isLeft)
    assert(WebhookSigning.verify(List(secretA), msgId, ts, rawBody, sig, nowSec = ts - 301L).isLeft)

  test("constantTimeEquals and SecureRandom webhook-id / challenge generators"):
    assert(WebhookSigning.constantTimeEquals("abc", "abc"))
    assert(!WebhookSigning.constantTimeEquals("abc", "abd"))
    assert(!WebhookSigning.constantTimeEquals("abc", "abcd"))

    for
      rng       <- SecureRandom.javaSecuritySecureRandom[IO]
      eventId   <- WebhookSigning.generateWebhookId(rng)
      verifyId  <- WebhookSigning.generateWebhookId(rng, Some("verification"))
      challenge <- WebhookSigning.generateChallenge(rng)
    yield
      assert((eventId: String).startsWith("msg_"))
      assert((verifyId: String).startsWith("msg_verification_"))
      assert((challenge: String).length >= 32)
      assertNotEquals(eventId: String, verifyId: String)
