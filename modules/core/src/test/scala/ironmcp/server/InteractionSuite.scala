package ironmcp
package server

import io.circe.JsonObject
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*

import scala.concurrent.duration.*

/** RequestStateCodec's refusals, ToolContext's view of the request, and the input-request builders. */
class InteractionSuite extends munit.FunSuite:

  private val key   = Array.tabulate[Byte](32)(_.toByte)
  private val codec = RequestStateCodec.hmac(key)
  private val args  = JsonObject("city" -> "Paris".asJson)

  test("a key shorter than 32 bytes is refused"):
    intercept[IllegalArgumentException](RequestStateCodec.hmac(Array.fill[Byte](31)(1)))

  test("a sealed state opens for the same tool and arguments, in any key order"):
    val sealed_ = codec.seal("weather", JsonObject("a" -> 1.asJson, "b" -> 2.asJson), "step-2")
    assertEquals(codec.open("weather", JsonObject("b" -> 2.asJson, "a" -> 1.asJson), sealed_), Some("step-2"))

  test("a token that is not v2.<payload>.<expiry>.<mac> is refused, including a v1 token"):
    List("step-2", "v1.a.b", "v3.a.1.b", "v2.a.b", "v2.a.1.b.c", "").foreach(t => assertEquals(codec.open("weather", args, t), None, t))

  test("an altered payload, expiry or mac, undecodable base64, another tool or other arguments are refused"):
    val token = codec.seal("weather", args, "step-2")
    val Array(v, payload, expires, mac) = token.split('.'): @unchecked
    val forged = java.util.Base64.getUrlEncoder.withoutPadding.encodeToString("step-9".getBytes)
    assertEquals(codec.open("weather", args, s"$v.$forged.$expires.$mac"), None)
    assertEquals(codec.open("weather", args, s"$v.$payload.${expires.toLong + 3600000}.$mac"), None)
    assertEquals(codec.open("weather", args, s"$v.$payload.soon.$mac"), None)
    assertEquals(codec.open("weather", args, s"$v.$payload.+$expires.$mac"), None)
    assertEquals(codec.open("weather", args, s"$v.$payload.0$expires.$mac"), None)
    assertEquals(codec.open("weather", args, s"$v.$payload.$expires.${mac.reverse}"), None)
    assertEquals(codec.open("weather", args, s"$v.***.$expires.$mac"), None)
    assertEquals(codec.open("weather", args, s"$v.$payload.$expires.***"), None)
    assertEquals(codec.open("news", args, token), None)
    assertEquals(codec.open("weather", JsonObject("city" -> "Rome".asJson), token), None)

  /** A codec whose clock the test moves. */
  private def clocked(ttl: FiniteDuration = 10.seconds) =
    var now   = 1_000_000L
    val codec = RequestStateCodec.hmac(key, ttl, () => now)
    (codec, (millis: Long) => now += millis)

  test("a sealed state opens until its ttl runs out, and never after"):
    val (codec, advance) = clocked()
    val token            = codec.seal("weather", args, "step-2")
    advance(9999)
    assertEquals(codec.open("weather", args, token), Some("step-2"))
    advance(1)
    assertEquals(codec.open("weather", args, token), None)

  test("the default ttl is 15 minutes"):
    var now   = 0L
    val codec = RequestStateCodec.hmac(key, clock = () => now)
    val token = codec.seal("weather", args, "s")
    now = 15.minutes.toMillis - 1
    assertEquals(codec.open("weather", args, token), Some("s"))
    now = 15.minutes.toMillis
    assertEquals(codec.open("weather", args, token), None)

  test("a ttl that is not positive is refused"):
    intercept[IllegalArgumentException](RequestStateCodec.hmac(key, Duration.Zero))
    intercept[IllegalArgumentException](RequestStateCodec.hmac(key, (-1).second))

  test("a state bound to one principal opens only for that principal"):
    val alice = codec.boundTo("alice")
    val token = alice.seal("weather", args, "step-2")
    assertEquals(alice.open("weather", args, token), Some("step-2"))
    assertEquals(codec.boundTo("alice").open("weather", args, token), Some("step-2"))
    assertEquals(codec.boundTo("bob").open("weather", args, token), None)
    assertEquals(codec.open("weather", args, token), None)
    assertEquals(alice.open("weather", args, codec.seal("weather", args, "step-2")), None)

  test("principals cannot be confused by length or an empty name"):
    val token = codec.boundTo("").seal("weather", args, "s")
    assertEquals(codec.open("weather", args, token), None)
    assertEquals(codec.boundTo("-").open("weather", args, token), None)
    assertEquals(codec.boundTo("").open("weather", args, token), Some("s"))
    assertEquals(codec.boundTo("1:a").open("weather", args, codec.boundTo("1").seal("weather", args, "s")), None)

  test("a bound codec keeps the key and the ttl"):
    val (unbound, advance) = clocked()
    val alice              = unbound.boundTo("alice")
    val token              = alice.seal("weather", args, "s")
    assertEquals(RequestStateCodec.hmac(Array.fill[Byte](32)(7)).boundTo("alice").open("weather", args, token), None)
    advance(10000)
    assertEquals(alice.open("weather", args, token), None)

  test("a different key cannot open the state"):
    val other = RequestStateCodec.hmac(Array.fill[Byte](32)(7))
    assertEquals(other.open("weather", args, codec.seal("weather", args, "s")), None)

  test("unprotected passes the state through both ways"):
    assertEquals(RequestStateCodec.unprotected.seal("t", args, "s"), "s")
    assertEquals(RequestStateCodec.unprotected.open("t", args, "s"), Some("s"))

  test("ToolContext shows the request's client capabilities"):
    val caps = ClientCapabilities(roots = Some(JsonObject.empty))
    val ctx  = ToolContext(CallToolParams("t", RequestMeta(LatestProtocolVersion, caps)), None)
    assertEquals(ctx.clientCapabilities, caps)

  test("Sample(params) is a sampling request carrying the params as given"):
    val params = CreateMessageParams(List(SamplingMessage(Role.user, ContentBlock.Text("hi"))), maxTokens = 5)
    val sample = Sample(params)
    assertEquals(sample.method: String, "sampling/createMessage")
    assertEquals(sample.params.map(_.as[CreateMessageParams]), Some(Right(params)))
