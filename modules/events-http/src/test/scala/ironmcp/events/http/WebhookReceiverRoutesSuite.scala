package ironmcp
package events
package http

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import io.circe.{Json, JsonObject, parser}
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.{ErrorCode, JsonRpcError}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.typelevel.ci.CIString

import java.nio.charset.StandardCharsets.UTF_8

class WebhookReceiverRoutesSuite extends CatsEffectSuite:

  private val secretA: WebhookSecret =
    WebhookSecret.fromBytes(Array.tabulate[Byte](32)(i => (i + 1).toByte)).fold(msg => fail(msg), identity)

  private val secretB: WebhookSecret =
    WebhookSecret.fromBytes(Array.tabulate[Byte](32)(i => (i + 101).toByte)).fold(msg => fail(msg), identity)

  private val secretWrong: WebhookSecret =
    WebhookSecret.fromBytes(Array.tabulate[Byte](32)(i => (i + 201).toByte)).fold(msg => fail(msg), identity)

  private val sampleEvent: EventOccurrence = EventOccurrence(
    eventId = "evt_001",
    name = "order.created",
    timestamp = "2026-12-17T12:00:00Z",
    data = JsonObject("orderId" -> Json.fromString("ord-42")),
    cursor = Some("cur-1")
  )

  private def signedPost(
      path: Uri,
      subId: String,
      webhookId: WebhookId,
      ts: Long,
      rawBody: Array[Byte],
      sigHeader: String
  ): Request[IO] =
    Request[IO](Method.POST, path)
      .withEntity(rawBody)
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders(
        Header.Raw(CIString(WebhookSigning.WebhookIdHeader), webhookId: String),
        Header.Raw(CIString(WebhookSigning.WebhookTimestampHeader), ts.toString),
        Header.Raw(CIString(WebhookSigning.WebhookSignatureHeader), sigHeader),
        Header.Raw(CIString(EventsExtension.SubscriptionIdHeader), subId)
      )

  private def nowSecIO: IO[Long] = IO.realTime.map(_.toSeconds)

  test("verification handshake verifies against pending secret, echoes challenge, notifies binding, and does not forward to handler"):
    for
      now        <- nowSecIO
      lookup     <- SecretLookup.inMemory[IO]
      _          <- lookup.addPending(secretA)
      _          <- lookup.addPending(secretB)
      bound      <- Ref.of[IO, List[(String, WebhookSecret)]](Nil)
      delivered  <- Ref.of[IO, List[ReceivedWebhook]](Nil)
      config = WebhookReceiverRoutes.Config[IO](
                 onVerificationBound = Some((subId, sec) => bound.update(_ :+ (subId, sec)) *> lookup.bind(subId, sec))
               )
      app = WebhookReceiverRoutes.routes[IO](lookup, config)(d => delivered.update(_ :+ d)).orNotFound
      bodyBytes = (WebhookBody.Verification("nonce_abc_123"): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      whId: WebhookId = "msg_verification_1"
      sig = WebhookSigning.sign(secretB, whId, now, bodyBytes)
      resp       <- app.run(signedPost(uri"/webhooks/mcp", "sub_new", whId, now, bodyBytes, sig))
      respText   <- resp.as[String]
      badSig      = WebhookSigning.sign(secretWrong, whId, now, bodyBytes)
      badResp    <- app.run(signedPost(uri"/webhooks/mcp", "sub_other", whId, now, bodyBytes, badSig))
      garbageBody = "not-valid-json{{{".getBytes(UTF_8)
      garbageSig  = WebhookSigning.sign(secretWrong, "msg_bad_json", now, garbageBody)
      garbageResp <- app.run(signedPost(uri"/webhooks/mcp", "sub_unknown_garbage", "msg_bad_json", now, garbageBody, garbageSig))
      gotBound   <- bound.get
      gotDeliv   <- delivered.get
      subSecrets <- lookup.secretsFor("sub_new")
    yield
      assertEquals(resp.status, Status.Ok)
      val json = parser.parse(respText).fold(fail("bad json", _), identity)
      assertEquals(json, Json.obj("challenge" -> Json.fromString("nonce_abc_123")))
      assertEquals(gotBound, List("sub_new" -> secretB))
      assertEquals(subSecrets, List(secretB))
      assertEquals(gotDeliv, Nil)
      // Unbound unknown subscription ID returns retryable 503 without unauthenticated JSON parsing (no 400-vs-503 oracle)
      assertEquals(badResp.status, Status.ServiceUnavailable)
      assertEquals(garbageResp.status, Status.ServiceUnavailable)

  test("delivers valid Event, Gap, and Terminated payloads and supports custom response status"):
    for
      now       <- nowSecIO
      lookup    <- SecretLookup.inMemory[IO]
      _         <- lookup.bind("sub_1", secretA)
      delivered <- Ref.of[IO, List[ReceivedWebhook]](Nil)
      app = WebhookReceiverRoutes
              .routesWithStatus[IO](lookup) { item =>
                delivered.update(_ :+ item).as(Status.Accepted)
              }
              .orNotFound
      eventBytes = (WebhookBody.Event(sampleEvent): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      gapBytes   = (WebhookBody.Gap(Some("cur-9")): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      termBytes  = (WebhookBody.Terminated(JsonRpcError(ErrorCode.Forbidden, "revoked")): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      r1 <- app.run(signedPost(uri"/webhooks/mcp", "sub_1", "msg_e1", now, eventBytes, WebhookSigning.sign(secretA, "msg_e1", now, eventBytes)))
      r2 <- app.run(signedPost(uri"/webhooks/mcp", "sub_1", "msg_gap_1", now, gapBytes, WebhookSigning.sign(secretA, "msg_gap_1", now, gapBytes)))
      r3 <- app.run(signedPost(uri"/webhooks/mcp", "sub_1", "msg_terminated_1", now, termBytes, WebhookSigning.sign(secretA, "msg_terminated_1", now, termBytes)))
      got <- delivered.get
    yield
      assertEquals(r1.status, Status.Accepted)
      assertEquals(r2.status, Status.Accepted)
      assertEquals(r3.status, Status.Accepted)
      assertEquals(got.map(_.body), List(
        WebhookBody.Event(sampleEvent),
        WebhookBody.Gap(Some("cur-9")),
        WebhookBody.Terminated(JsonRpcError(ErrorCode.Forbidden, "revoked"))
      ))

  test("supports dual-secret rotation during grace window"):
    for
      now       <- nowSecIO
      lookup    <- SecretLookup.inMemory[IO]
      _         <- lookup.setSecrets("sub_rot", List(secretB, secretA))
      delivered <- Ref.of[IO, Int](0)
      app        = WebhookReceiverRoutes.routes[IO](lookup)(_ => delivered.update(_ + 1)).orNotFound
      bodyBytes  = (WebhookBody.Event(sampleEvent): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      sigOld     = WebhookSigning.sign(secretA, "msg_r1", now, bodyBytes)
      sigNew     = WebhookSigning.sign(secretB, "msg_r2", now, bodyBytes)
      sigDual    = WebhookSigning.signAll(List(secretWrong, secretB), "msg_r3", now, bodyBytes)
      rOld      <- app.run(signedPost(uri"/webhooks/mcp", "sub_rot", "msg_r1", now, bodyBytes, sigOld))
      rNew      <- app.run(signedPost(uri"/webhooks/mcp", "sub_rot", "msg_r2", now, bodyBytes, sigNew))
      rDual     <- app.run(signedPost(uri"/webhooks/mcp", "sub_rot", "msg_r3", now, bodyBytes, sigDual))
      count     <- delivered.get
    yield
      assertEquals(rOld.status, Status.Ok)
      assertEquals(rNew.status, Status.Ok)
      assertEquals(rDual.status, Status.Ok)
      assertEquals(count, 3)

  test("Ed25519WebhookSigner signs v1a, verifies, exports/imports OKP JWK, and works with WebhookReceiverRoutes"):
    val signer      = Ed25519WebhookSigner.generate("ed-2026-01")
    val otherSigner = Ed25519WebhookSigner.generate("ed-other")
    val bodyBytes   = (WebhookBody.Event(sampleEvent): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
    val whId: WebhookId = "msg_ed_1"

    for
      now <- nowSecIO
      sig  = signer.sign(whId, now, bodyBytes)
      _    = assert(sig.startsWith("v1a,"))
      b64  = sig.stripPrefix("v1a,")
      _    = assert(Ed25519WebhookSigner.verify(signer.publicKey, whId, now, bodyBytes, b64))
      _    = assert(Ed25519WebhookSigner.verify(signer.publicKey, whId, now, bodyBytes, sig))
      _    = assert(!Ed25519WebhookSigner.verify(signer.publicKey, whId, now, bodyBytes :+ ' '.toByte, b64))
      _    = assert(!Ed25519WebhookSigner.verify(otherSigner.publicKey, whId, now, bodyBytes, b64))
      _    = assert(!Ed25519WebhookSigner.verify(signer.publicKey, whId, now + 1, bodyBytes, b64))
      _    = assert(!Ed25519WebhookSigner.verify(signer.publicKey, whId, now, bodyBytes, "not-valid-b64!!!"))
      // JWK export & round-trip
      jwk = signer.jwk
      _   = assertEquals(jwk("kty"), Some(Json.fromString("OKP")))
      _   = assertEquals(jwk("crv"), Some(Json.fromString("Ed25519")))
      _   = assertEquals(jwk("kid"), Some(Json.fromString("ed-2026-01")))
      _   = assert(jwk("x").flatMap(_.asString).exists(_.nonEmpty))
      parsedKey = Ed25519WebhookSigner.fromJwk(jwk).fold(msg => fail(s"fromJwk failed: $msg"), identity)
      _   = assert(Ed25519WebhookSigner.verify(parsedKey, whId, now, bodyBytes, b64))
      _   = assert(Ed25519WebhookSigner.fromJwk(jwk.add("d", Json.fromString("private"))).isLeft)
      // Receiver route verification with Ed25519 v1a: requires BOTH valid v1 HMAC AND valid v1a Ed25519
      lookup    <- SecretLookup.inMemory[IO]
      _         <- lookup.bind("sub_ed", secretA)
      _         <- lookup.addPending(secretB)
      delivered <- Ref.of[IO, Int](0)
      cfg = WebhookReceiverRoutes.Config[IO](
              verifyAsymmetric = Some(Ed25519WebhookSigner.asymmetricVerifier(List(parsedKey)))
            )
      app  = WebhookReceiverRoutes.routes[IO](lookup, cfg)(_ => delivered.update(_ + 1)).orNotFound
      bothSig = WebhookSigning.signAll(List(secretA), whId, now, bodyBytes, extraSignatures = List(sig))
      rOk    <- app.run(signedPost(uri"/webhooks/mcp", "sub_ed", whId, now, bodyBytes, bothSig))
      // v1a alone without valid v1 HMAC -> 401
      rV1aOnly <- app.run(signedPost(uri"/webhooks/mcp", "sub_ed", whId, now, bodyBytes, sig))
      // v1 HMAC alone without v1a (leaked HMAC secret) -> 401
      v1Only   = WebhookSigning.sign(secretA, whId, now, bodyBytes)
      rV1Only <- app.run(signedPost(uri"/webhooks/mcp", "sub_ed", whId, now, bodyBytes, v1Only))
      // valid v1 + wrong v1a -> 401
      badBoth  = WebhookSigning.signAll(List(secretA), whId, now, bodyBytes, extraSignatures = List(otherSigner.sign(whId, now, bodyBytes)))
      rBad    <- app.run(signedPost(uri"/webhooks/mcp", "sub_ed", whId, now, bodyBytes, badBoth))
      // Verification POST also enforces v1a when verifyAsymmetric is configured
      verBody     = (WebhookBody.Verification("nonce_ed"): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      verId: WebhookId = "msg_verification_ed"
      verV1Only   = WebhookSigning.sign(secretB, verId, now, verBody)
      verBoth     = WebhookSigning.signAll(List(secretB), verId, now, verBody, extraSignatures = List(signer.sign(verId, now, verBody)))
      rVerNoV1a  <- app.run(signedPost(uri"/webhooks/mcp", "sub_ver_ed", verId, now, verBody, verV1Only))
      rVerOk     <- app.run(signedPost(uri"/webhooks/mcp", "sub_ver_ed", verId, now, verBody, verBoth))
      cnt <- delivered.get
    yield
      assertEquals(rOk.status, Status.Ok)
      assertEquals(rV1aOnly.status, Status.Unauthorized)
      assertEquals(rV1Only.status, Status.Unauthorized)
      assertEquals(rBad.status, Status.Unauthorized)
      assertEquals(rVerNoV1a.status, Status.ServiceUnavailable)
      assertEquals(rVerOk.status, Status.Ok)
      assertEquals(cnt, 1)

  test("rejects replayed timestamps (>300s) and tampered bodies (including raw whitespace changes) with 401"):
    for
      now       <- nowSecIO
      lookup    <- SecretLookup.inMemory[IO]
      _         <- lookup.bind("sub_sec", secretA)
      delivered <- Ref.of[IO, Int](0)
      app        = WebhookReceiverRoutes.routes[IO](lookup)(_ => delivered.update(_ + 1)).orNotFound
      rawBody    = (WebhookBody.Event(sampleEvent): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      oldTs      = now - 301L
      futureTs   = now + 301L
      rOld      <- app.run(signedPost(uri"/webhooks/mcp", "sub_sec", "msg_t1", oldTs, rawBody, WebhookSigning.sign(secretA, "msg_t1", oldTs, rawBody)))
      rFuture   <- app.run(signedPost(uri"/webhooks/mcp", "sub_sec", "msg_t2", futureTs, rawBody, WebhookSigning.sign(secretA, "msg_t2", futureTs, rawBody)))
      // Tampered whitespace (same JSON semantics, different raw bytes -> MUST fail!)
      validSig   = WebhookSigning.sign(secretA, "msg_t3", now, rawBody)
      tampered   = (" " + new String(rawBody, UTF_8)).getBytes(UTF_8)
      rTamper   <- app.run(signedPost(uri"/webhooks/mcp", "sub_sec", "msg_t3", now, tampered, validSig))
      count     <- delivered.get
    yield
      assertEquals(rOld.status, Status.Unauthorized)
      assertEquals(rFuture.status, Status.Unauthorized)
      assertEquals(rTamper.status, Status.Unauthorized)
      assertEquals(count, 0)

  test("rejects timestamps that overflow signed 64-bit subtraction with 401"):
    for
      now       <- nowSecIO
      lookup    <- SecretLookup.inMemory[IO]
      _         <- lookup.bind("sub_ovf", secretA)
      delivered <- Ref.of[IO, Int](0)
      app        = WebhookReceiverRoutes.routes[IO](lookup)(_ => delivered.update(_ + 1)).orNotFound
      rawBody    = (WebhookBody.Event(sampleEvent): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      extremes   = List(Long.MinValue + now, Long.MinValue, Long.MaxValue)
      statuses  <- extremes.zipWithIndex.traverse { (ts, idx) =>
                     val whId = WebhookId.parse(s"msg_ovf_$idx").fold(fail(_), identity)
                     val sig  = WebhookSigning.sign(secretA, whId, ts, rawBody)
                     app.run(signedPost(uri"/webhooks/mcp", "sub_ovf", whId, ts, rawBody, sig)).map(ts -> _.status)
                   }
      count     <- delivered.get
    yield
      statuses.foreach { (ts, status) =>
        assertEquals(status, Status.Unauthorized, s"expected 401 for overflow timestamp $ts")
      }
      assertEquals(count, 0)

  test("returns 503 (or configurable 425) for unknown subscription ID on Event/Gap/Terminated"):
    for
      now       <- nowSecIO
      lookup    <- SecretLookup.inMemory[IO]
      delivered <- Ref.of[IO, Int](0)
      app503     = WebhookReceiverRoutes.routes[IO](lookup)(_ => delivered.update(_ + 1)).orNotFound
      app425     = WebhookReceiverRoutes
                     .routes[IO](lookup, WebhookReceiverRoutes.Config[IO](unknownSubscriptionStatus = Status.TooEarly))(_ => delivered.update(_ + 1))
                     .orNotFound
      evBytes    = (WebhookBody.Event(sampleEvent): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      gapBytes   = (WebhookBody.Gap(None): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      sig1       = WebhookSigning.sign(secretA, "msg_u1", now, evBytes)
      sig2       = WebhookSigning.sign(secretA, "msg_u2", now, gapBytes)
      r503Event <- app503.run(signedPost(uri"/webhooks/mcp", "sub_unknown", "msg_u1", now, evBytes, sig1))
      r503Gap   <- app503.run(signedPost(uri"/webhooks/mcp", "sub_unknown", "msg_u2", now, gapBytes, sig2))
      r425Event <- app425.run(signedPost(uri"/webhooks/mcp", "sub_unknown", "msg_u1", now, evBytes, sig1))
      count     <- delivered.get
    yield
      assertEquals(r503Event.status, Status.ServiceUnavailable)
      assertEquals(r503Gap.status, Status.ServiceUnavailable)
      assertEquals(r425Event.status, Status.TooEarly)
      assertEquals(count, 0)

  test("returns 413 Payload Too Large when body exceeds EventsExtension.MaxWebhookBodyBytes"):
    for
      now    <- nowSecIO
      lookup <- SecretLookup.inMemory[IO]
      _      <- lookup.bind("sub_big", secretA)
      app     = WebhookReceiverRoutes.routes[IO](lookup)(_ => IO.unit).orNotFound
      bigBody = Array.fill[Byte](EventsExtension.MaxWebhookBodyBytes + 1)('x'.toByte)
      sig     = WebhookSigning.sign(secretA, "msg_big", now, bigBody)
      resp   <- app.run(signedPost(uri"/webhooks/mcp", "sub_big", "msg_big", now, bigBody, sig))
    yield assertEquals(resp.status, Status.PayloadTooLarge)

  test("serves GET /.well-known/mcp-webhook-receiver.json and rejects non-GET methods"):
    for
      lookup <- SecretLookup.inMemory[IO]
      combined = (WebhookReceiverRoutes.routes[IO](lookup)(_ => IO.unit) <+>
        WebhookReceiverRoutes.wellKnownRoutes[IO](List("/webhooks/mcp", "/hooks/"))).orNotFound
      getResp  <- combined.run(Request[IO](Method.GET, uri"/.well-known/mcp-webhook-receiver.json"))
      bodyText <- getResp.as[String]
      postResp <- combined.run(Request[IO](Method.POST, uri"/.well-known/mcp-webhook-receiver.json"))
      getHook  <- combined.run(Request[IO](Method.GET, uri"/webhooks/mcp"))
    yield
      assertEquals(getResp.status, Status.Ok)
      assertEquals(getResp.contentType.map(_.mediaType), Some(MediaType.application.json))
      val parsed = parser.decode[WellKnownWebhookReceiver](bodyText).fold(fail("bad well-known JSON", _), identity)
      assertEquals(parsed, WellKnownWebhookReceiver(List("/webhooks/mcp", "/hooks/")))
      assert(parsed.allowsPath("/webhooks/mcp"))
      assert(parsed.allowsPath("/hooks/orders"))
      assert(!parsed.allowsPath("/other"))
      assertEquals(postResp.status, Status.MethodNotAllowed)
      assertEquals(getHook.status, Status.MethodNotAllowed)

  test("rejects missing or duplicate security headers and verifies Ed25519 asDispatcherSigner"):
    val signer = Ed25519WebhookSigner.generate("ed-disp")
    for
      now     <- nowSecIO
      lookup  <- SecretLookup.inMemory[IO]
      _       <- lookup.bind("sub_h", secretA)
      app      = WebhookReceiverRoutes.routes[IO](lookup)(_ => IO.unit).orNotFound
      rawBody  = (WebhookBody.Event(sampleEvent): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      sig      = WebhookSigning.sign(secretA, "msg_h1", now, rawBody)
      dispSig <- signer.asDispatcherSigner[IO]("msg_h1", now, rawBody)
      _        = assertEquals(dispSig, Some(signer.sign("msg_h1", now, rawBody)))
      noSig <- app.run(
                 Request[IO](Method.POST, uri"/webhooks/mcp")
                   .withEntity(rawBody)
                   .putHeaders(
                     Header.Raw(CIString(WebhookSigning.WebhookIdHeader), "msg_h1"),
                     Header.Raw(CIString(WebhookSigning.WebhookTimestampHeader), now.toString),
                     Header.Raw(CIString(EventsExtension.SubscriptionIdHeader), "sub_h")
                   )
               )
      noSub <- app.run(
                 Request[IO](Method.POST, uri"/webhooks/mcp")
                   .withEntity(rawBody)
                   .putHeaders(
                     Header.Raw(CIString(WebhookSigning.WebhookIdHeader), "msg_h1"),
                     Header.Raw(CIString(WebhookSigning.WebhookTimestampHeader), now.toString),
                     Header.Raw(CIString(WebhookSigning.WebhookSignatureHeader), sig)
                   )
               )
      dupReq  = signedPost(uri"/webhooks/mcp", "sub_h", "msg_h1", now, rawBody, sig)
      dupSub <- app.run(
                  dupReq.withHeaders(Headers(dupReq.headers.headers :+ Header.Raw(CIString(EventsExtension.SubscriptionIdHeader), "sub_other")))
                )
    yield
      assertEquals(noSig.status, Status.Unauthorized)
      assertEquals(noSub.status, Status.BadRequest)
      assertEquals(dupSub.status, Status.BadRequest)
