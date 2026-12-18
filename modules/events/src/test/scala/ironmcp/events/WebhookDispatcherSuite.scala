package ironmcp
package events

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref}
import cats.effect.std.SecureRandom
import io.circe.{Json, JsonObject}
import io.circe.parser.decode
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import scala.concurrent.duration.*

class WebhookDispatcherSuite extends CatsEffectSuite:

  private final case class CapturedPost(
      url: WebhookUrl,
      headers: Map[String, String],
      body: Array[Byte]
  ):
    def header(name: String): Option[String] =
      headers.collectFirst { case (k, v) if k.equalsIgnoreCase(name) => v }

    def decodeBody: WebhookBody =
      decode[WebhookBody](String(body, UTF_8)).fold(err => throw AssertionError(s"invalid webhook body: $err"), identity)

  private final case class EmptyArgs() derives io.circe.Codec.AsObject, ironmcp.schema.JsonSchemaOf
  private final case class TestPayload(seq: Int) derives io.circe.Codec.AsObject, ironmcp.schema.JsonSchemaOf

  private val secret1: WebhookSecret =
    WebhookSecret.fromBytes((0 until 32).map(_.toByte).toArray).fold(fail(_), identity)
  private val secret2: WebhookSecret =
    WebhookSecret.fromBytes((32 until 64).map(_.toByte).toArray).fold(fail(_), identity)
  private val hookUrl: WebhookUrl = "https://hooks.example.com/hooks/orders"

  private def makeEvent(buf: ReplayBuffer[IO], name: NonEmptyString = "order.created"): McpEvent[IO] =
    McpEvent[EmptyArgs, TestPayload](
      name = name,
      description = "Order created event",
      delivery = NonEmptyList.of(EventDeliveryMode.Webhook)
    ).fromBuffer[IO](_ => IO.pure(buf))

  private def makeOccurrence(n: Int, cursor: Option[String] = None): EventOccurrence =
    EventOccurrence(
      eventId = s"evt-$n".assume[Not[Empty]],
      name = "order.created",
      timestamp = "2026-12-17T12:00:00Z",
      data = JsonObject("seq" -> n.asJson),
      cursor = cursor
    )

  private def echoChallengeResponse(body: Array[Byte]): WebhookHttpResponse =
    decode[WebhookBody](String(body, UTF_8)) match
      case Right(WebhookBody.Verification(ch)) =>
        WebhookHttpResponse(200, Json.obj("challenge" -> Json.fromString(ch)).noSpaces.getBytes(UTF_8))
      case _ =>
        WebhookHttpResponse(200, """{"ok":true}""".getBytes(UTF_8))

  private def recordingTransport(
      postsRef: Ref[IO, List[CapturedPost]],
      wellKnownRef: Ref[IO, List[String]],
      onPost: (WebhookUrl, Map[String, String], Array[Byte]) => IO[Either[WebhookErrorCategory, WebhookHttpResponse]] =
        (_, _, body) => IO.pure(Right(echoChallengeResponse(body))),
      onWellKnown: String => IO[Either[WebhookErrorCategory, WebhookHttpResponse]] =
        _ => IO.pure(Right(WebhookHttpResponse(404, Array.emptyByteArray)))
  ): WebhookTransport[IO] =
    new WebhookTransport[IO]:
      def post(
          url: WebhookUrl,
          headers: List[(String, String)],
          body: Array[Byte]
      ): IO[Either[WebhookErrorCategory, WebhookHttpResponse]] =
        val hMap = headers.toMap
        postsRef.update(_ :+ CapturedPost(url, hMap, body.clone())) *> onPost(url, hMap, body)

      def getWellKnown(origin: String): IO[Either[WebhookErrorCategory, WebhookHttpResponse]] =
        wellKnownRef.update(_ :+ origin) *> onWellKnown(origin)

  test("endpoint verification checks cache (per-principal), allowlist, out-of-band, well-known, and challenge handshake"):
    for
      rng          <- SecureRandom.javaSecuritySecureRandom[IO]
      store        <- WebhookStore.inMemory[IO]
      postsRef     <- Ref.of[IO, List[CapturedPost]](Nil)
      wellKnownRef <- Ref.of[IO, List[String]](Nil)
      buf          <- ReplayBuffer.inMemory[IO]()
      ev            = makeEvent(buf)

      // 1. Challenge handshake + per-principal cache isolation
      transport1 = recordingTransport(postsRef, wellKnownRef)
      cfg1       = WebhookDispatcher.Config[IO](expirySweepIntervalMs = 0L)
      res <- WebhookDispatcher.resource[IO](store, transport1, rng, cfg1).use { disp =>
               for
                 r1 <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                 // Same principal, different args -> hits verification cache, no second challenge POST
                 r2 <- disp.subscribe("alice", ev, Some(JsonObject("a" -> 1.asJson)), WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                 // Different principal, same URL -> MUST NOT reuse alice's cache; runs challenge POST again
                 r3 <- disp.subscribe("bob", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                 posts <- postsRef.get
               yield (r1, r2, r3, posts)
             }
      (r1, r2, r3, posts) = res
      _ = assert(r1.isRight)
      _ = assert(r2.isRight)
      _ = assert(r3.isRight)
      _ = assertEquals(posts.size, 2)
      _ = posts.foreach { p =>
            val wid = p.header(WebhookSigning.WebhookIdHeader).getOrElse(fail("missing webhook-id"))
            val ts  = p.header(WebhookSigning.WebhookTimestampHeader).flatMap(_.toLongOption).getOrElse(fail("missing webhook-timestamp"))
            val sig = p.header(WebhookSigning.WebhookSignatureHeader).getOrElse(fail("missing webhook-signature"))
            val sid = p.header(EventsExtension.SubscriptionIdHeader).getOrElse(fail("missing X-MCP-Subscription-Id"))
            assert(wid.startsWith("msg_verification_"))
            assert(sid.startsWith("sub_"))
            assertEquals(p.header("Content-Type"), Some("application/json"))
            val parsedWid = WebhookId.parse(wid).fold(fail(_), identity)
            assertEquals(WebhookSigning.verify(List(secret1), parsedWid, ts, p.body, sig, nowSec = ts), Right(()))
          }

      // 2. Allowlist bypasses well-known and challenge POST
      store2 <- WebhookStore.inMemory[IO]
      posts2 <- Ref.of[IO, List[CapturedPost]](Nil)
      wk2    <- Ref.of[IO, List[String]](Nil)
      cfg2    = WebhookDispatcher.Config[IO](allowlist = u => (u: String).startsWith("https://trusted.example.com/"), expirySweepIntervalMs = 0L)
      allowUrl: WebhookUrl = "https://trusted.example.com/cb"
      allowRes <- WebhookDispatcher.resource[IO](store2, recordingTransport(posts2, wk2), rng, cfg2).use { disp =>
                    for
                      ok <- disp.verifyEndpoint("alice", allowUrl, "sub_allow", secret1)
                      ps <- posts2.get
                      ws <- wk2.get
                    yield (ok, ps, ws)
                  }
      _ = assertEquals(allowRes._1, Right(()))
      _ = assertEquals(allowRes._2, Nil)
      _ = assertEquals(allowRes._3, Nil)

      // 3. Out-of-band verification bypasses well-known and challenge POST
      store3 <- WebhookStore.inMemory[IO]
      posts3 <- Ref.of[IO, List[CapturedPost]](Nil)
      wk3    <- Ref.of[IO, List[String]](Nil)
      cfg3    = WebhookDispatcher.Config[IO](
                  outOfBandVerified = (p, u) => IO.pure(p == "alice" && (u: String) == (hookUrl: String)),
                  expirySweepIntervalMs = 0L
                )
      oobRes <- WebhookDispatcher.resource[IO](store3, recordingTransport(posts3, wk3), rng, cfg3).use { disp =>
                  for
                    ok <- disp.verifyEndpoint("alice", hookUrl, "sub_oob", secret1)
                    ps <- posts3.get
                    ws <- wk3.get
                  yield (ok, ps, ws)
                }
      _ = assertEquals(oobRes._1, Right(()))
      _ = assertEquals(oobRes._2, Nil)
      _ = assertEquals(oobRes._3, Nil)

      // 4. Well-known receiver document: matching path skips challenge POST; non-matching falls back to challenge POST
      store4 <- WebhookStore.inMemory[IO]
      posts4 <- Ref.of[IO, List[CapturedPost]](Nil)
      wk4    <- Ref.of[IO, List[String]](Nil)
      wkDoc   = WellKnownWebhookReceiver(List("/hooks/")).asJson.noSpaces.getBytes(UTF_8)
      tr4     = recordingTransport(posts4, wk4, onWellKnown = _ => IO.pure(Right(WebhookHttpResponse(200, wkDoc))))
      wkRes  <- WebhookDispatcher.resource[IO](store4, tr4, rng, WebhookDispatcher.Config[IO](expirySweepIntervalMs = 0L)).use { disp =>
                  val otherUrl: WebhookUrl = "https://hooks.example.com/other/cb"
                  for
                    ok1 <- disp.verifyEndpoint("alice", hookUrl, "sub_wk1", secret1)
                    p1  <- posts4.get
                    ok2 <- disp.verifyEndpoint("alice", otherUrl, "sub_wk2", secret1)
                    p2  <- posts4.get
                    ws  <- wk4.get
                  yield (ok1, p1.size, ok2, p2.size, ws)
                }
    yield
      assertEquals(wkRes._1, Right(()))
      assertEquals(wkRes._2, 0)
      assertEquals(wkRes._3, Right(()))
      assertEquals(wkRes._4, 1)
      assertEquals(wkRes._5, List("hooks.example.com", "hooks.example.com"))

  test("endpoint verification failures return sanitized CallbackEndpointError without leaking raw endpoint details"):
    for
      rng   <- SecureRandom.javaSecuritySecureRandom[IO]
      store <- WebhookStore.inMemory[IO]
      posts <- Ref.of[IO, List[CapturedPost]](Nil)
      wk    <- Ref.of[IO, List[String]](Nil)
      buf   <- ReplayBuffer.inMemory[IO]()
      ev     = makeEvent(buf)

      // Wrong challenge echoed
      trBadChallenge = recordingTransport(
                         posts,
                         wk,
                         onPost = (_, _, _) => IO.pure(Right(WebhookHttpResponse(200, """{"challenge":"wrong-nonce","internal":"SECRET_LEAK"}""".getBytes(UTF_8))))
                       )
      badCh <- WebhookDispatcher.resource[IO](store, trBadChallenge, rng, WebhookDispatcher.Config[IO](expirySweepIntervalMs = 0L)).use { disp =>
                 disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
               }

      // HTTP 500 with sensitive body
      tr500 = recordingTransport(
                posts,
                wk,
                onPost = (_, _, _) => IO.pure(Right(WebhookHttpResponse(500, "SQL ERROR: password=hunter2".getBytes(UTF_8))))
              )
      err500 <- WebhookDispatcher.resource[IO](store, tr500, rng, WebhookDispatcher.Config[IO](expirySweepIntervalMs = 0L)).use { disp =>
                  disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                }

      // Transport TLS error
      trTls = recordingTransport(posts, wk, onPost = (_, _, _) => IO.pure(Left(WebhookErrorCategory.TlsError)))
      errTls <- WebhookDispatcher.resource[IO](store, trTls, rng, WebhookDispatcher.Config[IO](expirySweepIntervalMs = 0L)).use { disp =>
                  disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                }
      subs <- store.listActive
    yield
      badCh match
        case Left(err) =>
          assertEquals(err.code, ErrorCode.CallbackEndpointError)
          assertEquals(err.data.flatMap(_.hcursor.get[String]("reason").toOption), Some("challenge_failed"))
          assert(!(err.message: String).contains("SECRET_LEAK"))
        case Right(r) => fail(s"expected failure, got $r")

      err500 match
        case Left(err) =>
          assertEquals(err.code, ErrorCode.CallbackEndpointError)
          assertEquals(err.data.flatMap(_.hcursor.get[String]("reason").toOption), Some("http_5xx"))
          assert(!(err.message: String).contains("hunter2"))
          assert(!err.data.fold("")(_.noSpaces).contains("hunter2"))
        case Right(r) => fail(s"expected failure, got $r")

      errTls match
        case Left(err) =>
          assertEquals(err.code, ErrorCode.CallbackEndpointError)
          assertEquals(err.data.flatMap(_.hcursor.get[String]("reason").toOption), Some("tls_error"))
        case Right(r) => fail(s"expected failure, got $r")

      assertEquals(subs, Nil)

  test("TTL 3-state negotiation, clamping/capping, per-principal quota, and canonical unsubscribe"):
    for
      rng   <- SecureRandom.javaSecuritySecureRandom[IO]
      store <- WebhookStore.inMemory[IO]
      posts <- Ref.of[IO, List[CapturedPost]](Nil)
      wk    <- Ref.of[IO, List[String]](Nil)
      buf   <- ReplayBuffer.inMemory[IO]()
      ev     = makeEvent(buf)
      tr     = recordingTransport(posts, wk)

      // allowNoExpiry = false: even TtlSpec.NoExpiry MUST return finite refreshBefore
      cfgFinite = WebhookDispatcher.Config[IO](
                    allowlist = _ => true,
                    defaultTtlMs = 120_000L,
                    minTtlMs = 60_000L,
                    maxTtlMs = Some(300_000L),
                    allowNoExpiry = false,
                    maxSubscriptionsPerPrincipal = Some(1),
                    expirySweepIntervalMs = 0L
                  )
      finiteRes <- WebhookDispatcher.resource[IO](store, tr, rng, cfgFinite).use { disp =>
                     for
                       now    <- IO.realTime.map(_.toMillis)
                       rNoExp <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.NoExpiry)
                       // Refreshing same subscription succeeds even at quota=1; clamps short TTL up to minTtlMs
                       rShort <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Millis(5_000L))
                       // Capped at maxTtlMs
                       rLong  <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Millis(9_000_000L))
                       // Second distinct subscription hits quota=1
                       url2: WebhookUrl = "https://hooks.example.com/hooks/second"
                       rQuota <- disp.subscribe("alice", ev, None, WebhookDelivery(url2, secret1), None, None, TtlSpec.Default)
                       subOpt <- store.get(SubscriptionKey("alice", hookUrl, "order.created", None))
                       u1     <- disp.unsubscribe("alice", "order.created", Some(JsonObject.empty), hookUrl)
                       u2     <- disp.unsubscribe("alice", "order.created", None, hookUrl)
                     yield (now, rNoExp, rShort, rLong, rQuota, subOpt, u1, u2)
                   }
      (now, rNoExp, rShort, rLong, rQuota, subOpt, u1, u2) = finiteRes

      _ = assert(rNoExp.fold(e => fail(s"$e"), _.refreshBefore.isDefined))
      _ = assert(rShort.fold(e => fail(s"$e"), _.refreshBefore.isDefined))
      _ = assert(rLong.fold(e => fail(s"$e"), _.refreshBefore.isDefined))
      _ = subOpt match
            case Some(sub) =>
              val granted = sub.refreshBeforeMs.getOrElse(fail("expected finite refreshBeforeMs")) - now
              assert(granted >= 299_000L && granted <= 310_000L, s"expected ~300000ms cap, got $granted")
            case None => fail("expected stored subscription")
      _ = rQuota match
            case Left(err) =>
              assertEquals(err.code, ErrorCode.ResourceExhausted)
              assertEquals(err.data.flatMap(_.hcursor.get[String]("limit").toOption), Some("subscriptions"))
              assertEquals(err.data.flatMap(_.hcursor.get[Int]("max").toOption), Some(1))
            case Right(r) => fail(s"expected quota failure, got $r")
      _ = assert(u1.isRight)
      _ = u2 match
            case Left(err) =>
              assertEquals(err.code, ErrorCode.NotFound)
              assertEquals(err.data.flatMap(_.hcursor.get[String]("kind").toOption), Some("subscription"))
            case Right(r) => fail(s"expected NotFound on second unsubscribe, got $r")

      // allowNoExpiry = true: Default MUST STILL be finite; ONLY TtlSpec.NoExpiry gets refreshBefore = None
      store2 <- WebhookStore.inMemory[IO]
      cfgNoExp = WebhookDispatcher.Config[IO](allowlist = _ => true, allowNoExpiry = true, expirySweepIntervalMs = 0L)
      noExpRes <- WebhookDispatcher.resource[IO](store2, tr, rng, cfgNoExp).use { disp =>
                    for
                      rDef <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                      rInf <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.NoExpiry)
                    yield (rDef, rInf)
                  }
    yield
      assert(noExpRes._1.fold(e => fail(s"$e"), _.refreshBefore.isDefined))
      assertEquals(noExpRes._2.fold(e => fail(s"$e"), _.refreshBefore), None)

  test("dual-signing during secret rotation and optional v1a asymmetric signature"):
    for
      rng   <- SecureRandom.javaSecuritySecureRandom[IO]
      store <- WebhookStore.inMemory[IO]
      posts <- Ref.of[IO, List[CapturedPost]](Nil)
      wk    <- Ref.of[IO, List[String]](Nil)
      buf   <- ReplayBuffer.inMemory[IO]()
      ev     = makeEvent(buf)
      tr     = recordingTransport(posts, wk)
      cfg    = WebhookDispatcher.Config[IO](
                 allowlist = _ => true,
                 dualSignGraceMs = 60_000L,
                 asymmetricSigner = Some((_, _, _) => IO.pure(Some("v1a,TEST_ED25519_SIG"))),
                 expirySweepIntervalMs = 0L
               )
      post <- WebhookDispatcher.resource[IO](store, tr, rng, cfg).use { disp =>
                for
                  r1 <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                  id  = r1.fold(e => fail(s"$e"), _.id)
                  // Rotate secret from secret1 -> secret2
                  _  <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret2), None, None, TtlSpec.Default)
                  oc <- disp.deliverEvent(id, makeOccurrence(1, Some("1")))
                  ps <- posts.get
                yield
                  assertEquals(oc, WebhookDispatcher.DeliveryOutcome.Delivered)
                  ps.lastOption.getOrElse(fail("expected delivered post"))
              }
    yield
      val wid = WebhookId.parse(post.header(WebhookSigning.WebhookIdHeader).getOrElse(fail("missing wid"))).fold(fail(_), identity)
      val ts  = post.header(WebhookSigning.WebhookTimestampHeader).flatMap(_.toLongOption).getOrElse(fail("missing ts"))
      val sig = post.header(WebhookSigning.WebhookSignatureHeader).getOrElse(fail("missing sig"))
      assertEquals(WebhookSigning.verify(List(secret1), wid, ts, post.body, sig, nowSec = ts), Right(()))
      assertEquals(WebhookSigning.verify(List(secret2), wid, ts, post.body, sig, nowSec = ts), Right(()))
      assert(sig.contains("v1a,TEST_ED25519_SIG"))
      assert(!post.headers.keys.exists(_.toLowerCase.startsWith("mcp-param-")))

  test("bounded exponential-backoff retries reuse webhook-id, enforce 256 KiB cap, and treat 410/413 as non-retryable without affecting health"):
    for
      rng      <- SecureRandom.javaSecuritySecureRandom[IO]
      store    <- WebhookStore.inMemory[IO]
      posts    <- Ref.of[IO, List[CapturedPost]](Nil)
      wk       <- Ref.of[IO, List[String]](Nil)
      attempts <- Ref.of[IO, Int](0)
      buf      <- ReplayBuffer.inMemory[IO]()
      ev        = makeEvent(buf)

      // 1. Retries: fail twice with 503, succeed on 3rd attempt with identical webhook-id
      trRetry = recordingTransport(
                  posts,
                  wk,
                  onPost = (_, _, _) =>
                    attempts.modify(n => (n + 1, n + 1)).map { n =>
                      if n < 3 then Right(WebhookHttpResponse(503, Array.emptyByteArray))
                      else Right(WebhookHttpResponse(200, Array.emptyByteArray))
                    }
                )
      cfgRetry = WebhookDispatcher.Config[IO](
                   allowlist = _ => true,
                   maxRetries = 3,
                   initialBackoffMs = 5L,
                   maxBackoffMs = 20L,
                   expirySweepIntervalMs = 0L
                 )
      retryRes <- WebhookDispatcher.resource[IO](store, trRetry, rng, cfgRetry).use { disp =>
                    for
                      r1  <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                      id   = r1.fold(e => fail(s"$e"), _.id)
                      out <- disp.deliverEvent(id, makeOccurrence(77, Some("1")))
                      ps  <- posts.get
                      // Oversized body (> 256 KiB) rejected before sending
                      big  = EventOccurrence("evt-big", "order.created", "2026-12-17T12:00:00Z", JsonObject("blob" -> ("x" * (EventsExtension.MaxWebhookBodyBytes + 100)).asJson))
                      bigOut <- disp.deliverEvent(id, big)
                      psAfterBig <- posts.get
                    yield (out, ps, bigOut, psAfterBig.size)
                  }
      (retryOut, retryPosts, bigOut, postsAfterBig) = retryRes
      _ = assertEquals(retryOut, WebhookDispatcher.DeliveryOutcome.Delivered)
      _ = assertEquals(retryPosts.size, 3)
      _ = assertEquals(postsAfterBig, 3)
      _ = {
        val wids = retryPosts.map(_.header(WebhookSigning.WebhookIdHeader).getOrElse(fail("missing wid")))
        assertEquals(wids.distinct.size, 1)
        assert(!wids.head.contains("evt-77"))
      }
      _ = assert(bigOut.isInstanceOf[WebhookDispatcher.DeliveryOutcome.PayloadTooLarge])

      // 2. 410 Gone and 413 Payload Too Large: non-retryable and MUST NOT affect subscription health/status
      store2 <- WebhookStore.inMemory[IO]
      posts2 <- Ref.of[IO, List[CapturedPost]](Nil)
      wk2    <- Ref.of[IO, List[String]](Nil)
      statusRef <- Ref.of[IO, Int](410)
      tr410 = recordingTransport(posts2, wk2, onPost = (_, _, _) => statusRef.get.map(s => Right(WebhookHttpResponse(s, Array.emptyByteArray))))
      cfg410 = WebhookDispatcher.Config[IO](
                 allowlist = _ => true,
                 maxRetries = 4,
                 initialBackoffMs = 5L,
                 suspensionMinAttempts = 1,
                 suspensionFailureRatio = 0.5,
                 expirySweepIntervalMs = 0L
               )
      res410 <- WebhookDispatcher.resource[IO](store2, tr410, rng, cfg410).use { disp =>
                  for
                    r1  <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                    id   = r1.fold(e => fail(s"$e"), _.id)
                    o1  <- disp.deliverEvent(id, makeOccurrence(1, Some("1")))
                    _   <- statusRef.set(413)
                    o2  <- disp.deliverEvent(id, makeOccurrence(2, Some("2")))
                    sub <- store2.getById(id)
                    ps  <- posts2.get
                  yield (o1, o2, sub, ps.size)
                }
    yield
      assertEquals(res410._1, WebhookDispatcher.DeliveryOutcome.NonRetryable(410))
      assertEquals(res410._2, WebhookDispatcher.DeliveryOutcome.NonRetryable(413))
      assertEquals(res410._4, 2) // 1 attempt each, zero retries
      val sub = res410._3.getOrElse(fail("subscription should still exist"))
      assertEquals(sub.deliveryStatus.active, true)
      assertEquals(sub.deliveryStatus.lastError, None)
      assertEquals(sub.cursor, Some("2")) // non-retryable settled so watermark advanced

  test("safe-to-persist watermark cursor never advances past earlier unacknowledged events under out-of-order acks"):
    for
      rng     <- SecureRandom.javaSecuritySecureRandom[IO]
      store   <- WebhookStore.inMemory[IO]
      posts   <- Ref.of[IO, List[CapturedPost]](Nil)
      wk      <- Ref.of[IO, List[String]](Nil)
      buf     <- ReplayBuffer.inMemory[IO]()
      ev       = makeEvent(buf)
      ev1Fail <- Ref.of[IO, Boolean](true)
      ev1Started <- Deferred[IO, Unit]
      ev2Done    <- Deferred[IO, Unit]

      tr = recordingTransport(
             posts,
             wk,
             onPost = (_, _, body) =>
               decode[WebhookBody](String(body, UTF_8)) match
                 case Right(WebhookBody.Event(occ)) if (occ.eventId: String) == "evt-1" =>
                   ev1Fail.getAndSet(false).flatMap { shouldFail =>
                     if shouldFail then
                       // Hold evt-1 until evt-2 has succeeded, then fail so evt-1 retries
                       ev1Started.complete(()) *> ev2Done.get.as(Right(WebhookHttpResponse(503, Array.emptyByteArray)))
                     else
                       IO.pure(Right(WebhookHttpResponse(200, Array.emptyByteArray)))
                   }
                 case _ =>
                   IO.pure(Right(WebhookHttpResponse(200, Array.emptyByteArray)))
           )
      cfg = WebhookDispatcher.Config[IO](
              allowlist = _ => true,
              maxRetries = 2,
              initialBackoffMs = 5L,
              maxBackoffMs = 10L,
              expirySweepIntervalMs = 0L
            )
      res <- WebhookDispatcher.resource[IO](store, tr, rng, cfg).use { disp =>
               for
                 r1 <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                 id  = r1.fold(e => fail(s"$e"), _.id)
                 // Publish evt-1 then evt-2 in order through live buffer
                 _  <- buf.publish(makeOccurrence(1))
                 _  <- ev1Started.get
                 _  <- buf.publish(makeOccurrence(2))
                 // Wait for evt-2 to be delivered (1st post for evt-1 + 1st post for evt-2)
                 _  <- {
                   def waitEvt2: IO[Unit] =
                     posts.get.flatMap { ps =>
                       if ps.exists(p => p.decodeBody match { case WebhookBody.Event(o) => (o.eventId: String) == "evt-2"; case _ => false }) then
                         IO.unit
                       else IO.sleep(5.millis) *> waitEvt2
                     }
                   waitEvt2
                 }
                 // While evt-1 is still in-flight, store watermark MUST still be "0"!
                 midCursor <- store.getById(id).map(_.flatMap(_.cursor))
                 _         <- ev2Done.complete(())
                 // Wait for evt-1 retry to succeed and watermark to advance to "2"
                 _ <- {
                   def waitWatermark: IO[Unit] =
                     store.getById(id).flatMap {
                       case Some(sub) if sub.cursor == Some("2") => IO.unit
                       case _                                    => IO.sleep(5.millis) *> waitWatermark
                     }
                   waitWatermark
                 }
                 finalCursor <- store.getById(id).map(_.flatMap(_.cursor))
                 allPosts    <- posts.get
               yield (midCursor, finalCursor, allPosts)
             }
      (midCursor, finalCursor, allPosts) = res
      evt2Post = allPosts
                   .collectFirst { case p if p.decodeBody match { case WebhookBody.Event(o) => (o.eventId: String) == "evt-2"; case _ => false } => p }
                   .getOrElse(fail("missing evt-2 post"))
      evt2Body = evt2Post.decodeBody match
                   case WebhookBody.Event(o) => o
                   case other                => fail(s"unexpected $other")
    yield
      assertEquals(evt2Body.cursor, Some("0")) // NEVER advanced past unacked evt-1!
      assertEquals(midCursor, Some("0"))
      assertEquals(finalCursor, Some("2"))

  test("sustained failures suspend delivery and next events/subscribe refresh reactivates it"):
    for
      rng       <- SecureRandom.javaSecuritySecureRandom[IO]
      store     <- WebhookStore.inMemory[IO]
      posts     <- Ref.of[IO, List[CapturedPost]](Nil)
      wk        <- Ref.of[IO, List[String]](Nil)
      failing   <- Ref.of[IO, Boolean](true)
      buf       <- ReplayBuffer.inMemory[IO]()
      ev         = makeEvent(buf)
      tr         = recordingTransport(
                     posts,
                     wk,
                     onPost = (_, _, _) =>
                       failing.get.map {
                         case true  => Right(WebhookHttpResponse(500, Array.emptyByteArray))
                         case false => Right(WebhookHttpResponse(200, Array.emptyByteArray))
                       }
                   )
      cfg = WebhookDispatcher.Config[IO](
              allowlist = _ => true,
              maxRetries = 0,
              suspensionMinAttempts = 3,
              suspensionFailureRatio = 0.95,
              expirySweepIntervalMs = 0L
            )
      res <- WebhookDispatcher.resource[IO](store, tr, rng, cfg).use { disp =>
               for
                 r1 <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                 id  = r1.fold(e => fail(s"$e"), _.id)
                 // 3 failing attempts trigger suspension
                 _ <- disp.deliverEvent(id, makeOccurrence(1, Some("1")))
                 _ <- disp.deliverEvent(id, makeOccurrence(2, Some("2")))
                 _ <- disp.deliverEvent(id, makeOccurrence(3, Some("3")))
                 suspendedSub <- store.getById(id)
                 // Start 4th delivery while suspended -> stays paused until refresh!
                 _      <- failing.set(false)
                 before <- posts.get.map(_.size)
                 fiber4 <- disp.deliverEvent(id, makeOccurrence(4, Some("4"))).start
                 _      <- IO.sleep(25.millis)
                 during <- posts.get.map(_.size)
                 // Refresh reactivates subscription and wakes paused delivery
                 refreshRes <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret2), None, None, TtlSpec.Default)
                 out4       <- fiber4.joinWithNever
                 afterSub   <- store.getById(id)
               yield (suspendedSub, before, during, refreshRes, out4, afterSub)
             }
      (suspendedSub, before, during, refreshRes, out4, afterSub) = res
    yield
      val subBefore = suspendedSub.getOrElse(fail("missing subscription"))
      assertEquals(subBefore.deliveryStatus.active, false)
      assertEquals(subBefore.deliveryStatus.lastError, Some(WebhookErrorCategory.Http5xx))
      assert(subBefore.deliveryStatus.failedSince.isDefined)
      assertEquals(during, before) // paused while suspended!

      val refresh = refreshRes.fold(e => fail(s"$e"), identity)
      assertEquals(refresh.deliveryStatus.map(_.active), Some(false)) // reports prior suspended status
      assertEquals(out4, WebhookDispatcher.DeliveryOutcome.Delivered)
      assertEquals(afterSub.map(_.deliveryStatus.active), Some(true))

  test("delivers Gap and Terminated control envelopes, removes subscription on Terminated, and sweeps expired subscriptions"):
    for
      rng   <- SecureRandom.javaSecuritySecureRandom[IO]
      store <- WebhookStore.inMemory[IO]
      posts <- Ref.of[IO, List[CapturedPost]](Nil)
      wk    <- Ref.of[IO, List[String]](Nil)
      buf   <- ReplayBuffer.inMemory[IO]()
      ev     = makeEvent(buf)
      tr     = recordingTransport(posts, wk)
      cfg    = WebhookDispatcher.Config[IO](
                 allowlist = _ => true,
                 minTtlMs = 20L,
                 defaultTtlMs = 20L,
                 expirySweepIntervalMs = 0L
               )
      res <- WebhookDispatcher.resource[IO](store, tr, rng, cfg).use { disp =>
               for
                 r1     <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Millis(60_000L))
                 id1     = r1.fold(e => fail(s"$e"), _.id)
                 gapOut <- disp.deliverGap(id1, Some("42"))
                 cAfter <- store.getById(id1).map(_.flatMap(_.cursor))
                 termOut <- disp.terminate(id1, EventsError.forbidden("access revoked"))
                 subAfterTerm <- store.getById(id1)

                 // Short-lived subscription swept by sweepExpired
                 url2: WebhookUrl = "https://hooks.example.com/hooks/expiring"
                 r2     <- disp.subscribe("alice", ev, None, WebhookDelivery(url2, secret1), None, None, TtlSpec.Millis(20L))
                 id2     = r2.fold(e => fail(s"$e"), _.id)
                 _      <- IO.sleep(40.millis)
                 swept  <- disp.sweepExpired
                 active <- disp.activeSubscriptionIds
                 ps     <- posts.get
               yield (gapOut, cAfter, termOut, subAfterTerm, id2, swept, active, ps)
             }
      (gapOut, cAfter, termOut, subAfterTerm, id2, swept, active, ps) = res
    yield
      assertEquals(gapOut, WebhookDispatcher.DeliveryOutcome.Delivered)
      assertEquals(cAfter, Some("42"))
      assertEquals(termOut, WebhookDispatcher.DeliveryOutcome.Delivered)
      assertEquals(subAfterTerm, None)
      assert(swept.contains(id2: String))
      assert(!active.contains(id2: String))

      val gapPost = ps.find(p => p.decodeBody.isInstanceOf[WebhookBody.Gap]).getOrElse(fail("missing gap post"))
      assert(gapPost.header(WebhookSigning.WebhookIdHeader).exists(_.startsWith("msg_gap_")))
      assertEquals(gapPost.decodeBody, WebhookBody.Gap(Some("42")))

      val termPost = ps.find(p => p.decodeBody.isInstanceOf[WebhookBody.Terminated]).getOrElse(fail("missing terminated post"))
      assert(termPost.header(WebhookSigning.WebhookIdHeader).exists(_.startsWith("msg_terminated_")))
      termPost.decodeBody match
        case WebhookBody.Terminated(err) => assertEquals(err.code, ErrorCode.Forbidden)
        case other                       => fail(s"unexpected $other")

  test("WatermarkState.advanceToGap clears pre-gap entries and runSubscriptionStream stops pulling after Terminated"):
    // 1. Pre-gap entry settling after advanceToGap MUST NOT regress watermark
    val wm0              = WebhookDispatcher.WatermarkState.initial(Some("10"))
    val (wm1, preGapSeq) = wm0.register(Some("11"))
    val wmGap            = wm1.advanceToGap(Some("50"))
    val (wmAfter, chg)   = wmGap.settle(preGapSeq)
    assertEquals(wmAfter.watermark, Some("50"))
    assertEquals(chg, None)
    assertEquals(wmGap.safeCursorFor(preGapSeq), Some("50"))

    // 2. Source stream that emits Terminated followed by more items MUST stop pulling after Terminated
    for
      rng          <- SecureRandom.javaSecuritySecureRandom[IO]
      store        <- WebhookStore.inMemory[IO]
      posts        <- Ref.of[IO, List[CapturedPost]](Nil)
      wk           <- Ref.of[IO, List[String]](Nil)
      pulledAfter  <- Ref.of[IO, Boolean](false)
      termDelivered <- Deferred[IO, Unit]
      tr = new WebhookTransport[IO]:
             def post(url: WebhookUrl, headers: List[(String, String)], body: Array[Byte]) =
               val cap = CapturedPost(url, headers.toMap, body)
               posts.update(_ :+ cap) *>
                 (cap.decodeBody match
                   case WebhookBody.Terminated(_) => termDelivered.complete(()).void
                   case _                         => IO.unit
                 ) *>
                 IO.pure(Right(WebhookHttpResponse(200, Array.emptyByteArray)))
             def getWellKnown(origin: String) =
               wk.update(_ :+ origin).as(Right(WebhookHttpResponse(404, Array.emptyByteArray)))

      nonClosingStream = fs2.Stream.emit[IO, EventStreamItem](EventStreamItem.Terminated(EventsError.forbidden("done"))) ++
        fs2.Stream.eval(pulledAfter.set(true).as(EventStreamItem.Event(makeOccurrence(99, cursor = Some("99")))))
      ev = McpEvent[EmptyArgs, TestPayload](
             name = "order.created",
             description = "Orders",
             delivery = NonEmptyList.of(EventDeliveryMode.Webhook)
           ).build[IO](
             webhook = Some((_, _, _, _) => IO.pure(StreamStart[IO](Some("0"), truncated = false, nonClosingStream)))
           )
      cfg = WebhookDispatcher.Config[IO](allowlist = _ => true, expirySweepIntervalMs = 0L)
      res <- WebhookDispatcher.resource[IO](store, tr, rng, cfg).use { disp =>
               for
                 sub <- disp.subscribe("alice", ev, None, WebhookDelivery(hookUrl, secret1), None, None, TtlSpec.Default)
                 _   <- termDelivered.get.timeout(5.seconds)
                 _   <- IO.sleep(40.millis)
                 pulled <- pulledAfter.get
                 ps     <- posts.get
               yield (sub, pulled, ps)
             }
      (sub, pulled, ps) = res
    yield
      assert(sub.isRight)
      assert(!pulled, "dispatcher should not pull stream items after EventStreamItem.Terminated")
      assert(!ps.exists(p => p.decodeBody.isInstanceOf[WebhookBody.Event]), s"unexpected event post after Terminated: $ps")
