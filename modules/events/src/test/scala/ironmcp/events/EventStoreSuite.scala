package ironmcp
package events

import cats.effect.{Deferred, IO}
import io.circe.JsonObject
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import munit.CatsEffectSuite

class EventStoreSuite extends CatsEffectSuite:

  private def makeOccurrence(n: Int): EventOccurrence =
    EventOccurrence(
      eventId = s"evt-$n".assume[Not[Empty]],
      name = "order.created",
      timestamp = "2026-12-17T12:00:00Z",
      data = JsonObject("seq" -> n.asJson)
    )

  test("ReplayBuffer poll supports bootstrap, cursor replay, maxEvents/hasMore, bounded retention truncation, and maxAgeMs"):
    // Pure ReplayState tests for exact time-based maxAgeMs and retention ceiling
    val s0       = ReplayState.empty
    val (s1, _)  = s0.append(makeOccurrence(1), nowMs = 1000L, maxRetained = 10, maxRetentionMs = None)
    val (s2, _)  = s1.append(makeOccurrence(2), nowMs = 5000L, maxRetained = 10, maxRetentionMs = None)
    val (s3, _)  = s2.append(makeOccurrence(3), nowMs = 9000L, maxRetained = 10, maxRetentionMs = None)

    // maxAgeMs = 6000 at nowMs = 10000 -> cutoff 4000 -> skips event 1 (t=1000), keeps 2 & 3 with truncated = true
    val (aged, startCur, truncated) = s3.replayFrom(Some("0"), Some(6000L), nowMs = 10000L, maxRetentionMs = None)
    assertEquals(aged.map(_.seq), Vector(2L, 3L))
    assertEquals(startCur, "1")
    assert(truncated)

    // In-memory ReplayBuffer end-to-end
    for
      buf   <- ReplayBuffer.inMemory[IO](maxRetained = 3)
      boot  <- buf.poll(None, None, None)
      _     <- buf.publish(makeOccurrence(1))
      _     <- buf.publish(makeOccurrence(2))
      _     <- buf.publish(makeOccurrence(3))
      p1    <- buf.poll(boot.cursor, None, maxEvents = Some(2))
      p2    <- buf.poll(p1.cursor, None, maxEvents = Some(2))
      // Push 2 more so events 1 and 2 are evicted (floorSeq = 2)
      _     <- buf.publish(makeOccurrence(4))
      _     <- buf.publish(makeOccurrence(5))
      stale <- buf.poll(Some("0"), None, None)
    yield
      assertEquals(boot.events, Nil)
      assertEquals(boot.cursor, Some("0"))
      assert(!boot.truncated)

      assertEquals(p1.events.map(_.eventId: String), List("evt-1", "evt-2"))
      assertEquals(p1.cursor, Some("2"))
      assert(p1.hasMore)
      assert(!p1.truncated)
      assert(p1.events.forall(_.cursor.isEmpty))

      assertEquals(p2.events.map(_.eventId: String), List("evt-3"))
      assertEquals(p2.cursor, Some("3"))
      assert(!p2.hasMore)

      assert(stale.truncated)
      assertEquals(stale.events.map(_.eventId: String), List("evt-3", "evt-4", "evt-5"))
      assertEquals(stale.cursor, Some("5"))

  test("ReplayBuffer subscribe replays backlog atomically then delivers live events, errors, and termination"):
    for
      buf   <- ReplayBuffer.inMemory[IO]()
      _     <- buf.publish(makeOccurrence(1))
      start <- buf.subscribe(Some("0"), None)
      ready <- Deferred[IO, Unit]
      items <- start.stream.take(4).compile.toList.start
      _     <- IO.cede
      _     <- buf.publish(makeOccurrence(2))
      _     <- buf.emitError(JsonRpcError(ErrorCode.InternalError, "transient"))
      _     <- buf.terminate(EventsError.forbidden("revoked"))
      _     <- ready.complete(())
      got   <- items.joinWithNever
    yield
      assertEquals(start.cursor, Some("0"))
      assert(!start.truncated)
      assertEquals(got.size, 4)
      got(0) match
        case EventStreamItem.Event(o) =>
          assertEquals(o.eventId: String, "evt-1")
          assertEquals(o.cursor, Some("1"))
        case other => fail(s"expected Event 1, got $other")
      got(1) match
        case EventStreamItem.Event(o) =>
          assertEquals(o.eventId: String, "evt-2")
          assertEquals(o.cursor, Some("2"))
        case other => fail(s"expected Event 2, got $other")
      assert(got(2).isInstanceOf[EventStreamItem.Error])
      assert(got(3).isInstanceOf[EventStreamItem.Terminated])

  test("nonReplayable ReplayBuffer always reports null cursor and delivers live events only"):
    for
      buf   <- ReplayBuffer.nonReplayable[IO]()
      poll  <- buf.poll(Some("1"), Some(1000L), None)
      start <- buf.subscribe(Some("1"), Some(1000L))
      f     <- start.stream.take(1).compile.toList.start
      _     <- IO.cede
      _     <- buf.publish(makeOccurrence(10))
      got   <- f.joinWithNever
    yield
      assertEquals(poll.cursor, None)
      assert(!poll.truncated)
      assertEquals(start.cursor, None)
      assert(!start.truncated)
      assertEquals(got.size, 1)
      got.head match
        case EventStreamItem.Event(o) => assertEquals(o.cursor, None)
        case other                    => fail(s"unexpected $other")

  test("WebhookStore handles upsert, secret rotation dual-signing, reactivation, cursor watermark, and endpoint verification cache"):
    val sec1 = WebhookSecret.fromBytes(Array.fill[Byte](32)(1)).fold(fail(_), identity)
    val sec2 = WebhookSecret.fromBytes(Array.fill[Byte](32)(2)).fold(fail(_), identity)
    val key  = SubscriptionKey("alice", "https://hooks.example.com/cb", "order.created", Some(JsonObject("env" -> "prod".asJson)))

    for
      store <- WebhookStore.inMemory[IO]
      now   <- IO.realTime.map(_.toMillis)
      // Initial subscribe
      u1 <- store.upsert(key, sec1, refreshBeforeMs = Some(now + 60000L), cursor = Some("10"), schemaEpoch = "v1")
      // Suspend delivery
      _  <- store.recordDeliveryStatus(u1.subscription.id, DeliveryStatus(active = false, lastError = Some(WebhookErrorCategory.Http5xx)))
      _  <- store.advanceCursor(u1.subscription.id, Some("15"))
      // Refresh with rotated secret -> reactivates, keeps watermark 15, preserves previous secret for dual-signing
      u2 <- store.upsert(key, sec2, refreshBeforeMs = None, cursor = Some("10"), schemaEpoch = "v1", rotationGraceMs = 30000L)
      // Endpoint verification is per-(principal, url)
      v0 <- store.isEndpointVerified("alice", "https://hooks.example.com/cb")
      _  <- store.markEndpointVerified("alice", "https://hooks.example.com/cb")
      v1 <- store.isEndpointVerified("alice", "https://hooks.example.com/cb")
      v2 <- store.isEndpointVerified("bob", "https://hooks.example.com/cb")
      rm <- store.remove(key)
      g0 <- store.get(key)
    yield
      assert(!u1.isRefresh)
      assertEquals(u1.previousStatus, None)

      assert(u2.isRefresh)
      assertEquals(u2.previousStatus.map(_.active), Some(false))
      assertEquals(u2.previousStatus.flatMap(_.lastError), Some(WebhookErrorCategory.Http5xx))
      assertEquals(u2.subscription.deliveryStatus.active, true)
      assertEquals(u2.subscription.cursor, Some("15"))
      assertEquals(u2.subscription.refreshBeforeMs, None)
      assertEquals(u2.subscription.activeSecrets(now + 1000L), List(sec2, sec1))

      assert(!v0)
      assert(v1)
      assert(!v2)
      assert(rm.isDefined)
      assertEquals(g0, None)
