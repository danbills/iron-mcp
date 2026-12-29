package ironmcp
package events

import cats.effect.IO
import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.laws.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.commands.Commands

import scala.concurrent.duration.*
import scala.util.Try

/** Reusable stateful ScalaCheck `Commands` model for [[WebhookStore]] (used by both
  * cross-platform in-memory tests and JVM `FileWebhookStore` restart tests).
  */
private[events] abstract class WebhookStoreCommandsBase extends Commands:

  type State = WebhookStoreCommandsBase.Model
  type Sut   = WebhookStoreCommandsBase.StoreSut

  import WebhookStoreCommandsBase.*

  def supportsRestart: Boolean = false

  def canCreateNewSut(
      newState: State,
      initSuts: Iterable[State],
      runningSuts: Iterable[Sut]
  ): Boolean = true

  def initialPreCondition(state: State): Boolean = true

  def genInitialState: Gen[State] = Gen.const(Model(WebhookStoreState.empty, nowMs = 0L))

  def destroySut(sut: Sut): Unit = sut.close()

  private val principals: List[String] = List("alice", "bob", "tenant\u0000x", "")
  private val urls: List[String]       = List("https://hooks.example.com/a", "https://hooks.example.com/b")
  private val eventNames: List[String] = List("order.created", "order.paid")

  private val secrets: List[WebhookSecret] =
    (1 to 4).toList.map { i =>
      WebhookSecret
        .fromBytes(Array.tabulate[Byte](32)(j => ((i * 31 + j) & 0xff).toByte))
        .fold(e => throw new IllegalStateException(e), identity)
    }

  private val keys: List[SubscriptionKey] =
    for
      p <- principals.take(3)
      u <- urls
      n <- eventNames
    yield SubscriptionKey(p, u, n, Some(JsonObject("env" -> Json.fromString("prod"))))

  private val genKey: Gen[SubscriptionKey] = Gen.oneOf(keys)
  private val genSecret: Gen[WebhookSecret] = Gen.oneOf(secrets)
  private val genPrincipal: Gen[String] = Gen.oneOf(principals)
  private val genUrl: Gen[String] = Gen.oneOf(urls)
  private val genCategory: Gen[WebhookErrorCategory] =
    Gen.oneOf(WebhookErrorCategory.Http5xx, WebhookErrorCategory.Timeout, WebhookErrorCategory.ConnectionRefused)

  def genCommand(state: State): Gen[Command] =
    val activeKeys = state.store.subscriptions.values.filterNot(_.isExpired(state.nowMs)).map(_.key).toList
    val keyGen     = if activeKeys.nonEmpty then Gen.frequency(2 -> Gen.oneOf(activeKeys), 1 -> genKey) else genKey

    val baseGens: List[(Int, Gen[Command])] = List(
      5 -> (for
        k     <- genKey
        sec   <- genSecret
        ttl   <- Gen.option(Gen.oneOf(100L, 500L, 2000L))
        cur   <- Gen.option(Gen.choose(0, 50).map(_.toString))
        epoch <- Gen.oneOf("ep1", "ep2")
        grace <- Gen.oneOf(0L, 300L, 1000L)
        repl  <- Gen.oneOf(true, false)
      yield Upsert(k, sec, ttl, cur, epoch, grace, repl)),
      2 -> keyGen.map(Remove.apply),
      3 -> keyGen.map(Get.apply),
      2 -> Gen.const(ListActive),
      2 -> genPrincipal.map(ListForPrincipal.apply),
      3 -> (for
        k   <- keyGen
        cur <- Gen.option(Gen.choose(1, 100).map(_.toString))
      yield AdvanceCursor(k, cur)),
      3 -> (for
        k   <- keyGen
        act <- Gen.oneOf(true, false)
        err <- Gen.option(genCategory)
      yield RecordDeliveryStatus(k, act, err)),
      3 -> (for
        p   <- genPrincipal
        u   <- genUrl
        ttl <- Gen.option(Gen.oneOf(100L, 600L))
      yield MarkEndpointVerified(p, u, ttl)),
      3 -> (for
        p <- genPrincipal
        u <- genUrl
      yield IsEndpointVerified(p, u)),
      2 -> Gen.const(PurgeExpired),
      3 -> Gen.oneOf(50L, 200L, 600L, 1500L).map(AdvanceTime.apply)
    )
    val allGens = if supportsRestart then (3 -> Gen.const(RestartJournal)) :: baseGens else baseGens
    Gen.frequency(allGens*)

  final case class Upsert(
      key: SubscriptionKey,
      secret: WebhookSecret,
      ttlOffsetMs: Option[Long],
      cursor: Option[String],
      schemaEpoch: String,
      rotationGraceMs: Long,
      replaceCursor: Boolean
  ) extends Command:
    type Result = UpsertOutcome
    def preCondition(state: State): Boolean = true

    def run(sut: Sut): Result =
      val refreshBefore = ttlOffsetMs.map(sut.runtime.nowMs + _)
      sut.run(
        sut.current.upsert(
          key = key,
          secret = secret,
          refreshBeforeMs = refreshBefore,
          cursor = cursor,
          schemaEpoch = schemaEpoch,
          rotationGraceMs = rotationGraceMs,
          replaceCursor = replaceCursor
        )
      )

    private def modelTransition(state: State): (State, UpsertOutcome) =
      val nowMs         = state.nowMs
      val refreshBefore = ttlOffsetMs.map(nowMs + _)
      val s             = state.store
      val expired       = s.expiredSubscriptionIds(nowMs)
      val purgeEvt      = if expired.isEmpty then Nil else List(WebhookStoreEvent.ExpiredPurged(expired, nowMs))
      val idStr         = key.id: String
      val liveMatch     = s.subscriptions.get(idStr).filterNot(_.isExpired(nowMs))
      val (isRefresh, prevStatus, prevSecret, effectiveCursor) = liveMatch match
        case Some(existing) =>
          val rotated =
            if existing.secret != secret && rotationGraceMs > 0L then
              Some(PreviousSecret(existing.secret, nowMs + rotationGraceMs))
            else existing.previousSecret.filter(_.graceUntilMs > nowMs)
          val nextCursor = if replaceCursor then cursor else existing.cursor.orElse(cursor)
          (true, Some(existing.deliveryStatus), rotated, nextCursor)
        case None =>
          (false, None, None, cursor)
      val subEvt = WebhookStoreEvent.Subscribed(
        key = key,
        id = key.id,
        secret = secret,
        previousSecret = prevSecret,
        refreshBeforeMs = refreshBefore,
        cursor = effectiveCursor,
        schemaEpoch = schemaEpoch,
        atMs = nowMs
      )
      val after = (purgeEvt :+ subEvt).foldLeft(s)((acc, e) => acc(e))
      val saved = after.subscriptions.getOrElse(
        idStr,
        throw new IllegalStateException(s"missing subscription $idStr after model upsert")
      )
      (state.copy(store = after), UpsertOutcome(saved, isRefresh, prevStatus))

    def nextState(state: State): State = modelTransition(state)._1

    def postCondition(state: State, result: Try[Result]): Prop =
      val expected = modelTransition(state)._2
      EffectCommands.tagCommand("Upsert")(
        result.fold(
          err => Prop.falsified :| s"Upsert failed: $err",
          actual => Prop(actual == expected) :| s"Upsert mismatch:\n  actual  =$actual\n  expected=$expected"
        )
      )

  final case class Remove(key: SubscriptionKey) extends Command:
    type Result = Option[WebhookSubscription]
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.remove(key))
    def nextState(state: State): State =
      val idStr = key.id: String
      state.store.subscriptions.get(idStr).filterNot(_.isExpired(state.nowMs)) match
        case Some(_) => state.copy(store = state.store(WebhookStoreEvent.Unsubscribed(key.id, state.nowMs)))
        case None    => state
    def postCondition(state: State, result: Try[Result]): Prop =
      val expected = state.store.subscriptions.get(key.id: String).filterNot(_.isExpired(state.nowMs))
      EffectCommands.tagCommand("Remove")(
        result.fold(
          err => Prop.falsified :| s"Remove failed: $err",
          actual => Prop(actual == expected) :| s"Remove mismatch: actual=$actual expected=$expected"
        )
      )

  final case class Get(key: SubscriptionKey) extends Command:
    type Result = Option[WebhookSubscription]
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.get(key))
    def nextState(state: State): State      = state
    def postCondition(state: State, result: Try[Result]): Prop =
      val expected = state.store.subscriptions.get(key.id: String).filterNot(_.isExpired(state.nowMs))
      EffectCommands.tagCommand("Get")(
        result.fold(
          err => Prop.falsified :| s"Get failed: $err",
          actual => Prop(actual == expected) :| s"Get mismatch: actual=$actual expected=$expected"
        )
      )

  case object ListActive extends Command:
    type Result = List[WebhookSubscription]
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.listActive)
    def nextState(state: State): State      = state
    def postCondition(state: State, result: Try[Result]): Prop =
      val expected = state.store.subscriptions.valuesIterator.filterNot(_.isExpired(state.nowMs)).toSet
      EffectCommands.tagCommand("ListActive")(
        result.fold(
          err => Prop.falsified :| s"ListActive failed: $err",
          actual => Prop(actual.toSet == expected && actual.size == expected.size) :| s"ListActive mismatch: actual=$actual expected=$expected"
        )
      )

  final case class ListForPrincipal(principal: String) extends Command:
    type Result = List[WebhookSubscription]
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.listForPrincipal(principal))
    def nextState(state: State): State      = state
    def postCondition(state: State, result: Try[Result]): Prop =
      val expected = state.store.subscriptions.valuesIterator
        .filterNot(_.isExpired(state.nowMs))
        .filter(_.key.principal == principal)
        .toSet
      EffectCommands.tagCommand("ListForPrincipal")(
        result.fold(
          err => Prop.falsified :| s"ListForPrincipal failed: $err",
          actual => Prop(actual.toSet == expected && actual.size == expected.size) :| s"ListForPrincipal mismatch"
        )
      )

  final case class AdvanceCursor(key: SubscriptionKey, cursor: Option[String]) extends Command:
    type Result = Unit
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.advanceCursor(key.id, cursor))
    def nextState(state: State): State =
      state.store.subscriptions.get(key.id: String).filterNot(_.isExpired(state.nowMs)) match
        case Some(_) => state.copy(store = state.store(WebhookStoreEvent.CursorAdvanced(key.id, cursor, state.nowMs)))
        case None    => state
    def postCondition(state: State, result: Try[Result]): Prop =
      EffectCommands.tagCommand("AdvanceCursor")(result.fold(e => Prop.falsified :| s"$e", _ => Prop.passed))

  final case class RecordDeliveryStatus(
      key: SubscriptionKey,
      active: Boolean,
      lastError: Option[WebhookErrorCategory]
  ) extends Command:
    type Result = Unit
    private val status = DeliveryStatus(active = active, lastError = lastError)
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.recordDeliveryStatus(key.id, status))
    def nextState(state: State): State =
      state.store.subscriptions.get(key.id: String).filterNot(_.isExpired(state.nowMs)) match
        case Some(_) => state.copy(store = state.store(WebhookStoreEvent.DeliveryRecorded(key.id, status, state.nowMs)))
        case None    => state
    def postCondition(state: State, result: Try[Result]): Prop =
      EffectCommands.tagCommand("RecordDeliveryStatus")(result.fold(e => Prop.falsified :| s"$e", _ => Prop.passed))

  final case class MarkEndpointVerified(principal: String, url: String, ttlMs: Option[Long]) extends Command:
    type Result = Unit
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.markEndpointVerified(principal, url, ttlMs))
    def nextState(state: State): State =
      val expiresAt = ttlMs.filter(_ > 0L).map(state.nowMs + _)
      state.copy(store = state.store(WebhookStoreEvent.EndpointVerified(principal, url, state.nowMs, expiresAt)))
    def postCondition(state: State, result: Try[Result]): Prop =
      EffectCommands.tagCommand("MarkEndpointVerified")(result.fold(e => Prop.falsified :| s"$e", _ => Prop.passed))

  final case class IsEndpointVerified(principal: String, url: String) extends Command:
    type Result = Boolean
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.isEndpointVerified(principal, url))
    def nextState(state: State): State      = state
    def postCondition(state: State, result: Try[Result]): Prop =
      val expected = state.store.verifiedFor(principal, url, state.nowMs)
      EffectCommands.tagCommand("IsEndpointVerified")(
        result.fold(
          err => Prop.falsified :| s"IsEndpointVerified failed: $err",
          actual => Prop(actual == expected) :| s"IsEndpointVerified($principal, $url) at ${state.nowMs}: actual=$actual expected=$expected"
        )
      )

  case object PurgeExpired extends Command:
    type Result = List[String]
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.run(sut.current.purgeExpired)
    def nextState(state: State): State =
      val expired = state.store.expiredSubscriptionIds(state.nowMs)
      if expired.isEmpty then state
      else state.copy(store = state.store(WebhookStoreEvent.ExpiredPurged(expired, state.nowMs)))
    def postCondition(state: State, result: Try[Result]): Prop =
      val expected = state.store.expiredSubscriptionIds(state.nowMs).toSet
      EffectCommands.tagCommand("PurgeExpired")(
        result.fold(
          err => Prop.falsified :| s"PurgeExpired failed: $err",
          actual => Prop(actual.toSet == expected && actual.size == expected.size) :| s"PurgeExpired mismatch: actual=$actual expected=$expected"
        )
      )

  final case class AdvanceTime(dtMs: Long) extends Command:
    type Result = Unit
    def preCondition(state: State): Boolean = true
    def run(sut: Sut): Result               = sut.runtime.advance(dtMs.millis)
    def nextState(state: State): State      = state.copy(nowMs = state.nowMs + dtMs)
    def postCondition(state: State, result: Try[Result]): Prop =
      EffectCommands.tagCommand("AdvanceTime")(result.fold(e => Prop.falsified :| s"$e", _ => Prop.passed))

  case object RestartJournal extends Command:
    type Result = List[WebhookSubscription]
    def preCondition(state: State): Boolean = supportsRestart
    def run(sut: Sut): Result =
      sut.restart()
      sut.run(sut.current.listActive)
    def nextState(state: State): State = state
    def postCondition(state: State, result: Try[Result]): Prop =
      val expected = state.store.subscriptions.valuesIterator.filterNot(_.isExpired(state.nowMs)).toSet
      EffectCommands.tagCommand("RestartJournal")(
        result.fold(
          err => Prop.falsified :| s"RestartJournal failed: $err",
          actual => Prop(actual.toSet == expected && actual.size == expected.size) :| s"RestartJournal mismatch: actual=$actual expected=$expected"
        )
      )

private[events] object WebhookStoreCommandsBase:

  final case class Model(store: WebhookStoreState, nowMs: Long)

  final class StoreSut(
      val runtime: TestRuntime,
      private var store: WebhookStore[IO],
      private var release: IO[Unit],
      reopenFn: TestRuntime => (WebhookStore[IO], IO[Unit]),
      cleanupFn: () => Unit = () => ()
  ):
    def current: WebhookStore[IO] = store
    def run[A](io: IO[A]): A      = runtime.run(io)
    def restart(): Unit =
      runtime.run(release)
      val (nextStore, nextRelease) = reopenFn(runtime)
      store = nextStore
      release = nextRelease
    def close(): Unit =
      try runtime.run(release)
      finally cleanupFn()

  val baseCoverage: List[Coverage] = List(
    Coverage.hit("Upsert"),
    Coverage.hit("Remove"),
    Coverage.hit("Get"),
    Coverage.hit("ListActive"),
    Coverage.hit("ListForPrincipal"),
    Coverage.hit("AdvanceCursor"),
    Coverage.hit("RecordDeliveryStatus"),
    Coverage.hit("MarkEndpointVerified"),
    Coverage.hit("IsEndpointVerified"),
    Coverage.hit("PurgeExpired"),
    Coverage.hit("AdvanceTime")
  )

/** Shared JVM + Scala Native stateful `Commands` suite for [[ReplayBuffer]] and [[WebhookStore]]. */
class EventsCommandsSuite extends LawSuite:

  // ---------------------------------------------------------------------------
  // 1. ReplayBufferCommands
  // ---------------------------------------------------------------------------

  private object ReplayBufferCommands extends Commands:

    final case class Model(
        replay: ReplayState,
        maxRetained: Int,
        maxRetentionMs: Option[Long],
        nowMs: Long,
        nextEventNum: Int
    )

    type State = Model
    type Sut   = EffectSut[ReplayBuffer[IO]]

    def canCreateNewSut(newState: State, initSuts: Iterable[State], runningSuts: Iterable[Sut]): Boolean = true
    def initialPreCondition(state: State): Boolean                                                        = true
    def destroySut(sut: Sut): Unit                                                                        = sut.close()

    def genInitialState: Gen[State] =
      for
        maxRetained    <- Gen.oneOf(1, 3, 5, 8)
        maxRetentionMs <- Gen.option(Gen.oneOf(300L, 1000L))
      yield Model(ReplayState.empty, maxRetained, maxRetentionMs, nowMs = 0L, nextEventNum = 1)

    def newSut(state: State): Sut =
      EffectSut.fromIO(ReplayBuffer.inMemory[IO](state.maxRetained, state.maxRetentionMs), seed = 0L)

    private def makeOcc(n: Int): EventOccurrence =
      EventOccurrence(
        eventId = s"evt-$n".assume[Not[Empty]],
        name = "order.created",
        timestamp = "2026-12-17T12:00:00Z",
        data = JsonObject("seq" -> Json.fromInt(n))
      )

    private def genCursorFor(state: State): Gen[Option[String]] =
      val floor = state.replay.floorSeq
      val head  = state.replay.headSeq
      Gen.frequency(
        2 -> Gen.const(None),
        4 -> Gen.choose(floor, head).map(c => Some(c.toString)),
        2 -> Gen.const(Some((floor - 1L).toString)),
        1 -> Gen.const(Some((head + 2L).toString)),
        1 -> Gen.const(Some("invalid-cursor"))
      )

    def genCommand(state: State): Gen[Command] =
      Gen.frequency(
        5 -> Gen.const(PublishEvent(state.nextEventNum)),
        2 -> Gen.const(CurrentCursor),
        4 -> (for
          cur <- genCursorFor(state)
          age <- Gen.option(Gen.oneOf(100L, 500L, 2000L))
          max <- Gen.option(Gen.choose(1, 4))
        yield Poll(cur, age, max)),
        3 -> (for
          cur  <- genCursorFor(state)
          page <- Gen.choose(1, 3)
        yield PaginatedPoll(cur, page)),
        3 -> Gen.oneOf(50L, 200L, 600L).map(AdvanceTime.apply)
      )

    final case class PublishEvent(eventNum: Int) extends Command:
      type Result = EventOccurrence
      def preCondition(state: State): Boolean = eventNum == state.nextEventNum
      def run(sut: Sut): Result               = sut.run(sut.value.publish(makeOcc(eventNum)))
      def nextState(state: State): State =
        val (nextReplay, _) = state.replay.append(makeOcc(eventNum), state.nowMs, state.maxRetained, state.maxRetentionMs)
        state.copy(replay = nextReplay, nextEventNum = state.nextEventNum + 1)
      def postCondition(state: State, result: Try[Result]): Prop =
        val expected = makeOcc(eventNum).copy(cursor = Some(state.replay.nextSeq.toString))
        EffectCommands.tagCommand("Publish")(
          result.fold(
            err => Prop.falsified :| s"PublishEvent failed: $err",
            actual => Prop(actual == expected) :| s"PublishEvent mismatch: actual=$actual expected=$expected"
          )
        )

    case object CurrentCursor extends Command:
      type Result = Option[String]
      def preCondition(state: State): Boolean = true
      def run(sut: Sut): Result               = sut.run(sut.value.currentCursor)
      def nextState(state: State): State      = state
      def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("CurrentCursor")(
          result.fold(
            err => Prop.falsified :| s"CurrentCursor failed: $err",
            actual => Prop(actual.contains(state.replay.headCursor)) :| s"actual=$actual expected=${state.replay.headCursor}"
          )
        )

    final case class Poll(cursor: Option[String], maxAgeMs: Option[Long], maxEvents: Option[Int]) extends Command:
      type Result = PollOutcome
      def preCondition(state: State): Boolean = true
      def run(sut: Sut): Result               = sut.run(sut.value.poll(cursor, maxAgeMs, maxEvents))
      def nextState(state: State): State      = state
      def postCondition(state: State, result: Try[Result]): Prop =
        val (avail, startCursor, trunc) = state.replay.replayFrom(cursor, maxAgeMs, state.nowMs, state.maxRetentionMs)
        val (taken, hasMore) = maxEvents match
          case Some(limit) if avail.size > limit => (avail.take(limit), true)
          case _                                 => (avail, false)
        val expectedCur  = taken.lastOption.map(_.seq.toString).getOrElse(startCursor)
        val expectedEvts = taken.map(_.occurrence.withoutCursor).toList
        EffectCommands.tagCommand("Poll")(
          result.fold(
            err => Prop.falsified :| s"Poll failed: $err",
            out =>
              Prop(
                out.events == expectedEvts &&
                  out.cursor.contains(expectedCur) &&
                  out.truncated == trunc &&
                  out.hasMore == hasMore &&
                  out.events.forall(_.cursor.isEmpty)
              ) :| s"Poll mismatch: actual=$out expected=(evts=${expectedEvts.size}, cur=$expectedCur, trunc=$trunc, more=$hasMore)"
          )
        )

    final case class PaginatedPoll(cursor: Option[String], pageSize: Int) extends Command:
      type Result = (List[EventOccurrence], Option[String], Boolean)
      def preCondition(state: State): Boolean = true
      def run(sut: Sut): Result =
        def loop(cur: Option[String], acc: List[EventOccurrence], firstTrunc: Option[Boolean], guard: Int): IO[Result] =
          sut.value.poll(cur, None, Some(pageSize)).flatMap { out =>
            val nextAcc = acc ++ out.events
            val trunc   = firstTrunc.getOrElse(out.truncated)
            if !out.hasMore || guard > 50 then IO.pure((nextAcc, out.cursor, trunc))
            else loop(out.cursor, nextAcc, Some(trunc), guard + 1)
          }
        sut.run(loop(cursor, Nil, None, 0))
      def nextState(state: State): State = state
      def postCondition(state: State, result: Try[Result]): Prop =
        val (avail, startCursor, trunc) = state.replay.replayFrom(cursor, None, state.nowMs, state.maxRetentionMs)
        val expectedCur                 = avail.lastOption.map(_.seq.toString).getOrElse(startCursor)
        val expectedEvts                = avail.map(_.occurrence.withoutCursor).toList
        EffectCommands.tagCommand("PaginatedPoll")(
          result.fold(
            err => Prop.falsified :| s"PaginatedPoll failed: $err",
            { case (evts, cur, firstTrunc) =>
              Prop(evts == expectedEvts && cur.contains(expectedCur) && firstTrunc == trunc && evts.forall(_.cursor.isEmpty)) :|
                s"PaginatedPoll mismatch: actual=($evts, $cur, $firstTrunc) expected=($expectedEvts, $expectedCur, $trunc)"
            }
          )
        )

    final case class AdvanceTime(dtMs: Long) extends Command:
      type Result = Unit
      def preCondition(state: State): Boolean = true
      def run(sut: Sut): Result               = sut.advance(dtMs.millis)
      def nextState(state: State): State      = state.copy(nowMs = state.nowMs + dtMs)
      def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("AdvanceTime")(result.fold(e => Prop.falsified :| s"$e", _ => Prop.passed))

  checkLaws(
    EffectCommands.laws(
      "ReplayBuffer.inMemory",
      ReplayBufferCommands,
      coverage = List(
        Coverage.hit("Publish"),
        Coverage.hit("CurrentCursor"),
        Coverage.hit("Poll"),
        Coverage.hit("PaginatedPoll"),
        Coverage.hit("AdvanceTime")
      ),
      scale = 0.5
    )
  )

  // ---------------------------------------------------------------------------
  // 2. InMemoryWebhookStoreCommands
  // ---------------------------------------------------------------------------

  private object InMemoryWebhookStoreCommands extends WebhookStoreCommandsBase:
    def newSut(state: State): Sut =
      val rt    = TestRuntime(0L)
      val store = rt.run(WebhookStore.inMemory[IO])
      new WebhookStoreCommandsBase.StoreSut(
        runtime = rt,
        store = store,
        release = IO.unit,
        reopenFn = _ => (store, IO.unit)
      )

  checkLaws(
    EffectCommands.laws(
      "WebhookStore.inMemory",
      InMemoryWebhookStoreCommands,
      coverage = WebhookStoreCommandsBase.baseCoverage,
      scale = 0.5
    )
  )
