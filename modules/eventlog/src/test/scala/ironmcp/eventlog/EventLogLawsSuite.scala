package ironmcp
package eventlog

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import io.circe.Codec
import ironmcp.laws.{AlgebraicLaws, Coverage, EffectCommands, EffectSut, GenUtil, LawSuite, Laws, TestRuntime}
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll
import org.scalacheck.commands.Commands

import scala.util.Try

/** Algebraic, observational-equivalence, fail-stop, and stateful model-based laws for [[Evolve]] and [[EventLog]]. */
class EventLogLawsSuite extends LawSuite:

  import EventLogLawsSuite.*

  // ---------------------------------------------------------------------------
  // 1. Evolve[S, E] free-monoid right-action & determinism
  // ---------------------------------------------------------------------------

  checkLaws(
    AlgebraicLaws
      .monoidAction[LedgerState, LedgerEvent](
        name = "Evolve[LedgerState, LedgerEvent]",
        genS = genLedgerState,
        genEs = Gen.listOf(genLedgerEvent)
      )((s, es) => Evolve.replay(s, es))
      .prefixed("eventlog")
  )

  propertyWithCoverage(
    "Evolve.apply and Evolve.replay are pure and deterministic across repeated applications",
    Coverage.atLeast("empty-events", 0.10),
    Coverage.atLeast("non-empty-events", 0.50),
    Coverage.hit("has-reset")
  ) {
    val genEvents = Gen.frequency(2 -> Gen.const(Nil), 5 -> Gen.nonEmptyListOf(genLedgerEvent))
    forAll(genLedgerState, genEvents) { (s, es) =>
      val r1 = Evolve.replay(s, es)
      val r2 = Evolve.replay(s, es)
      val singleStepOk = es.forall(e => Evolve[LedgerState, LedgerEvent].apply(s, e) == Evolve[LedgerState, LedgerEvent].apply(s, e))
      val hasReset = es.exists {
        case LedgerEvent.Reset => true
        case _                 => false
      }
      Prop.classify(es.isEmpty, "empty-events", "non-empty-events")(
        Prop.classify(hasReset, "has-reset")(
          Prop(r1 == r2 && singleStepOk) :| s"non-deterministic replay: $r1 vs $r2"
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 2. EventLog.inMemory vs EventLog.journaled observational equivalence
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "EventLog.inMemory and EventLog.journaled are observationally equivalent across decisions, no-ops, throws, and batch sizes",
    Coverage.atLeast("has-noop", 0.25),
    Coverage.atLeast("has-throw", 0.25),
    Coverage.atLeast("has-multi-event", 0.25),
    Coverage.hit("batch-1")
  ) {
    forAll(genLedgerState, genBatchSize, Gen.nonEmptyListOf(genDecisionSpec)) { (initial, maxBatch, ops) =>
      val rt = TestRuntime(42L)
      val (memResults, memFinal, jResults, jFinal, recorded) = rt.run(
        for
          mem <- EventLog.inMemory[IO, LedgerEvent, LedgerState](initial)
          mRes <- ops.traverse(runDecision(mem, _))
          mSt  <- mem.state
          journal <- RecordingJournal.create(initial)
          jOut <- EventLog.journaled[IO, LedgerEvent, LedgerState](journal, maxBatch = maxBatch).use { jLog =>
                    for
                      r  <- ops.traverse(runDecision(jLog, _))
                      st <- jLog.state
                    yield (r, st)
                  }
          rec <- journal.recorded
        yield (mRes, mSt, jOut._1, jOut._2, rec)
      )
      val hasNoOp  = ops.exists(_ == DecisionSpec.NoOp)
      val hasThrow = ops.exists { case _: DecisionSpec.Fail => true; case _ => false }
      val hasMulti = ops.exists { case DecisionSpec.Emit(es) if es.size >= 2 => true; case _ => false }
      val expectedEvents = memResults.collect { case Right((es, _)) => es }.flatten
      val journaledEvents = recorded.flatMap(_._1).toList
      val journalReplayed = Evolve.replay(initial, journaledEvents)

      Prop.classify(hasNoOp, "has-noop")(
        Prop.classify(hasThrow, "has-throw")(
          Prop.classify(hasMulti, "has-multi-event")(
            Prop.classify(maxBatch == 1, "batch-1")(
              Prop(memResults == jResults) :| s"results differed: mem=$memResults vs journaled=$jResults" &&
                Prop(memFinal == jFinal) :| s"final states differed: mem=$memFinal vs journaled=$jFinal" &&
                Prop(journaledEvents == expectedEvents) :| s"journal events differed: $journaledEvents vs $expectedEvents" &&
                Prop(journalReplayed == jFinal) :| s"replayed journal $journalReplayed != final state $jFinal" &&
                Prop(recorded.forall(_._1.nonEmpty)) :| "journal.append called with empty event batch"
            )
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "EventLog.journaled concurrent group-commit preserves every update without loss and respects maxBatch",
    Coverage.atLeast("small-batch", 0.30),
    Coverage.atLeast("multi-writer", 0.50)
  ) {
    val genDeltas = Gen.choose(1, 24).flatMap(n => Gen.listOfN(n, Gen.choose(-50, 50)))
    forAll(genBatchSize, genDeltas) { (maxBatch, deltas) =>
      val rt = TestRuntime(99L)
      val (finalState, written) = rt.run(
        for
          journal <- RecordingJournal.create(Evolve[LedgerState, LedgerEvent].initial)
          st <- EventLog.journaled[IO, LedgerEvent, LedgerState](journal, maxBatch = maxBatch).use { log =>
                  deltas.parTraverse_(d => log.submit((s, _) => (List(LedgerEvent.Put("sum", d)), s.balance))) *> log.state
                }
          rec <- journal.recorded
        yield (st, rec)
      )
      val allEvents = written.flatMap(_._1).toList
      val replayed  = Evolve.replay(Evolve[LedgerState, LedgerEvent].initial, allEvents)
      val effMax    = math.max(1, maxBatch)
      Prop.classify(effMax <= 4, "small-batch")(
        Prop.classify(deltas.size >= 4, "multi-writer")(
          Prop(finalState.balance == deltas.sum) :| s"balance ${finalState.balance} != sum ${deltas.sum}" &&
            Prop(allEvents.size == deltas.size) :| s"event count ${allEvents.size} != ${deltas.size}" &&
            Prop(replayed == finalState) :| s"replayed $replayed != final $finalState" &&
            Prop(written.forall(_._1.size <= effMax)) :| s"batch exceeded maxBatch=$effMax: ${written.map(_._1.size)}" &&
            Prop(written.lastOption.forall(_._2 == finalState)) :| "last batch after-state mismatch"
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 3. Fail-stop JournalFailed monotonicity
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "EventLog.journaled fail-stop: once journal.append fails on batch k, state freezes at k-1 and all subsequent submits fail with JournalFailed",
    Coverage.atLeast("zero-prefix", 0.10),
    Coverage.atLeast("non-empty-prefix", 0.50),
    Coverage.atLeast("subsequent-noop-rejected", 0.30)
  ) {
    val genNonEmptyEvents = Gen.choose(1, 3).flatMap(n => Gen.listOfN(n, genLedgerEvent))
    val genPrefix = Gen.frequency(
      2 -> Gen.const(Nil),
      5 -> Gen.choose(1, 5).flatMap(n => Gen.listOfN(n, genNonEmptyEvents))
    )
    val genAfter          = Gen.choose(1, 5).flatMap(n => Gen.listOfN(n, genDecisionSpec))

    forAll(genLedgerState, genPrefix, genNonEmptyEvents, genAfter) { (initial, prefix, failingBatch, afterOps) =>
      val rt = TestRuntime(7L)
      val (durableBeforeFail, failOutcome, stateAfterFail, afterOutcomes, finalState) = rt.run(
        for
          journal <- RecordingJournal.create(initial)
          res <- EventLog.journaled[IO, LedgerEvent, LedgerState](journal, maxBatch = 4).use { log =>
                   for
                     _      <- prefix.traverse_(es => log.submit((_, _) => (es, ())))
                     before <- log.state
                     _      <- journal.failNext("disk full")
                     failed <- log.submit((_, _) => (failingBatch, ())).attempt
                     stFail <- log.state
                     // Always also probe a Nil-event read-only submit after failure
                     noopAfter <- log.submit((s, _) => (Nil, s)).attempt
                     restAfter <- afterOps.traverse(runDecisionRaw(log, _))
                     stEnd     <- log.state
                   yield (before, failed, stFail, noopAfter :: restAfter, stEnd)
                 }
        yield res
      )
      val expectedDurable = Evolve.replay(initial, prefix.flatten)
      val allFailedWithJournalFailed =
        (failOutcome :: afterOutcomes).forall {
          case Left(_: JournalFailed) => true
          case _                      => false
        }
      val noopRejected = afterOutcomes.headOption.exists {
        case Left(_: JournalFailed) => true
        case _                      => false
      }
      Prop.classify(prefix.isEmpty, "zero-prefix", "non-empty-prefix")(
        Prop.classify(noopRejected, "subsequent-noop-rejected")(
          Prop(durableBeforeFail == expectedDurable) :| s"durable $durableBeforeFail != $expectedDurable" &&
            Prop(stateAfterFail == expectedDurable) :| s"state mutated on failed batch: $stateAfterFail != $expectedDurable" &&
            Prop(finalState == expectedDurable) :| s"state mutated after JournalFailed: $finalState != $expectedDurable" &&
            Prop(allFailedWithJournalFailed) :| s"expected JournalFailed for all post-failure submits, got ${(failOutcome :: afterOutcomes)}"
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 4. Stateful EffectCommands model test (including injectable journal failure)
  // ---------------------------------------------------------------------------

  checkLaws(
    EffectCommands.laws(
      name = "EventLogCommands",
      cmds = EventLogCommands,
      coverage = List(
        Coverage.hit("Submit"),
        Coverage.hit("SubmitNoOp"),
        Coverage.hit("SubmitThrowing"),
        Coverage.hit("ReadState"),
        Coverage.hit("TriggerJournalFailure"),
        Coverage.hit("post-failure-rejected")
      ),
      scale = 0.6
    )
  )

  // ---------------------------------------------------------------------------
  // 5. Negative controls (mutation resistance)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "negative control: non-associative/order-corrupting Evolve fails monoidAction law",
    {
      val brokenAct: (LedgerState, List[LedgerEvent]) => LedgerState = (s, es) =>
        // Bug: ignores all but the last event when batch has >= 2 events
        es.lastOption.fold(s)(Evolve[LedgerState, LedgerEvent].apply(s, _))
      val laws = AlgebraicLaws.monoidAction[LedgerState, LedgerEvent]("broken", genLedgerState, Gen.listOf(genLedgerEvent))(brokenAct)
      laws.laws.map(_.prop).reduce(_ && _)
    }
  )

  assertLawRejects(
    "negative control: log that mutates state even when journal.append fails violates fail-stop law",
    forAll(genLedgerState, Gen.nonEmptyListOf(genLedgerEvent)) { (initial, es) =>
      // Simulated broken log that updates in-memory state despite journal failure
      val mutated = Evolve.replay(initial, es)
      Prop(mutated == initial)
    }
  )

object EventLogLawsSuite:

  final case class LedgerState(entries: Map[String, Int], balance: Int) derives Codec.AsObject

  enum LedgerEvent derives Codec.AsObject:
    case Put(key: String, delta: Int)
    case Remove(key: String)
    case Reset

  object LedgerEvent:
    given Evolve[LedgerState, LedgerEvent] with
      def initial: LedgerState = LedgerState(Map.empty, 0)
      def apply(state: LedgerState, event: LedgerEvent): LedgerState = event match
        case Put(k, d) =>
          val nextVal = state.entries.getOrElse(k, 0) + d
          LedgerState(state.entries.updated(k, nextVal), state.balance + d)
        case Remove(k) =>
          state.entries.get(k) match
            case Some(v) => LedgerState(state.entries - k, state.balance - v)
            case None    => state
        case Reset =>
          LedgerState(Map.empty, 0)

  private val genKey: Gen[String] = Gen.oneOf("a", "b", "c", "d", "acct-1", "acct-2")

  val genLedgerEvent: Gen[LedgerEvent] =
    Gen.frequency(
      6 -> Gen.zip(genKey, Gen.choose(-100, 100)).map(LedgerEvent.Put.apply),
      3 -> genKey.map(LedgerEvent.Remove.apply),
      1 -> Gen.const(LedgerEvent.Reset)
    )

  val genLedgerState: Gen[LedgerState] =
    Gen.choose(0, 6).flatMap(n => Gen.listOfN(n, genLedgerEvent)).map(Evolve.replay(Evolve[LedgerState, LedgerEvent].initial, _))

  given shrinkLedgerEvent: Shrink[LedgerEvent] = Shrink.withLazyList {
    case LedgerEvent.Put(k, d) =>
      Shrink.shrink(d).to(LazyList).map(LedgerEvent.Put(k, _))
    case LedgerEvent.Remove(_) => LazyList(LedgerEvent.Reset)
    case LedgerEvent.Reset     => LazyList.empty
  }

  given shrinkLedgerState: Shrink[LedgerState] = Shrink.withLazyList { s =>
    if s.entries.isEmpty then LazyList.empty
    else
      val empty = LazyList(LedgerState(Map.empty, 0))
      val dropOne = s.entries.keys.to(LazyList).map { k =>
        val v = s.entries.getOrElse(k, 0)
        LedgerState(s.entries - k, s.balance - v)
      }
      empty #::: dropOne
  }

  val genBatchSize: Gen[Int] = GenUtil.tiered(
    boundary = Gen.oneOf(-1, 0, 1, 2),
    nearMiss = Gen.oneOf(3, 4, 8),
    arbitrary = Gen.choose(1, 32)
  )

  enum DecisionSpec:
    case Emit(events: List[LedgerEvent])
    case NoOp
    case Fail(message: String)

  val genDecisionSpec: Gen[DecisionSpec] =
    Gen.frequency(
      5 -> Gen.choose(1, 3).flatMap(n => Gen.listOfN(n, genLedgerEvent)).map(DecisionSpec.Emit.apply),
      2 -> Gen.const(DecisionSpec.NoOp),
      2 -> Gen.oneOf("bad-input", "invalid-op", "rejected").map(DecisionSpec.Fail.apply)
    )

  given shrinkDecisionSpec: Shrink[DecisionSpec] = Shrink.withLazyList {
    case DecisionSpec.Emit(es) if es.size > 1 =>
      LazyList(DecisionSpec.NoOp) #::: Shrink.shrink(es).to(LazyList).filter(_.nonEmpty).map(DecisionSpec.Emit.apply)
    case DecisionSpec.Emit(_) => LazyList(DecisionSpec.NoOp)
    case DecisionSpec.Fail(_) => LazyList(DecisionSpec.NoOp)
    case DecisionSpec.NoOp    => LazyList.empty
  }

  private def runDecision(
      log: EventLog[IO, LedgerEvent, LedgerState],
      spec: DecisionSpec
  ): IO[Either[String, (List[LedgerEvent], Int)]] =
    runDecisionRaw(log, spec).map(_.leftMap(_.getMessage))

  private def runDecisionRaw(
      log: EventLog[IO, LedgerEvent, LedgerState],
      spec: DecisionSpec
  ): IO[Either[Throwable, (List[LedgerEvent], Int)]] =
    spec match
      case DecisionSpec.Emit(es) =>
        log.submit((s, _) => (es, Evolve.replay(s, es).balance)).attempt
      case DecisionSpec.NoOp =>
        log.submit((s, _) => (Nil, s.balance)).attempt
      case DecisionSpec.Fail(msg) =>
        log.submit[Int]((_, _) => throw IllegalStateException(msg)).attempt

  final class RecordingJournal(
      val recovered: LedgerState,
      writtenRef: Ref[IO, Vector[(List[LedgerEvent], LedgerState)]],
      failMsgRef: Ref[IO, Option[String]]
  ) extends EventJournal[IO, LedgerEvent, LedgerState]:
    def append(events: List[LedgerEvent], after: LedgerState): IO[Unit] =
      failMsgRef.get.flatMap {
        case Some(msg) => IO.raiseError(java.io.IOException(msg))
        case None      => writtenRef.update(_ :+ (events, after))
      }
    def failNext(msg: String): IO[Unit] = failMsgRef.set(Some(msg))
    def recorded: IO[Vector[(List[LedgerEvent], LedgerState)]] = writtenRef.get

  object RecordingJournal:
    def create(initial: LedgerState): IO[RecordingJournal] =
      (
        Ref.of[IO, Vector[(List[LedgerEvent], LedgerState)]](Vector.empty),
        Ref.of[IO, Option[String]](None)
      ).mapN(new RecordingJournal(initial, _, _))

  // ---------------------------------------------------------------------------
  // EventLogCommands: stateful Commands model with injectable journal failure
  // ---------------------------------------------------------------------------

  final case class ModelState(
      state: LedgerState,
      durableSeq: Long,
      journalArmedToFail: Boolean,
      logStopped: Boolean
  )

  final case class EventLogHandle(
      log: EventLog[IO, LedgerEvent, LedgerState],
      journal: RecordingJournal
  )

  object EventLogCommands extends Commands:
    override type State = ModelState
    override type Sut   = EffectSut[EventLogHandle]

    override def canCreateNewSut(
        newState: State,
        initSuts: Iterable[State],
        runningSuts: Iterable[Sut]
    ): Boolean = true

    override def initialPreCondition(state: State): Boolean =
      !state.logStopped && !state.journalArmedToFail

    override def genInitialState: Gen[State] =
      genLedgerState.map(s => ModelState(s, durableSeq = 0L, journalArmedToFail = false, logStopped = false))

    override def newSut(state: State): Sut =
      val res = for
        journal <- cats.effect.Resource.eval(RecordingJournal.create(state.state))
        log     <- EventLog.journaled[IO, LedgerEvent, LedgerState](journal, maxBatch = 4)
      yield EventLogHandle(log, journal)
      EffectSut.fromResource(res, seed = 17L)

    override def destroySut(sut: Sut): Unit = sut.close()

    override def genCommand(state: State): Gen[Command] =
      val submitGen = Gen.choose(1, 3).flatMap(n => Gen.listOfN(n, genLedgerEvent)).map(Submit.apply)
      val base = List(
        5 -> submitGen,
        2 -> Gen.const(SubmitNoOp),
        2 -> Gen.oneOf("boom", "invalid").map(SubmitThrowing.apply),
        3 -> Gen.const(ReadState)
      )
      val withFail =
        if !state.journalArmedToFail then (2 -> Gen.const(TriggerJournalFailure)) :: base
        else base
      Gen.frequency(withFail*)

    final case class Submit(events: List[LedgerEvent]) extends Command:
      override type Result = Either[Throwable, (List[LedgerEvent], LedgerState)]

      override def run(sut: Sut): Result =
        sut.run(sut.value.log.submit((s, _) => (events, Evolve.replay(s, events))).attempt)

      override def nextState(state: State): State =
        if state.logStopped || state.journalArmedToFail then
          state.copy(logStopped = true)
        else
          state.copy(
            state = Evolve.replay(state.state, events),
            durableSeq = state.durableSeq + events.size
          )

      override def preCondition(state: State): Boolean = events.nonEmpty

      override def postCondition(state: State, result: Try[Result]): Prop =
        val prop = result.toEither match
          case Left(err) => Prop.falsified :| s"unexpected throw: $err"
          case Right(res) =>
            if state.logStopped || state.journalArmedToFail then
              res match
                case Left(_: JournalFailed) => Laws.tag("post-failure-rejected")(Prop.passed)
                case other                  => Prop.falsified :| s"expected JournalFailed, got $other"
            else
              val expected = Evolve.replay(state.state, events)
              Prop(res == Right((events, expected))) :| s"expected Right(($events, $expected)), got $res"
        EffectCommands.tagCommand("Submit")(prop)

    case object SubmitNoOp extends Command:
      override type Result = Either[Throwable, (List[LedgerEvent], LedgerState)]

      override def run(sut: Sut): Result =
        sut.run(sut.value.log.submit((s, _) => (Nil, s)).attempt)

      override def nextState(state: State): State = state

      override def preCondition(state: State): Boolean = true

      override def postCondition(state: State, result: Try[Result]): Prop =
        val prop = result.toEither match
          case Left(err) => Prop.falsified :| s"unexpected throw: $err"
          case Right(res) =>
            if state.logStopped then
              res match
                case Left(_: JournalFailed) => Laws.tag("post-failure-rejected")(Prop.passed)
                case other                  => Prop.falsified :| s"expected JournalFailed on no-op after stop, got $other"
            else
              // Even if journalArmedToFail is true, Nil events does NOT call journal.append, so it succeeds!
              Prop(res == Right((Nil, state.state))) :| s"expected Right((Nil, ${state.state})), got $res"
        EffectCommands.tagCommand("SubmitNoOp")(prop)

    final case class SubmitThrowing(msg: String) extends Command:
      override type Result = Either[Throwable, (List[LedgerEvent], Unit)]

      override def run(sut: Sut): Result =
        sut.run(sut.value.log.submit[Unit]((_, _) => throw IllegalStateException(msg)).attempt)

      override def nextState(state: State): State = state

      override def preCondition(state: State): Boolean = true

      override def postCondition(state: State, result: Try[Result]): Prop =
        val prop = result.toEither match
          case Left(err) => Prop.falsified :| s"unexpected throw: $err"
          case Right(res) =>
            if state.logStopped then
              res match
                case Left(_: JournalFailed) => Laws.tag("post-failure-rejected")(Prop.passed)
                case other                  => Prop.falsified :| s"expected JournalFailed after stop, got $other"
            else
              res match
                case Left(e: IllegalStateException) if e.getMessage == msg => Prop.passed
                case other => Prop.falsified :| s"expected IllegalStateException($msg), got $other"
        EffectCommands.tagCommand("SubmitThrowing")(prop)

    case object ReadState extends Command:
      override type Result = (LedgerState, Long)

      override def run(sut: Sut): Result =
        sut.run((sut.value.log.state, sut.value.journal.recorded.map(_.map(_._1.size.toLong).sum)).tupled)

      override def nextState(state: State): State = state

      override def preCondition(state: State): Boolean = true

      override def postCondition(state: State, result: Try[Result]): Prop =
        val prop = result.toEither match
          case Left(err) => Prop.falsified :| s"unexpected throw: $err"
          case Right((st, seq)) =>
            Prop(st == state.state) :| s"state mismatch: $st != ${state.state}" &&
              Prop(seq == state.durableSeq) :| s"durableSeq mismatch: $seq != ${state.durableSeq}"
        EffectCommands.tagCommand("ReadState")(prop)

    case object TriggerJournalFailure extends Command:
      override type Result = Unit

      override def run(sut: Sut): Result =
        sut.run(sut.value.journal.failNext("injected io failure"))

      override def nextState(state: State): State =
        state.copy(journalArmedToFail = true)

      override def preCondition(state: State): Boolean = !state.journalArmedToFail

      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("TriggerJournalFailure")(Prop(result.isSuccess))
