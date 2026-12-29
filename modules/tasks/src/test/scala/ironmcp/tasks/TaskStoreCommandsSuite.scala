package ironmcp
package tasks

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.laws.{Coverage, EffectCommands, EffectSut, LawSuite, Laws}
import ironmcp.protocol.*
import ironmcp.tasks.TaskModels.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.commands.Commands

import scala.concurrent.duration.*
import scala.util.Try

/** Shared JVM + Scala Native stateful `EffectCommands` + `TestRuntime` model-based verification for `TaskStore.inMemory`. */
class TaskStoreCommandsSuite extends LawSuite:

  import TaskStoreCommandsSuite.*

  checkLaws(
    EffectCommands.laws(
      name = "TaskStoreCommands(inMemory)",
      cmds = InMemoryTaskStoreCommands,
      coverage = List(
        Coverage.hit("Create"),
        Coverage.hit("Get"),
        Coverage.hit("SetStatusMessage"),
        Coverage.hit("RequireInput"),
        Coverage.hit("Update"),
        Coverage.hit("RecordCheckpoint"),
        Coverage.hit("ReadCheckpoint"),
        Coverage.hit("SetRetention"),
        Coverage.hit("Complete"),
        Coverage.hit("Fail"),
        Coverage.hit("Cancel"),
        Coverage.hit("AdvanceTime"),
        Coverage.hit("Unfinished"),
        Coverage.hit("cancel-hook-fired"),
        Coverage.hit("expired-hidden"),
        Coverage.hit("owner-denied")
      ),
      scale = 0.6
    )
  )

  assertLawRejects(
    "negative control: broken store firing cancelHook twice violates cancel-hook-at-most-once postcondition",
    {
      val brokenCommands = new BaseTaskStoreCommands[EffectSut[TrackedStore]](supportsRestart = false):
        override def newSut(state: State): EffectSut[TrackedStore] =
          EffectSut.fromIO(
            for
              real   <- TaskStore.inMemory[IO](defaultPollIntervalMs = DefaultPollMs, defaultTtlMs = DefaultTtlMs)
              counts <- Ref.of[IO, Map[String, Int]](Map.empty)
              broken = new TaskStore[IO]:
                export real.{
                  attach,
                  awaitInput,
                  checkpoint,
                  complete,
                  create,
                  fail,
                  get,
                  recordCheckpoint,
                  requireInput,
                  setRetention,
                  setStatusMessage,
                  unfinished,
                  update
                }
                override def subscribeTransitions = real.subscribeTransitions
                override def unattachedUnfinished = real.unattachedUnfinished
                // Bug: increments cancel count a second time on cancel even when already terminal
                def cancel(taskId: String, owner: Option[String]): IO[Option[CancelTaskResult]] =
                  real.cancel(taskId, owner) <* counts.update(m => m.updated(taskId, m.getOrElse(taskId, 0) + 1))
            yield TrackedStore(broken, counts),
            seed = 77L
          )
        override def destroySut(sut: EffectSut[TrackedStore]): Unit = sut.close()
        override def storeOf(sut: EffectSut[TrackedStore]): TaskStore[IO] = sut.value.store
        override def cancelCountsOf(sut: EffectSut[TrackedStore]): Ref[IO, Map[String, Int]] = sut.value.cancelCounts
        override def runIO[A](sut: EffectSut[TrackedStore], io: IO[A]): A = sut.run(io)
        override def advanceTime(sut: EffectSut[TrackedStore], dtMs: Long): Unit = sut.advance(dtMs.millis)

      brokenCommands.property(threadCount = 1)
    },
    minTests = 30
  )

object TaskStoreCommandsSuite:

  val DefaultPollMs: Long = 100L
  val DefaultTtlMs: Long  = 500L

  final case class TrackedStore(
      store: TaskStore[IO],
      cancelCounts: Ref[IO, Map[String, Int]]
  )

  /** Pure reference model mirroring `TaskStore` + `TaskState` + virtual clock + live `cancelHook` attachment. */
  final case class ModelState(
      taskState: TaskState,
      nowMs: Long,
      attachedIds: Set[String],
      expectedCancels: Map[String, Int],
      nextSeq: Int
  ):
    def visibleActive(id: String, caller: Option[String]): Option[TaskRecord] =
      taskState.tasks.get(id).filter(t => t.visibleTo(caller) && !t.expired(nowMs))

  val sampleResumableCall: CallToolParams = CallToolParams(
    name = "resumable_step",
    arguments = Some(JsonObject("k" -> "v".asJson)),
    _meta = RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities(extensions = Some(Map(CapabilityName -> JsonObject.empty)))
    )
  )

  /** Reusable `Commands` core shared between `TaskStore.inMemory` (JVM+Native) and `FileTaskJournal` (JVM). */
  abstract class BaseTaskStoreCommands[S](supportsRestart: Boolean) extends Commands:
    override type State = ModelState
    override type Sut   = S

    def storeOf(sut: Sut): TaskStore[IO]
    def cancelCountsOf(sut: Sut): Ref[IO, Map[String, Int]]
    def runIO[A](sut: Sut, io: IO[A]): A
    def advanceTime(sut: Sut, dtMs: Long): Unit

    override def canCreateNewSut(
        newState: State,
        initSuts: Iterable[State],
        runningSuts: Iterable[Sut]
    ): Boolean = true

    override def initialPreCondition(state: State): Boolean =
      state.taskState == TaskState.empty && state.nowMs == 0L

    override def genInitialState: Gen[State] =
      Gen.const(ModelState(TaskState.empty, nowMs = 0L, attachedIds = Set.empty, expectedCancels = Map.empty, nextSeq = 1))

    protected val genOwner: Gen[Option[String]] =
      Gen.frequency(2 -> Gen.const(None), 3 -> Gen.oneOf("alice", "bob").map(Some(_)))

    protected def genExistingOrMissingId(state: State): Gen[String] =
      val ids = state.taskState.tasks.keys.toList
      if ids.isEmpty then Gen.const("missing-task")
      else Gen.frequency(5 -> Gen.oneOf(ids), 1 -> Gen.const("missing-task"))

    protected def genCallerFor(state: State, id: String): Gen[Option[String]] =
      state.taskState.tasks.get(id).flatMap(_.owner) match
        case Some(owner) =>
          val other = if owner == "alice" then "bob" else "alice"
          Gen.frequency(4 -> Gen.const(Some(owner)), 2 -> Gen.const(Some(other)), 2 -> Gen.const(None))
        case None => genOwner

    protected def genBaseCommand(state: State): Gen[Command] =
      val createGen: Gen[Command] =
        for
          owner     <- genOwner
          pollMs    <- Gen.oneOf(0L, 50L, 200L)
          ttlMs     <- Gen.oneOf(0L, 100L, 300L, 1000L)
          resumable <- Gen.oneOf(false, true)
        yield Create(s"t-${state.nextSeq}", owner, pollMs, ttlMs, resumable)

      val getGen: Gen[Command] =
        for
          id     <- genExistingOrMissingId(state)
          caller <- genCallerFor(state, id)
        yield Get(id, caller)

      val statusMsgGen: Gen[Command] =
        for
          id  <- genExistingOrMissingId(state)
          msg <- Gen.oneOf("", "working", "step-2")
        yield SetStatusMessage(id, msg)

      val reqInputGen: Gen[Command] =
        for
          id <- genExistingOrMissingId(state)
          k  <- Gen.oneOf("confirm", "choice")
        yield RequireInput(id, Map(k -> Json.obj("ask" -> Json.True)))

      val updateGen: Gen[Command] =
        for
          id     <- genExistingOrMissingId(state)
          caller <- genCallerFor(state, id)
          k      <- Gen.oneOf("confirm", "choice")
        yield Update(id, Map(k -> Json.fromString("yes")), caller)

      val recordCpGen: Gen[Command] =
        for
          id <- genExistingOrMissingId(state)
          k  <- Gen.oneOf("s1", "s2")
          v  <- Gen.oneOf(Json.Null, Json.fromInt(42), Json.fromString("ok"))
        yield RecordCheckpoint(id, k, v)

      val readCpGen: Gen[Command] =
        for
          id <- genExistingOrMissingId(state)
          k  <- Gen.oneOf("s1", "s2")
        yield ReadCheckpoint(id, k)

      val setRetGen: Gen[Command] =
        for
          id  <- genExistingOrMissingId(state)
          ttl <- Gen.oneOf(-10L, 0L, 200L, 2000L)
        yield SetRetention(id, ttl)

      val completeGen: Gen[Command] =
        genExistingOrMissingId(state).map(Complete(_, CallToolResult.text("done")))

      val failGen: Gen[Command] =
        genExistingOrMissingId(state).map(Fail(_, JsonRpcError(ErrorCode.InternalError, "boom")))

      val cancelGen: Gen[Command] =
        for
          id     <- genExistingOrMissingId(state)
          caller <- genCallerFor(state, id)
        yield Cancel(id, caller)

      val advanceGen: Gen[Command] =
        Gen.oneOf(50L, 150L, 400L, 700L).map(AdvanceTime.apply)

      val unfinishedGen: Gen[Command] = Gen.const(Unfinished)

      if state.taskState.tasks.isEmpty then
        Gen.frequency(6 -> createGen, 1 -> getGen, 1 -> advanceGen, 1 -> unfinishedGen)
      else
        Gen.frequency(
          4 -> createGen,
          4 -> getGen,
          2 -> statusMsgGen,
          3 -> reqInputGen,
          3 -> updateGen,
          2 -> recordCpGen,
          2 -> readCpGen,
          2 -> setRetGen,
          2 -> completeGen,
          2 -> failGen,
          4 -> cancelGen,
          3 -> advanceGen,
          2 -> unfinishedGen
        )

    override def genCommand(state: State): Gen[Command] = genBaseCommand(state)

    protected def cancelCountsCheck(sut: Sut, expected: Map[String, Int]): Prop =
      val actual = runIO(sut, cancelCountsOf(sut).get)
      val atMostOnce = actual.values.forall(_ <= 1)
      Prop(atMostOnce) :| s"cancelHook fired >1 time: $actual" &&
        Prop(actual == expected) :| s"cancelHook counts mismatch: actual=$actual expected=$expected"

    final case class Create(
        id: String,
        owner: Option[String],
        pollMs: Long,
        ttlMs: Long,
        resumable: Boolean
    ) extends Command:
      override type Result = (CreateTaskResult, Map[String, Int])

      override def run(sut: Sut): Result =
        val call = Option.when(resumable)(sampleResumableCall)
        val hook = cancelCountsOf(sut).update(m => m.updated(id, m.getOrElse(id, 0) + 1))
        val res  = runIO(sut, storeOf(sut).create(id, pollMs, ttlMs, hook, owner, call))
        val cnts = runIO(sut, cancelCountsOf(sut).get)
        (res, cnts)

      override def nextState(state: State): State =
        val effPoll = if pollMs > 0 then pollMs else DefaultPollMs
        val effTtl  = if ttlMs > 0 then ttlMs else DefaultTtlMs
        val call    = Option.when(resumable)(sampleResumableCall)
        val expired = state.taskState.expired(state.nowMs)
        val afterPurge =
          if expired.isEmpty then state.taskState
          else state.taskState(TaskEvent.Purged(expired))
        val afterCreate = afterPurge(TaskEvent.Created(id, call, owner, effPoll, effTtl, state.nowMs))
        state.copy(
          taskState = afterCreate,
          attachedIds = (state.attachedIds -- expired) + id,
          nextSeq = state.nextSeq + 1
        )

      override def preCondition(state: State): Boolean = !state.taskState.tasks.contains(id)

      override def postCondition(state: State, result: Try[Result]): Prop =
        val effPoll = if pollMs > 0 then pollMs else DefaultPollMs
        val effTtl  = if ttlMs > 0 then ttlMs else DefaultTtlMs
        val prop = result.toEither match
          case Left(e) => Prop.falsified :| s"Create failed: $e"
          case Right((res, cnts)) =>
            Prop((res.taskId: String) == id) :| s"taskId mismatch" &&
              Prop(res.status == TaskStatus.Working) :| s"status mismatch" &&
              Prop((res.pollIntervalMs: Option[Long]) == Some(effPoll)) :| s"poll mismatch: ${res.pollIntervalMs} != $effPoll" &&
              Prop((res.ttlMs: Option[Long]) == Some(effTtl)) :| s"ttl mismatch: ${res.ttlMs} != $effTtl" &&
              Prop(cnts == state.expectedCancels) :| s"unexpected cancel hook on create: $cnts"
        EffectCommands.tagCommand("Create")(prop)

    final case class Get(id: String, caller: Option[String]) extends Command:
      override type Result = Option[GetTaskResult]

      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).get(id, caller))
      override def nextState(state: State): State = state
      override def preCondition(state: State): Boolean = true

      override def postCondition(state: State, result: Try[Result]): Prop =
        val rawRec        = state.taskState.tasks.get(id)
        val expected      = state.visibleActive(id, caller).map(_.toGetResult)
        val expiredHidden = rawRec.exists(r => r.visibleTo(caller) && r.expired(state.nowMs))
        val ownerDenied   = rawRec.exists(r => !r.visibleTo(caller))
        val base = Prop(result.toOption.contains(expected)) :| s"Get($id, $caller) mismatch: got $result expected $expected"
        val tagged =
          Prop.classify(expiredHidden, "expired-hidden")(
            Prop.classify(ownerDenied, "owner-denied")(base)
          )
        EffectCommands.tagCommand("Get")(tagged)

    final case class SetStatusMessage(id: String, msg: String) extends Command:
      override type Result = Unit
      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).setStatusMessage(id, msg))
      override def nextState(state: State): State =
        state.taskState.runningTask(id).fold(state)(_ =>
          state.copy(taskState = state.taskState(TaskEvent.StatusMessageSet(id, msg, state.nowMs)))
        )
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("SetStatusMessage")(Prop(result.isSuccess))

    final case class RequireInput(id: String, reqs: Map[String, Json]) extends Command:
      override type Result = Unit
      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).requireInput(id, reqs))
      override def nextState(state: State): State =
        state.taskState.runningTask(id).fold(state)(_ =>
          state.copy(taskState = state.taskState(TaskEvent.InputRequested(id, reqs, state.nowMs)))
        )
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("RequireInput")(Prop(result.isSuccess))

    final case class Update(id: String, responses: Map[String, Json], caller: Option[String]) extends Command:
      override type Result = Option[UpdateTaskResult]
      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).update(id, responses, caller))
      override def nextState(state: State): State =
        state.visibleActive(id, caller) match
          case Some(t) if t.status == TaskStatus.InputRequired =>
            state.copy(taskState = state.taskState(TaskEvent.Answered(id, responses, state.nowMs)))
          case _ => state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        val expected = state.visibleActive(id, caller).map(_ => UpdateTaskResult())
        val rawRec   = state.taskState.tasks.get(id)
        val expiredHidden = rawRec.exists(r => r.visibleTo(caller) && r.expired(state.nowMs))
        val ownerDenied   = rawRec.exists(r => !r.visibleTo(caller))
        val base = Prop(result.toOption.contains(expected)) :| s"Update($id, $caller) mismatch: got $result expected $expected"
        EffectCommands.tagCommand("Update")(
          Prop.classify(expiredHidden, "expired-hidden")(
            Prop.classify(ownerDenied, "owner-denied")(base)
          )
        )

    final case class RecordCheckpoint(id: String, key: String, value: Json) extends Command:
      override type Result = Unit
      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).recordCheckpoint(id, key, value))
      override def nextState(state: State): State =
        state.taskState.runningTask(id).fold(state)(_ =>
          state.copy(taskState = state.taskState(TaskEvent.Checkpointed(id, key, value, state.nowMs)))
        )
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("RecordCheckpoint")(Prop(result.isSuccess))

    final case class ReadCheckpoint(id: String, key: String) extends Command:
      override type Result = Option[Json]
      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).checkpoint(id, key))
      override def nextState(state: State): State = state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        val expected = state.taskState.runningTask(id).flatMap(_.checkpoints.get(key))
        EffectCommands.tagCommand("ReadCheckpoint")(
          Prop(result.toOption.contains(expected)) :| s"ReadCheckpoint($id, $key) mismatch: got $result expected $expected"
        )

    final case class SetRetention(id: String, ttlMs: Long) extends Command:
      override type Result = Either[Throwable, Unit]
      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).setRetention(id, ttlMs).attempt)
      override def nextState(state: State): State =
        if ttlMs <= 0 then state
        else if state.taskState.tasks.contains(id) then
          state.copy(taskState = state.taskState(TaskEvent.RetentionSet(id, ttlMs, state.nowMs)))
        else state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        val ok = result.toOption.exists { res =>
          if ttlMs <= 0 then res.left.exists(_.isInstanceOf[IllegalArgumentException])
          else res.isRight
        }
        EffectCommands.tagCommand("SetRetention")(Prop(ok) :| s"SetRetention($id, $ttlMs) got $result")

    final case class Complete(id: String, callRes: CallToolResult) extends Command:
      override type Result = Unit
      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).complete(id, callRes))
      override def nextState(state: State): State =
        state.taskState.runningTask(id).fold(state)(_ =>
          state.copy(
            taskState = state.taskState(TaskEvent.Completed(id, callRes, state.nowMs)),
            attachedIds = state.attachedIds - id
          )
        )
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("Complete")(Prop(result.isSuccess))

    final case class Fail(id: String, err: JsonRpcError) extends Command:
      override type Result = Unit
      override def run(sut: Sut): Result = runIO(sut, storeOf(sut).fail(id, err))
      override def nextState(state: State): State =
        state.taskState.runningTask(id).fold(state)(_ =>
          state.copy(
            taskState = state.taskState(TaskEvent.Failed(id, err, state.nowMs)),
            attachedIds = state.attachedIds - id
          )
        )
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("Fail")(Prop(result.isSuccess))

    final case class Cancel(id: String, caller: Option[String]) extends Command:
      override type Result = (Option[CancelTaskResult], Map[String, Int])

      override def run(sut: Sut): Result =
        val res  = runIO(sut, storeOf(sut).cancel(id, caller))
        val cnts = runIO(sut, cancelCountsOf(sut).get)
        (res, cnts)

      override def nextState(state: State): State =
        state.visibleActive(id, caller) match
          case Some(t) if t.running =>
            val nextCancels =
              if state.attachedIds.contains(id) then
                state.expectedCancels.updated(id, state.expectedCancels.getOrElse(id, 0) + 1)
              else state.expectedCancels
            state.copy(
              taskState = state.taskState(TaskEvent.Cancelled(id, state.nowMs)),
              attachedIds = state.attachedIds - id,
              expectedCancels = nextCancels
            )
          case _ => state

      override def preCondition(state: State): Boolean = true

      override def postCondition(state: State, result: Try[Result]): Prop =
        val next          = nextState(state)
        val expected      = state.visibleActive(id, caller).map(_ => CancelTaskResult())
        val firedHook     = next.expectedCancels != state.expectedCancels
        val rawRec        = state.taskState.tasks.get(id)
        val expiredHidden = rawRec.exists(r => r.visibleTo(caller) && r.expired(state.nowMs))
        val ownerDenied   = rawRec.exists(r => !r.visibleTo(caller))

        val base = result.toEither match
          case Left(e) => Prop.falsified :| s"Cancel threw: $e"
          case Right((res, cnts)) =>
            val atMostOnce = cnts.values.forall(_ <= 1)
            Prop(res == expected) :| s"Cancel($id, $caller) result $res != $expected" &&
              Prop(atMostOnce) :| s"cancelHook fired more than once: $cnts" &&
              Prop(cnts == next.expectedCancels) :| s"cancelHook counts $cnts != expected ${next.expectedCancels}"

        EffectCommands.tagCommand("Cancel")(
          Prop.classify(firedHook, "cancel-hook-fired")(
            Prop.classify(expiredHidden, "expired-hidden")(
              Prop.classify(ownerDenied, "owner-denied")(base)
            )
          )
        )

    final case class AdvanceTime(dtMs: Long) extends Command:
      override type Result = Unit
      override def run(sut: Sut): Result = advanceTime(sut, dtMs)
      override def nextState(state: State): State = state.copy(nowMs = state.nowMs + dtMs)
      override def preCondition(state: State): Boolean = dtMs > 0
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("AdvanceTime")(Prop(result.isSuccess))

    case object Unfinished extends Command:
      override type Result = (Set[UnfinishedTask], Set[UnfinishedTask])
      override def run(sut: Sut): Result =
        runIO(sut, (storeOf(sut).unfinished.map(_.toSet), storeOf(sut).unattachedUnfinished.map(_.toSet)).tupled)
      override def nextState(state: State): State = state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        val expectedAll = state.taskState.tasks.valuesIterator
          .filter(_.running)
          .map(t => UnfinishedTask(t.taskId, t.call, t.owner))
          .toSet
        val expectedUnattached = expectedAll.filterNot(u => state.attachedIds.contains(u.taskId))
        val prop = result.toEither match
          case Left(e) => Prop.falsified :| s"Unfinished threw: $e"
          case Right((all, unattached)) =>
            Prop(all == expectedAll) :| s"unfinished mismatch: $all != $expectedAll" &&
              Prop(unattached == expectedUnattached) :| s"unattachedUnfinished mismatch: $unattached != $expectedUnattached"
        EffectCommands.tagCommand("Unfinished")(
          if supportsRestart && expectedUnattached.nonEmpty then Laws.tag("unattached-observed")(prop) else prop
        )

  object InMemoryTaskStoreCommands extends BaseTaskStoreCommands[EffectSut[TrackedStore]](supportsRestart = false):
    override def newSut(state: State): EffectSut[TrackedStore] =
      EffectSut.fromIO(
        for
          store  <- TaskStore.inMemory[IO](defaultPollIntervalMs = DefaultPollMs, defaultTtlMs = DefaultTtlMs)
          counts <- Ref.of[IO, Map[String, Int]](Map.empty)
        yield TrackedStore(store, counts),
        seed = 55L
      )
    override def destroySut(sut: EffectSut[TrackedStore]): Unit = sut.close()
    override def storeOf(sut: EffectSut[TrackedStore]): TaskStore[IO] = sut.value.store
    override def cancelCountsOf(sut: EffectSut[TrackedStore]): Ref[IO, Map[String, Int]] = sut.value.cancelCounts
    override def runIO[A](sut: EffectSut[TrackedStore], io: IO[A]): A = sut.run(io)
    override def advanceTime(sut: EffectSut[TrackedStore], dtMs: Long): Unit = sut.advance(dtMs.millis)
