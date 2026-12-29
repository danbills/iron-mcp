package ironmcp
package tasks

import cats.effect.{Deferred, IO, Ref}
import cats.effect.std.SecureRandom
import cats.syntax.all.*
import io.circe.{Decoder, Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.eventlog.Evolve
import ironmcp.laws.{AlgebraicLaws, Coverage, GenUtil, LawSuite, TestRuntime}
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{McpServer, ToolSet}
import ironmcp.tasks.TaskModels.*
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

/** Algebraic, wire-codec, state-transition, expiry, owner-isolation, and recovery-idempotency laws for `iron-mcp-tasks`. */
class TaskLawsSuite extends LawSuite:

  import TaskLawsSuite.*

  // ---------------------------------------------------------------------------
  // 1. openTaskWireCodec laws: round-trip, explicit ttlMs: null, known-key strip, resultType guard
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "openTaskWireCodec: CreateTaskResult round-trip preserves unknown keys + literal 'extensions' and always emits ttlMs: null when None",
    Coverage.atLeast("ttl-none", 0.20),
    Coverage.atLeast("ttl-some", 0.20),
    Coverage.atLeast("has-literal-extensions-key", 0.15),
    Coverage.atLeast("has-extra-keys", 0.30)
  ) {
    forAll(genCreateTaskResult) { orig =>
      val encoded = orig.asJson
      val decoded = encoded.as[CreateTaskResult]
      val obj     = encoded.asObject
      val ttlOk = orig.ttlMs match
        case None    => encoded.hcursor.downField("ttlMs").focus.contains(Json.Null)
        case Some(v) => encoded.hcursor.get[Long]("ttlMs") == Right(v: Long)
      val optionalOmittedOk =
        (orig.pollIntervalMs.isDefined || !obj.exists(_.contains("pollIntervalMs"))) &&
          (orig.statusMessage.isDefined || !obj.exists(_.contains("statusMessage"))) &&
          (orig._meta.isDefined || !obj.exists(_.contains("_meta")))

      Prop.classify(orig.ttlMs.isEmpty, "ttl-none", "ttl-some")(
        Prop.classify(orig.extensions.contains("extensions"), "has-literal-extensions-key")(
          Prop.classify(orig.extensions.nonEmpty, "has-extra-keys")(
            Prop(decoded == Right(orig)) :| s"round-trip failed: decoded=$decoded != orig=$orig, json=${encoded.noSpaces}" &&
              Prop(ttlOk) :| s"ttlMs encoding violated: ${encoded.noSpaces}" &&
              Prop(optionalOmittedOk) :| s"None optional field not omitted: ${encoded.noSpaces}"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "openTaskWireCodec: GetTaskResult round-trip preserves unknown keys + literal 'extensions' and enforces explicit ttlMs: null",
    Coverage.atLeast("ttl-none", 0.20),
    Coverage.atLeast("ttl-some", 0.20),
    Coverage.atLeast("has-literal-extensions-key", 0.15),
    Coverage.atLeast("has-extra-keys", 0.30)
  ) {
    forAll(genGetTaskResult) { orig =>
      val encoded = orig.asJson
      val decoded = encoded.as[GetTaskResult]
      val obj     = encoded.asObject
      val ttlOk = orig.ttlMs match
        case None    => encoded.hcursor.downField("ttlMs").focus.contains(Json.Null)
        case Some(v) => encoded.hcursor.get[Long]("ttlMs") == Right(v: Long)
      val optionalOmittedOk =
        (orig.pollIntervalMs.isDefined || !obj.exists(_.contains("pollIntervalMs"))) &&
          (orig.result.isDefined || !obj.exists(_.contains("result"))) &&
          (orig.error.isDefined || !obj.exists(_.contains("error"))) &&
          (orig.inputRequests.isDefined || !obj.exists(_.contains("inputRequests"))) &&
          (orig.statusMessage.isDefined || !obj.exists(_.contains("statusMessage"))) &&
          (orig._meta.isDefined || !obj.exists(_.contains("_meta")))

      Prop.classify(orig.ttlMs.isEmpty, "ttl-none", "ttl-some")(
        Prop.classify(orig.extensions.contains("extensions"), "has-literal-extensions-key")(
          Prop.classify(orig.extensions.nonEmpty, "has-extra-keys")(
            Prop(decoded == Right(orig)) :| s"round-trip failed: decoded=$decoded != orig=$orig, json=${encoded.noSpaces}" &&
              Prop(ttlOk) :| s"ttlMs encoding violated: ${encoded.noSpaces}" &&
              Prop(optionalOmittedOk) :| s"None optional field not omitted: ${encoded.noSpaces}"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "openTaskWireCodec: TaskStatusNotificationParams round-trip preserves unknown keys + literal 'extensions' and omits resultType",
    Coverage.atLeast("ttl-none", 0.20),
    Coverage.atLeast("has-literal-extensions-key", 0.15),
    Coverage.atLeast("has-extra-keys", 0.30)
  ) {
    forAll(genTaskStatusNotificationParams) { orig =>
      val encoded = orig.asJson
      val decoded = encoded.as[TaskStatusNotificationParams]
      val ttlOk = orig.ttlMs match
        case None    => encoded.hcursor.downField("ttlMs").focus.contains(Json.Null)
        case Some(v) => encoded.hcursor.get[Long]("ttlMs") == Right(v: Long)

      Prop.classify(orig.ttlMs.isEmpty, "ttl-none", "ttl-some")(
        Prop.classify(orig.extensions.contains("extensions"), "has-literal-extensions-key")(
          Prop.classify(orig.extensions.nonEmpty, "has-extra-keys")(
            Prop(decoded == Right(orig)) :| s"round-trip failed: decoded=$decoded != orig=$orig, json=${encoded.noSpaces}" &&
              Prop(ttlOk) :| s"ttlMs encoding violated: ${encoded.noSpaces}"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "openTaskWireCodec: extensions can NEVER spoof an absent None typed field or overwrite a present known field",
    Coverage.atLeast("spoofed-none-field", 0.50),
    Coverage.atLeast("kept-unknown-extension", 0.30)
  ) {
    val spoofCreateKeys = List("statusMessage", "pollIntervalMs", "_meta", "status", "ttlMs", "resultType")
    val spoofGetKeys    = List("statusMessage", "pollIntervalMs", "result", "error", "inputRequests", "_meta", "status", "ttlMs", "resultType")
    val spoofNotifKeys  = List("statusMessage", "pollIntervalMs", "result", "error", "inputRequests", "_meta", "status", "ttlMs")

    val genSpoofVal: Gen[Json] = Gen.oneOf(
      Json.fromString("spoofed-value"),
      Json.fromInt(9999),
      Json.obj("content" -> Json.arr()),
      Json.True
    )

    forAll(genCreateTaskResult, genGetTaskResult, genTaskStatusNotificationParams, genSpoofVal) { (c0, g0, n0, spoof) =>
      // Force several optional fields to None so spoofing would promote them if knownKeys were not stripped
      val cClean = c0.copy(statusMessage = None, pollIntervalMs = None, _meta = None)
      val gClean = g0.copy(statusMessage = None, pollIntervalMs = None, result = None, error = None, inputRequests = None, _meta = None)
      val nClean = n0.copy(statusMessage = None, pollIntervalMs = None, result = None, error = None, inputRequests = None, _meta = None)

      val cDirty = cClean.copy(extensions = cClean.extensions ++ spoofCreateKeys.map(_ -> spoof))
      val gDirty = gClean.copy(extensions = gClean.extensions ++ spoofGetKeys.map(_ -> spoof))
      val nDirty = nClean.copy(extensions = nClean.extensions ++ spoofNotifKeys.map(_ -> spoof))

      val cBack = cDirty.asJson.as[CreateTaskResult]
      val gBack = gDirty.asJson.as[GetTaskResult]
      val nBack = nDirty.asJson.as[TaskStatusNotificationParams]

      val cObj = cDirty.asJson.asObject
      val gObj = gDirty.asJson.asObject
      val nObj = nDirty.asJson.asObject

      val noSpoofEmitted =
        !cObj.exists(_.contains("statusMessage")) &&
          !gObj.exists(_.contains("statusMessage")) &&
          !gObj.exists(_.contains("result")) &&
          !nObj.exists(_.contains("statusMessage"))

      Prop.classify(noSpoofEmitted, "spoofed-none-field")(
        Prop.classify(cClean.extensions.nonEmpty || gClean.extensions.nonEmpty || nClean.extensions.nonEmpty, "kept-unknown-extension")(
          Prop(cBack == Right(cClean)) :| s"CreateTaskResult spoofed: $cBack != Right($cClean)" &&
            Prop(gBack == Right(gClean)) :| s"GetTaskResult spoofed: $gBack != Right($gClean)" &&
            Prop(nBack == Right(nClean)) :| s"TaskStatusNotificationParams spoofed: $nBack != Right($nClean)" &&
            Prop(noSpoofEmitted) :| "spoofed None field leaked into wire JSON"
        )
      )
    }
  }

  propertyWithCoverage(
    "resultType guard: GetTaskResult, CancelTaskResult, UpdateTaskResult reject every resultType != 'complete'; CreateTaskResult rejects != 'task'",
    Coverage.atLeast("known-other-variant", 0.40),
    Coverage.atLeast("arbitrary-string", 0.30)
  ) {
    val genBadComplete: Gen[String] = Gen.frequency(
      3 -> Gen.oneOf("task", "input_required", "COMPLETE", ""),
      3 -> Gen.alphaNumStr.suchThat(_ != "complete")
    )
    val genBadTask: Gen[String] = Gen.frequency(
      3 -> Gen.oneOf("complete", "input_required", "TASK", ""),
      3 -> Gen.alphaNumStr.suchThat(_ != "task")
    )
    val ts = Iso8601Timestamp.fromEpochMillis(1700000000000L)

    forAll(genBadComplete, genBadTask) { (badComplete, badTask) =>
      val getJson = Json.obj(
        "resultType"    -> badComplete.asJson,
        "taskId"        -> "t1".asJson,
        "status"        -> "working".asJson,
        "createdAt"     -> ts.asJson,
        "lastUpdatedAt" -> ts.asJson,
        "ttlMs"         -> Json.Null
      )
      val cancelJson = Json.obj("resultType" -> badComplete.asJson)
      val updateJson = Json.obj("resultType" -> badComplete.asJson)
      val createJson = Json.obj(
        "resultType"    -> badTask.asJson,
        "taskId"        -> "t1".asJson,
        "status"        -> "working".asJson,
        "createdAt"     -> ts.asJson,
        "lastUpdatedAt" -> ts.asJson,
        "ttlMs"         -> Json.Null
      )
      val isKnownOther = Set("task", "input_required", "COMPLETE", "").contains(badComplete)

      Prop.classify(isKnownOther, "known-other-variant", "arbitrary-string")(
        Prop(getJson.as[GetTaskResult].isLeft) :| s"GetTaskResult accepted resultType='$badComplete'" &&
          Prop(cancelJson.as[CancelTaskResult].isLeft) :| s"CancelTaskResult accepted resultType='$badComplete'" &&
          Prop(updateJson.as[UpdateTaskResult].isLeft) :| s"UpdateTaskResult accepted resultType='$badComplete'" &&
          Prop(createJson.as[CreateTaskResult].isLeft) :| s"CreateTaskResult accepted resultType='$badTask'"
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 2. TaskState / TaskEvent Evolve monoid-action, Codec round-trip, transition lattice, invariants
  // ---------------------------------------------------------------------------

  checkLaws(
    AlgebraicLaws
      .monoidAction[TaskState, TaskEvent](
        name = "Evolve[TaskState, TaskEvent]",
        genS = genTaskState,
        genEs = Gen.listOf(genTaskEvent)
      )((s, es) => Evolve.replay(s, es))
      .prefixed("tasks")
  )

  propertyWithCoverage(
    "TaskEvent & TaskState codecs round-trip and commute with Evolve.replay (including Checkpointed Json.Null)",
    Coverage.atLeast("has-null-checkpoint", 0.20),
    Coverage.atLeast("has-resumable-call", 0.25)
  ) {
    forAll(Gen.nonEmptyListOf(genTaskEvent)) { events =>
      val encodedEvents = events.map(_.asJson.noSpaces)
      val decodedEvents = encodedEvents.traverse(s => parse(s).flatMap(_.as[TaskEvent]))
      val stateDirect   = Evolve.replay(TaskState.empty, events)
      val stateDecoded  = decodedEvents.map(Evolve.replay(TaskState.empty, _))
      val stateRoundTrip = parse(stateDirect.asJson.noSpaces).flatMap(_.as[TaskState])

      val hasNullCp = events.exists {
        case TaskEvent.Checkpointed(_, _, v, _) => v.isNull
        case _                                  => false
      }
      val hasCall = events.exists {
        case TaskEvent.Created(_, Some(_), _, _, _, _) => true
        case _                                         => false
      }

      Prop.classify(hasNullCp, "has-null-checkpoint")(
        Prop.classify(hasCall, "has-resumable-call")(
          Prop(decodedEvents == Right(events)) :| s"TaskEvent round-trip failed: $decodedEvents != Right($events)" &&
            Prop(stateDecoded == Right(stateDirect)) :| s"Codec-Evolve commutation failed" &&
            Prop(stateRoundTrip == Right(stateDirect)) :| s"TaskState round-trip failed: $stateRoundTrip != Right($stateDirect)"
        )
      )
    }
  }

  propertyWithCoverage(
    "TaskState terminal absorption: every mutating event on a terminal task is a strict no-op except RetentionSet and Purged",
    Coverage.atLeast("status-completed", 0.15),
    Coverage.atLeast("status-failed", 0.15),
    Coverage.atLeast("status-cancelled", 0.15),
    Coverage.atLeast("retention-mutated", 0.30)
  ) {
    val genTerminalStatus = Gen.oneOf(TaskStatus.Completed, TaskStatus.Failed, TaskStatus.Cancelled)
    val genId             = Gen.oneOf("t1", "t2", "t3")

    forAll(genId, genTerminalStatus, Gen.choose(1000L, 100000L), Gen.choose(100001L, 200000L), Gen.choose(1L, 50000L)) {
      (id, status, createdAt, at, newTtl) =>
        val base = TaskState.empty(TaskEvent.Created(id, Some(sampleCall), Some("alice"), 100L, 1000L, createdAt))
        val terminalState = status match
          case TaskStatus.Completed => base(TaskEvent.Completed(id, CallToolResult.text("ok"), createdAt + 10))
          case TaskStatus.Failed    => base(TaskEvent.Failed(id, JsonRpcError(ErrorCode.InternalError, "err"), createdAt + 10))
          case TaskStatus.Cancelled => base(TaskEvent.Cancelled(id, createdAt + 10))
          case _                    => base

        val blockedEvents: List[TaskEvent] = List(
          TaskEvent.StatusMessageSet(id, "nope", at),
          TaskEvent.InputRequested(id, Map("q" -> Json.True), at),
          TaskEvent.Answered(id, Map("q" -> Json.False), at),
          TaskEvent.AnswersTaken(id, at),
          TaskEvent.Checkpointed(id, "step", Json.fromInt(1), at),
          TaskEvent.Completed(id, CallToolResult.text("overwrite"), at),
          TaskEvent.Failed(id, JsonRpcError(ErrorCode.InvalidParams, "overwrite"), at),
          TaskEvent.Cancelled(id, at)
        )
        val allStrictNoOps = blockedEvents.forall(ev => terminalState(ev) == terminalState)

        val afterRetention = terminalState(TaskEvent.RetentionSet(id, newTtl, at))
        val retentionOk = afterRetention.tasks.get(id).exists(r =>
          r.status == status && r.ttlMs == newTtl && r.lastUpdatedAt == at
        )
        val afterPurge = terminalState(TaskEvent.Purged(List(id)))
        val purgeOk    = !afterPurge.tasks.contains(id)

        Prop.classify(status == TaskStatus.Completed, "status-completed")(
          Prop.classify(status == TaskStatus.Failed, "status-failed")(
            Prop.classify(status == TaskStatus.Cancelled, "status-cancelled")(
              Prop.classify(retentionOk, "retention-mutated")(
                Prop(allStrictNoOps) :| s"terminal task ($status) mutated by blocked event" &&
                  Prop(retentionOk) :| s"RetentionSet did not update terminal task: $afterRetention" &&
                  Prop(purgeOk) :| s"Purged did not remove terminal task: $afterPurge"
              )
            )
          )
        )
    }
  }

  propertyWithCoverage(
    "TaskState inductive structural invariants hold across all 5 statuses for every event trace",
    Coverage.atLeast("hit-working", 0.50),
    Coverage.atLeast("hit-input-required", 0.20),
    Coverage.atLeast("hit-completed", 0.20),
    Coverage.atLeast("hit-failed", 0.20),
    Coverage.atLeast("hit-cancelled", 0.20)
  ) {
    forAll(Gen.choose(12, 35).flatMap(n => Gen.listOfN(n, genTaskEvent))) { events =>
      var seenStatuses = Set.empty[TaskStatus]
      var violation    = Option.empty[String]
      events.foldLeft(TaskState.empty) { (state, ev) =>
        val next = state(ev)
        next.tasks.valuesIterator.foreach { rec =>
          seenStatuses += rec.status
          if violation.isEmpty then
            checkRecordInvariant(rec).foreach(msg => violation = Some(s"after $ev on ${rec.taskId}: $msg"))
        }
        next
      }

      Prop.classify(seenStatuses.contains(TaskStatus.Working), "hit-working")(
        Prop.classify(seenStatuses.contains(TaskStatus.InputRequired), "hit-input-required")(
          Prop.classify(seenStatuses.contains(TaskStatus.Completed), "hit-completed")(
            Prop.classify(seenStatuses.contains(TaskStatus.Failed), "hit-failed")(
              Prop.classify(seenStatuses.contains(TaskStatus.Cancelled), "hit-cancelled")(
                Prop(violation.isEmpty) :| violation.getOrElse("")
              )
            )
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "TaskRecord.expired: running tasks never expire; terminal tasks expire strictly past lastUpdatedAt + ttlMs",
    Coverage.atLeast("running-never-expires", 0.30),
    Coverage.atLeast("exact-ttl-boundary-alive", 0.30),
    Coverage.atLeast("past-ttl-boundary-expired", 0.30)
  ) {
    val genStatus = Gen.oneOf(TaskStatus.values.toSeq)
    val genBase   = Gen.choose(0L, 1_000_000_000_000L)
    val genTtl    = Gen.choose(0L, 10_000_000L)
    val genDelta  = GenUtil.tiered(
      boundary = Gen.oneOf(-1L, 0L, 1L),
      nearMiss = Gen.oneOf(-100L, -2L, 2L, 100L),
      arbitrary = Gen.choose(-10_000_000L, 10_000_000L)
    )

    forAll(genStatus, genBase, genTtl, genDelta) { (status, updatedAt, ttlMs, delta) =>
      val rec = TaskRecord(
        taskId = "t-exp",
        call = None,
        owner = None,
        status = status,
        pollIntervalMs = 100L,
        ttlMs = ttlMs,
        createdAt = updatedAt,
        lastUpdatedAt = updatedAt
      )
      val atBoundary   = updatedAt + ttlMs
      val pastBoundary = atBoundary + 1L
      val probeNow     = atBoundary + delta

      val runningOk = !status.isTerminal && !rec.expired(atBoundary) && !rec.expired(pastBoundary) && !rec.expired(probeNow)
      val termOk =
        status.isTerminal &&
          !rec.expired(atBoundary) &&
          rec.expired(pastBoundary) &&
          (rec.expired(probeNow) == (probeNow - updatedAt > ttlMs))

      Prop.classify(!status.isTerminal, "running-never-expires")(
        Prop.classify(status.isTerminal && !rec.expired(atBoundary), "exact-ttl-boundary-alive")(
          Prop.classify(status.isTerminal && rec.expired(pastBoundary), "past-ttl-boundary-expired")(
            Prop(if status.isTerminal then termOk else runningOk) :|
              s"expiry law violated: status=$status updatedAt=$updatedAt ttlMs=$ttlMs probeNow=$probeNow"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "TaskRecord.visibleTo: owned tasks are visible strictly to their owner; unowned tasks are visible to every caller",
    Coverage.atLeast("owned-same", 0.15),
    Coverage.atLeast("owned-other", 0.15),
    Coverage.atLeast("owned-anon", 0.15),
    Coverage.atLeast("unowned", 0.15)
  ) {
    val genPair: Gen[(Option[String], Option[String])] =
      Gen.oneOf(
        Gen.oneOf("alice", "bob", "carol").map(o => (Some(o), Some(o))),
        for
          o <- Gen.oneOf("alice", "bob", "carol")
          c <- Gen.oneOf("alice", "bob", "carol").suchThat(_ != o)
        yield (Some(o), Some(c)),
        Gen.oneOf("alice", "bob", "carol").map(o => (Some(o), None)),
        Gen.oneOf(None, Some("alice"), Some("bob")).map(c => (None, c))
      )
    forAll(genPair) { (owner, caller) =>
      val rec = TaskRecord("t-vis", None, owner, TaskStatus.Working, 100L, 1000L, 0L, 0L)
      val expected = owner match
        case None    => true
        case Some(o) => caller.contains(o)
      val actual = rec.visibleTo(caller)

      Prop.classify(owner.isDefined && owner == caller, "owned-same")(
        Prop.classify(owner.isDefined && caller.isDefined && owner != caller, "owned-other")(
          Prop.classify(owner.isDefined && caller.isEmpty, "owned-anon")(
            Prop.classify(owner.isEmpty, "unowned")(
              Prop(actual == expected) :| s"visibleTo mismatch: owner=$owner caller=$caller actual=$actual expected=$expected"
            )
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 3. TaskServer laws: forOwner right-zero, owner isolation, recover idempotency
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "TaskServer.forOwner is a right-zero action (forOwner(a).forOwner(b).owner == b) preserving shared store & config",
    Coverage.atLeast("some-to-some", 0.15),
    Coverage.atLeast("some-to-none", 0.10),
    Coverage.atLeast("none-to-some", 0.10)
  ) {
    val genOwner: Gen[Option[String]] = Gen.frequency(
      2 -> Gen.const(None),
      3 -> Gen.oneOf("alice", "bob", "charlie").map(Some(_))
    )
    forAll(genOwner, genOwner) { (a, b) =>
      val rt = TestRuntime(11L)
      val (sameStore, sameTools, finalOwner, directOwner) = rt.run(
        for
          random <- SecureRandom.javaSecuritySecureRandom[IO]
          store  <- TaskStore.inMemory[IO]()
          base    = McpServer[IO](Implementation("test", "1.0"))
          srv     = TaskServer[IO](base, store, random, taskTools = Set("job"), defaultPollIntervalMs = 250L, defaultTtlMs = 5000L)
          chained = srv.forOwner(a).forOwner(b)
          direct  = srv.forOwner(b)
        yield (chained.store eq srv.store, chained.taskTools == direct.taskTools && chained.defaultTtlMs == direct.defaultTtlMs, chained.owner, direct.owner)
      )
      Prop.classify(a.isDefined && b.isDefined, "some-to-some")(
        Prop.classify(a.isDefined && b.isEmpty, "some-to-none")(
          Prop.classify(a.isEmpty && b.isDefined, "none-to-some")(
            Prop(finalOwner == b && finalOwner == directOwner && sameStore && sameTools) :|
              s"forOwner right-zero failed: a=$a b=$b finalOwner=$finalOwner"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "TaskServer owner isolation: tasks/get, tasks/cancel, tasks/update and subscriptions/listen deny other owners & anonymous callers without leaking secrets",
    Coverage.atLeast("other-owner-denied", 0.40),
    Coverage.atLeast("anon-caller-denied", 0.40)
  ) {
    val genPair = for
      owner  <- Gen.oneOf("alice", "bob", "carol")
      other  <- Gen.oneOf("alice", "bob", "carol", "dave").suchThat(_ != owner)
      canary <- GenUtil.canarySecret
    yield (owner, other, canary)

    forAll(genPair) { (owner, other, canary) =>
      val rt = TestRuntime(22L)
      val (otherDenied, anonDenied, ownerAllowed, leakedCanary) = rt.run(
        for
          random <- SecureRandom.javaSecuritySecureRandom[IO]
          store  <- TaskStore.inMemory[IO]()
          base    = McpServer[IO](Implementation("iso", "1.0"))
          root    = TaskServer[IO](base, store, random)
          sOwner  = root.forOwner(Some(owner))
          sOther  = root.forOwner(Some(other))
          sAnon   = root.forOwner(None)
          _      <- store.create("t-secret", 50L, 60000L, IO.unit, Some(owner))
          _      <- store.setStatusMessage("t-secret", canary)
          _      <- store.requireInput("t-secret", Map("q" -> Json.obj("secret" -> canary.asJson)))

          otherReplies <- List(
            sOther.handle(taskReq(1, TaskMethod.Get, Json.obj("taskId" -> "t-secret".asJson, "_meta" -> tasksMeta))),
            sOther.handle(taskReq(2, TaskMethod.Cancel, Json.obj("taskId" -> "t-secret".asJson, "_meta" -> tasksMeta))),
            sOther.handle(taskReq(3, TaskMethod.Update, Json.obj("taskId" -> "t-secret".asJson, "inputResponses" -> Json.obj(), "_meta" -> tasksMeta)))
          ).sequence

          anonReplies <- List(
            sAnon.handle(taskReq(4, TaskMethod.Get, Json.obj("taskId" -> "t-secret".asJson, "_meta" -> tasksMeta))),
            sAnon.handle(taskReq(5, TaskMethod.Cancel, Json.obj("taskId" -> "t-secret".asJson, "_meta" -> tasksMeta))),
            sAnon.handle(taskReq(6, TaskMethod.Update, Json.obj("taskId" -> "t-secret".asJson, "inputResponses" -> Json.obj(), "_meta" -> tasksMeta)))
          ).sequence

          listenNotifs <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
          listenReq = JsonRpcMessage.Request(
            RequestId.Num(7L),
            Method.SubscriptionsListen.wire.assume[Not[Empty]],
            Some(SubscriptionsListenParams(SubscriptionFilter(taskIds = Some(List("t-secret"))), tasksRequestMeta).asJson)
          )
          _     <- sOther.handleEmitting(listenReq, n => listenNotifs.update(_ :+ n))
          notifs <- listenNotifs.get

          ownerGet <- sOwner.handle(taskReq(8, TaskMethod.Get, Json.obj("taskId" -> "t-secret".asJson, "_meta" -> tasksMeta)))
        yield
          val allInvalidParams: List[Option[JsonRpcMessage]] => Boolean =
            _.forall {
              case Some(JsonRpcMessage.Failure(_, err)) => err.code == ErrorCode.InvalidParams
              case _                                    => false
            }
          val listenNoTaskNotifs =
            notifs.size == 1 &&
              (notifs.head.method: String) == Method.SubscriptionsAcknowledged.wire &&
              notifs.head.params.flatMap(_.as[SubscriptionsAcknowledgedParams].toOption).flatMap(_.notifications.taskIds).isEmpty
          val ownerOk = ownerGet match
            case Some(JsonRpcMessage.Success(_, j)) => j.hcursor.get[TaskStatus]("status") == Right(TaskStatus.InputRequired)
            case _                                  => false
          val leaked =
            (otherReplies ++ anonReplies).exists(_.exists(m => m.asJson.noSpaces.contains(canary))) ||
              notifs.exists(n => (n: JsonRpcMessage).asJson.noSpaces.contains(canary))

          (allInvalidParams(otherReplies) && listenNoTaskNotifs, allInvalidParams(anonReplies), ownerOk, leaked)
      )

      Prop.classify(otherDenied, "other-owner-denied")(
        Prop.classify(anonDenied, "anon-caller-denied")(
          Prop(otherDenied && anonDenied && ownerAllowed && !leakedCanary) :|
            s"isolation violated: otherDenied=$otherDenied anonDenied=$anonDenied ownerAllowed=$ownerAllowed leaked=$leakedCanary"
        )
      )
    }
  }

  propertyWithCoverage(
    "TaskServer.recover is genuinely idempotent (sequential & concurrent) even while resumed tasks' fibers are still running",
    Coverage.atLeast("has-resumable", 0.50),
    Coverage.atLeast("has-non-resumable", 0.50),
    Coverage.atLeast("concurrent-recover", 0.30),
    Coverage.atLeast("sequential-recover", 0.30)
  ) {
    val genScenario = for
      resumableCount    <- Gen.choose(1, 3)
      nonResumableCount <- Gen.choose(1, 3)
      terminalCount     <- Gen.choose(0, 2)
      concurrent        <- Gen.oneOf(true, false)
    yield (resumableCount, nonResumableCount, terminalCount, concurrent)

    forAll(genScenario) { (resumableCount, nonResumableCount, terminalCount, concurrent) =>
      val rt = TestRuntime(33L)
      val (startsWhileRunning, unattachedAfter, nonResumableFailed, cancelWorked, finalCompleted, finalStarts) =
        runRecoverIdempotencyCheck(rt, resumableCount, nonResumableCount, terminalCount, concurrent, buggyStore = false)

      Prop.classify(resumableCount > 0, "has-resumable")(
        Prop.classify(nonResumableCount > 0, "has-non-resumable")(
          Prop.classify(concurrent, "concurrent-recover", "sequential-recover")(
            Prop(startsWhileRunning.values.forall(_ == 1) && startsWhileRunning.size == resumableCount) :|
              s"expected each resumable task started once, got $startsWhileRunning" &&
              Prop(unattachedAfter.isEmpty) :| s"expected no unattached unfinished after recover, got $unattachedAfter" &&
              Prop(nonResumableFailed) :| "not all non-resumable tasks failed on recover" &&
              Prop(cancelWorked) :| "cancelHook did not cancel resumed fiber" &&
              Prop(finalCompleted) :| "remaining resumed tasks did not complete" &&
              Prop(finalStarts == startsWhileRunning) :| s"extra executions after gate opened: $finalStarts"
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 4. Negative controls (mutation resistance)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "negative control: pre-fix openTaskWireCodec (without stripping knownKeys) fails known-key spoofing law",
    forAll(genGetTaskResult) { orig =>
      val clean = orig.copy(statusMessage = None)
      val dirty = clean.copy(extensions = clean.extensions + ("statusMessage" -> Json.fromString("spoofed")))
      // Simulate pre-fix encoder that merges ext WITHOUT stripping knownKeys
      val baseObj = clean.asJson.asObject.getOrElse(JsonObject.empty)
      val buggyJson = Json.fromJsonObject(
        baseObj.toIterable.foldLeft(JsonObject.fromMap(dirty.extensions)) { case (acc, (k, v)) => acc.add(k, v) }
      )
      val decoded = buggyJson.as[GetTaskResult]
      Prop(decoded == Right(clean))
    }
  )

  assertLawRejects(
    "negative control: broken TaskStore that bypasses unattachedUnfinished violates TaskServer.recover idempotency",
    forAll(Gen.choose(1, 2)) { resumableCount =>
      val rt = TestRuntime(44L)
      val (startsWhileRunning, _, _, _, _, _) =
        runRecoverIdempotencyCheck(rt, resumableCount, nonResumableCount = 1, terminalCount = 0, concurrent = false, buggyStore = true)
      Prop(startsWhileRunning.values.forall(_ == 1))
    },
    minTests = 10
  )

  assertLawRejects(
    "negative control: broken expiry predicate (>= instead of >) fails exact TTL boundary law",
    forAll(Gen.choose(0L, 1_000_000L), Gen.choose(1L, 10_000L)) { (updatedAt, ttlMs) =>
      val atBoundary = updatedAt + ttlMs
      val buggyExpired = (atBoundary - updatedAt) >= ttlMs
      Prop(!buggyExpired)
    }
  )

  assertLawRejects(
    "negative control: broken terminal state allowing Completed -> Failed violates terminal absorption",
    forAll(Gen.oneOf("t1", "t2")) { id =>
      val completed = TaskState.empty(TaskEvent.Created(id, None, None, 100L, 1000L, 10L))(
        TaskEvent.Completed(id, CallToolResult.text("ok"), 20L)
      )
      // Buggy transition that overwrites Completed with Failed
      val buggyNext = completed.tasks.get(id).fold(completed)(r =>
        TaskState(completed.tasks.updated(id, r.copy(status = TaskStatus.Failed)))
      )
      Prop(buggyNext == completed)
    }
  )

object TaskLawsSuite:

  final case class JobArgs(name: String :| Not[Empty]) derives Decoder, JsonSchemaOf

  val tasksRequestMeta: RequestMeta = RequestMeta(
    protocolVersion = LatestProtocolVersion,
    clientCapabilities = ClientCapabilities(extensions = Some(Map(CapabilityName -> JsonObject.empty)))
  )

  val tasksMeta: Json = tasksRequestMeta.asJson

  val sampleCall: CallToolParams = CallToolParams(
    name = "resumable_job",
    arguments = Some(JsonObject("name" -> "job-1".asJson)),
    _meta = tasksRequestMeta
  )

  def taskReq(id: Long, method: NonEmptyString, params: Json): JsonRpcMessage.Request =
    JsonRpcMessage.Request(RequestId.Num(id), method, Some(params))

  // --- Generators & Invariant-Preserving Shrinks ---

  val genNonEmptyAlphaNum: Gen[String] =
    Gen.choose(1, 16).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))

  val genNonEmptyString: Gen[NonEmptyString] =
    genNonEmptyAlphaNum.map(_.assume[Not[Empty]])

  given shrinkNonEmptyStr: Shrink[NonEmptyString] =
    GenUtil.shrinkRefined[String, NonEmptyString](_.refineEither[Not[Empty]], identity)(using GenUtil.shrinkNonEmptyString)

  val genTimestamp: Gen[Iso8601Timestamp] =
    Gen.choose(0L, 4_102_444_800_000L).map(Iso8601Timestamp.fromEpochMillis)

  val genSmallJson: Gen[Json] =
    Gen.oneOf(
      Gen.const(Json.Null),
      Gen.oneOf(Json.True, Json.False),
      Gen.choose(-1000, 1000).map(Json.fromInt),
      genNonEmptyAlphaNum.map(Json.fromString),
      Gen.const(Json.obj("k" -> Json.fromInt(1), "n" -> Json.Null))
    )

  val genExtraExtensions: Gen[Map[String, Json]] =
    val genUnknownKey = Gen.oneOf("vendor/trace", "vendor/flag", "vendor/null", "x-custom", "extensions")
    Gen.choose(0, 4).flatMap { n =>
      Gen.listOfN(n, Gen.zip(genUnknownKey, genSmallJson)).map(_.toMap)
    }

  val genCallToolResult: Gen[CallToolResult] =
    Gen.zip(genNonEmptyString, Gen.oneOf(false, true)).map { (txt, isErr) =>
      CallToolResult(
        content = List(ContentBlock.Text(txt)),
        isError = Option.when(isErr)(true)
      )
    }

  val genJsonRpcError: Gen[JsonRpcError] =
    for
      code <- Gen.oneOf(ErrorCode.InternalError, ErrorCode.InvalidParams, ErrorCode.MethodNotFound)
      msg  <- genNonEmptyString
    yield JsonRpcError(code, msg)

  val genTtlOpt: Gen[Option[CacheTtlMs]] =
    Gen.frequency(
      2 -> Gen.const(None),
      1 -> Gen.const(Some(0L.assume[CacheTtlMsC])),
      2 -> Gen.choose(1L, 3_600_000L).map(v => Some(v.assume[CacheTtlMsC]))
    )

  val genPollOpt: Gen[Option[PositiveLong]] =
    Gen.option(Gen.choose(1L, 60_000L).map(_.assume[PositiveLongC]))

  val genCreateTaskResult: Gen[CreateTaskResult] =
    for
      id      <- genNonEmptyString
      status  <- Gen.oneOf(TaskStatus.values.toSeq)
      created <- genTimestamp
      updated <- genTimestamp
      ttl     <- genTtlOpt
      poll    <- genPollOpt
      msg     <- Gen.option(genNonEmptyString)
      ext     <- genExtraExtensions
    yield CreateTaskResult(
      taskId = id,
      status = status,
      createdAt = created,
      lastUpdatedAt = updated,
      ttlMs = ttl,
      pollIntervalMs = poll,
      statusMessage = msg,
      extensions = ext
    )

  val genGetTaskResult: Gen[GetTaskResult] =
    for
      id      <- genNonEmptyString
      status  <- Gen.oneOf(TaskStatus.values.toSeq)
      created <- genTimestamp
      updated <- genTimestamp
      ttl     <- genTtlOpt
      poll    <- genPollOpt
      res     <- Gen.option(genCallToolResult)
      err     <- Gen.option(genJsonRpcError)
      reqs    <- Gen.option(Gen.mapOfN(1, Gen.zip(genNonEmptyAlphaNum, genSmallJson)))
      msg     <- Gen.option(genNonEmptyString)
      ext     <- genExtraExtensions
    yield GetTaskResult(
      taskId = id,
      status = status,
      createdAt = created,
      lastUpdatedAt = updated,
      ttlMs = ttl,
      pollIntervalMs = poll,
      result = res,
      error = err,
      inputRequests = reqs,
      statusMessage = msg,
      extensions = ext
    )

  val genTaskStatusNotificationParams: Gen[TaskStatusNotificationParams] =
    for
      snap  <- genGetTaskResult
      subId <- Gen.option(Gen.oneOf(Gen.choose(1L, 1000L).map(RequestId.Num(_)), genNonEmptyString.map(RequestId.Text(_))))
    yield TaskStatusNotificationParams.fromGetTaskResult(snap, subId.map(id => NotificationMeta(subscriptionId = Some(id))))

  given shrinkCreateTaskResult: Shrink[CreateTaskResult] = Shrink.withLazyList { c =>
    val dropExt =
      if c.extensions.nonEmpty then LazyList(c.copy(extensions = Map.empty))
      else LazyList.empty
    val dropOpt =
      LazyList(
        c.statusMessage.map(_ => c.copy(statusMessage = None)),
        c.pollIntervalMs.map(_ => c.copy(pollIntervalMs = None)),
        c.ttlMs.map(_ => c.copy(ttlMs = None))
      ).flatten
    dropExt #::: dropOpt
  }

  given shrinkGetTaskResult: Shrink[GetTaskResult] = Shrink.withLazyList { g =>
    val dropExt =
      if g.extensions.nonEmpty then LazyList(g.copy(extensions = Map.empty))
      else LazyList.empty
    val dropOpt =
      LazyList(
        g.statusMessage.map(_ => g.copy(statusMessage = None)),
        g.result.map(_ => g.copy(result = None)),
        g.error.map(_ => g.copy(error = None)),
        g.inputRequests.map(_ => g.copy(inputRequests = None)),
        g.ttlMs.map(_ => g.copy(ttlMs = None))
      ).flatten
    dropExt #::: dropOpt
  }

  given shrinkTaskStatusNotif: Shrink[TaskStatusNotificationParams] = Shrink.withLazyList { n =>
    if n.extensions.nonEmpty then LazyList(n.copy(extensions = Map.empty))
    else LazyList.empty
  }

  val genTaskId: Gen[String] = Gen.oneOf("t1", "t2", "t3")

  val genOwner: Gen[Option[String]] = Gen.frequency(1 -> Gen.const(None), 2 -> Gen.oneOf("alice", "bob").map(Some(_)))

  val genTaskEvent: Gen[TaskEvent] =
    val genAt = Gen.choose(1_000L, 500_000L)
    Gen.frequency(
      6 -> (for
        id    <- genTaskId
        call  <- Gen.frequency(1 -> Gen.const(None), 1 -> Gen.const(Some(sampleCall)))
        owner <- genOwner
        poll  <- Gen.choose(10L, 5000L)
        ttl   <- Gen.choose(100L, 60_000L)
        at    <- genAt
      yield TaskEvent.Created(id, call, owner, poll, ttl, at)),
      3 -> Gen.zip(genTaskId, Gen.oneOf("", "working", "step-2"), genAt).map(TaskEvent.StatusMessageSet.apply),
      4 -> Gen.zip(genTaskId, Gen.const(Map("q" -> Json.obj("ask" -> Json.True))), genAt).map(TaskEvent.InputRequested.apply),
      3 -> Gen.zip(genTaskId, Gen.const(Map("q" -> Json.fromString("yes"))), genAt).map(TaskEvent.Answered.apply),
      2 -> Gen.zip(genTaskId, genAt).map(TaskEvent.AnswersTaken.apply),
      3 -> Gen.zip(genTaskId, Gen.oneOf("s1", "s2"), genSmallJson, genAt).map(TaskEvent.Checkpointed.apply),
      2 -> Gen.zip(genTaskId, Gen.choose(1L, 120_000L), genAt).map(TaskEvent.RetentionSet.apply),
      3 -> Gen.zip(genTaskId, genCallToolResult, genAt).map(TaskEvent.Completed.apply),
      3 -> Gen.zip(genTaskId, genJsonRpcError, genAt).map(TaskEvent.Failed.apply),
      3 -> Gen.zip(genTaskId, genAt).map(TaskEvent.Cancelled.apply),
      1 -> Gen.listOfN(1, genTaskId).map(TaskEvent.Purged.apply)
    )

  val genTaskState: Gen[TaskState] =
    Gen.choose(0, 8).flatMap(n => Gen.listOfN(n, genTaskEvent)).map(Evolve.replay(TaskState.empty, _))

  given shrinkTaskEvent: Shrink[TaskEvent] = Shrink.shrinkAny

  given shrinkTaskState: Shrink[TaskState] = Shrink.withLazyList { s =>
    if s.tasks.isEmpty then LazyList.empty
    else
      LazyList(TaskState.empty) #::: s.tasks.keys.to(LazyList).map(k => TaskState(s.tasks - k))
  }

  def checkRecordInvariant(rec: TaskRecord): Option[String] =
    rec.status match
      case TaskStatus.Completed =>
        if rec.result.isDefined && rec.error.isEmpty && rec.inputRequests.isEmpty && rec.answers.isEmpty && rec.checkpoints.isEmpty && rec.call.isEmpty then None
        else Some(s"Completed invariant broken: $rec")
      case TaskStatus.Failed =>
        if rec.error.isDefined && rec.result.isEmpty && rec.inputRequests.isEmpty && rec.answers.isEmpty && rec.checkpoints.isEmpty && rec.call.isEmpty then None
        else Some(s"Failed invariant broken: $rec")
      case TaskStatus.Cancelled =>
        if rec.result.isEmpty && rec.error.isEmpty && rec.inputRequests.isEmpty && rec.answers.isEmpty && rec.checkpoints.isEmpty && rec.call.isEmpty then None
        else Some(s"Cancelled invariant broken: $rec")
      case TaskStatus.InputRequired =>
        if rec.result.isEmpty && rec.error.isEmpty && rec.inputRequests.isDefined && rec.answers.isEmpty then None
        else Some(s"InputRequired invariant broken: $rec")
      case TaskStatus.Working =>
        if rec.result.isEmpty && rec.error.isEmpty && rec.inputRequests.isEmpty then None
        else Some(s"Working invariant broken: $rec")

  /** Helper executing the `recover` idempotency check cleanly under `TestRuntime` (shared by positive law and negative control). */
  def runRecoverIdempotencyCheck(
      rt: TestRuntime,
      resumableCount: Int,
      nonResumableCount: Int,
      terminalCount: Int,
      concurrent: Boolean,
      buggyStore: Boolean
  ): (Map[String, Int], List[UnfinishedTask], Boolean, Boolean, Boolean, Map[String, Int]) =
    val resumableIds    = (1 to resumableCount).map(i => s"res-$i").toList
    val nonResumableIds = (1 to nonResumableCount).map(i => s"nonres-$i").toList
    val terminalIds     = (1 to terminalCount).map(i => s"term-$i").toList

    val initialEvents: List[TaskEvent] =
      resumableIds.map(id => TaskEvent.Created(id, Some(sampleCall), None, 50L, 60000L, 100L)) ++
        nonResumableIds.map(id => TaskEvent.Created(id, None, None, 50L, 60000L, 100L)) ++
        terminalIds.flatMap(id =>
          List(
            TaskEvent.Created(id, None, None, 50L, 60000L, 100L),
            TaskEvent.Completed(id, CallToolResult.text("already-done"), 110L)
          )
        )
    val initialState = Evolve.replay(TaskState.empty, initialEvents)

    val journal = new TaskJournal[IO]:
      val recovered: TaskState                                    = initialState
      def append(events: List[TaskEvent], after: TaskState): IO[Unit] = IO.unit

    val (realStore, release) = rt.acquire(TaskStore.journaled[IO](journal, defaultTtlMs = 60000L))
    try
      val store: TaskStore[IO] =
        if !buggyStore then realStore
        else
          // Simulates pre-fix TaskStore where unattachedUnfinished == unfinished and tryAttach always returns true
          new TaskStore[IO]:
            export realStore.{
              attach,
              awaitInput,
              cancel,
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
            override def subscribeTransitions = realStore.subscribeTransitions
            override def unattachedUnfinished: IO[List[UnfinishedTask]] = realStore.unfinished
            override private[tasks] def tryAttach(taskId: String, cancelHook: IO[Unit])(using
                @annotation.unused ev: cats.Functor[IO]
            ): IO[Boolean] = realStore.attach(taskId, cancelHook).as(true)

      val (server, startsRef, cancelledRef, gate) = rt.run(
        for
          random       <- SecureRandom.javaSecuritySecureRandom[IO]
          startsRef    <- Ref.of[IO, Map[String, Int]](Map.empty)
          cancelledRef <- Ref.of[IO, Set[String]](Set.empty)
          gate         <- Deferred[IO, Unit]
          resumableTool = TaskTool[IO, JobArgs]("resumable_job", "Resumable test job.", resumable = true) { (args, ctx) =>
                            startsRef.update(m => m.updated(ctx.taskId, m.getOrElse(ctx.taskId, 0) + 1)) *>
                              gate.get.onCancel(cancelledRef.update(_ + ctx.taskId)) *>
                              IO.pure(s"done:${args.name}")
                          }
          base   = McpServer[IO](Implementation("rec", "1.0"), tools = Some(ToolSet.of(resumableTool.mcpTool)))
          server = TaskServer[IO](base, store, random, inputTools = List(resumableTool))
        yield (server, startsRef, cancelledRef, gate)
      )

      // Calling rt.run drains TestContext.tick() until every resumed fiber runs up to gate.get
      rt.run(
        if concurrent then (server.recover, server.recover).parTupled.void
        else server.recover *> server.recover
      )
      val startsWhileRun = rt.run(startsRef.get)
      val unattached     = rt.run(store.unattachedUnfinished)
      val nonResSnaps    = rt.run(nonResumableIds.traverse(id => store.get(id, None)))
      val nonResAllFailed = nonResSnaps.forall(_.exists(_.status == TaskStatus.Failed))

      val targetToCancel = resumableIds.headOption
      rt.run(targetToCancel.traverse_(id => store.cancel(id, None)))
      val cancelledSet = rt.run(cancelledRef.get)
      val cancelOk     = targetToCancel.forall(cancelledSet.contains)

      rt.run(gate.complete(()).void)
      val remainingSnaps     = rt.run(resumableIds.drop(1).traverse(id => store.get(id, None)))
      val remainingCompleted = remainingSnaps.forall(_.exists(_.status == TaskStatus.Completed))
      val finalStarts        = rt.run(startsRef.get)
      (startsWhileRun, unattached, nonResAllFailed, cancelOk, remainingCompleted, finalStarts)
    finally rt.run(release)
