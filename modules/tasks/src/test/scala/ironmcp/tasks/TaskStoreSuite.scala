package ironmcp
package tasks

import cats.effect.{IO, Ref}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.{CallToolResult, ContentBlock, Iso8601TimestampC, JsonRpcError, ResultType}
import ironmcp.tasks.TaskModels.*
import munit.CatsEffectSuite

class TaskStoreSuite extends CatsEffectSuite:

  test("TaskStore lifecycle: working -> completed"):
    for
      store <- TaskStore.inMemory[IO](defaultPollIntervalMs = 500L)
      created <- store.create("task-1", pollIntervalMs = 500L, ttlMs = 60000L, cancelHook = IO.unit, owner = None)
      _ = assertEquals(created.taskId, "task-1")
      _ = assertEquals(created.status, TaskStatus.Working)
      _ = assertEquals(created.lastUpdatedAt, created.createdAt)

      initialSnap <- store.get("task-1", None)
      _ = assertEquals(initialSnap.map(_.status), Some(TaskStatus.Working))
      _ = assertEquals(initialSnap.map(_.resultType), Some(ResultType.Complete))
      _ = assertEquals(initialSnap.map(_.createdAt), Some(created.createdAt))

      callRes = CallToolResult(content = List(ContentBlock.Text("Done!")))
      _ <- store.complete("task-1", callRes)

      completedSnap <- store.get("task-1", None)
      _ = assertEquals(completedSnap.map(_.status), Some(TaskStatus.Completed))
      _ = assertEquals(completedSnap.flatMap(_.result), Some(callRes))
      _ = assertEquals(completedSnap.map(_.createdAt), Some(created.createdAt))
      _ = assert(completedSnap.map(_.lastUpdatedAt).exists(u => (u: String).endsWith("Z")))
      _ = assert(completedSnap.map(_.lastUpdatedAt).exists(u => (u: String).refineEither[Iso8601TimestampC].isRight))
    yield ()

  test("TaskStore cancellation triggers cancelHook and sets status to Cancelled"):
    for
      cancelledHookRan <- Ref.of[IO, Boolean](false)
      store <- TaskStore.inMemory[IO]()
      _ <- store.create("task-cancel", pollIntervalMs = 500L, ttlMs = 60000L, cancelHook = cancelledHookRan.set(true), owner = None)

      cancelRes <- store.cancel("task-cancel", None)
      _ = assertEquals(cancelRes, Some(CancelTaskResult()))

      hookTriggered <- cancelledHookRan.get
      _ = assert(hookTriggered)

      snap <- store.get("task-cancel", None)
      _ = assertEquals(snap.map(_.status), Some(TaskStatus.Cancelled))
    yield ()

  test("Terminal state is immutable"):
    for
      store <- TaskStore.inMemory[IO]()
      _ <- store.create("task-terminal", pollIntervalMs = 500L, ttlMs = 60000L, cancelHook = IO.unit, owner = None)
      _ <- store.complete("task-terminal", CallToolResult(content = Nil))

      // Attempting to fail or cancel a completed task does not alter its terminal status
      _ <- store.fail("task-terminal", JsonRpcError(ironmcp.protocol.ErrorCode.InternalError, "too late".assume[Not[Empty]]))
      snap <- store.get("task-terminal", None)
      _ = assertEquals(snap.map(_.status), Some(TaskStatus.Completed))
    yield ()

  test("An owned task is invisible to everyone but its owner"):
    for
      store   <- TaskStore.inMemory[IO]()
      _       <- store.create("task-alice", pollIntervalMs = 500L, ttlMs = 60000L, cancelHook = IO.unit, owner = Some("alice"))
      byAlice <- store.get("task-alice", Some("alice"))
      byBob   <- store.get("task-alice", Some("bob"))
      byNone  <- store.get("task-alice", None)
      bobCancel <- store.cancel("task-alice", Some("bob"))
      bobUpdate <- store.update("task-alice", Map.empty, Some("bob"))
      after   <- store.get("task-alice", Some("alice"))
    yield
      assert(byAlice.isDefined)
      assertEquals(byBob, None)
      assertEquals(byNone, None)
      assertEquals(bobCancel, None)
      assertEquals(bobUpdate, None)
      assertEquals(after.map(_.status), Some(TaskStatus.Working))

  test("TaskStore defaults non-positive intervals, handles requireInput/update, terminal no-ops, and TTL eviction"):
    import io.circe.Json
    import io.circe.syntax.*
    import ironmcp.protocol.ErrorCode
    import scala.concurrent.duration.*
    for
      store <- TaskStore.inMemory[IO](defaultPollIntervalMs = 250L, defaultTtlMs = 50L)
      c0    <- store.create("t-def", pollIntervalMs = 0L, ttlMs = 0L, cancelHook = IO.unit, owner = None)
      _     <- store.requireInput("t-def", Map("name" -> Json.obj("prompt" -> "name?".asJson)))
      g1    <- store.get("t-def", None)
      u1    <- store.update("t-def", Map("name" -> "ada".asJson), None)
      g2    <- store.get("t-def", None)
      u2    <- store.update("t-def", Map.empty, None)
      _     <- store.fail("t-def", JsonRpcError(ErrorCode.InternalError, "boom"))
      // Terminal no-ops (before TTL expires)
      _     <- store.complete("t-def", CallToolResult(Nil))
      _     <- store.fail("t-def", JsonRpcError(ErrorCode.InternalError, "again"))
      _     <- store.requireInput("t-def", Map.empty)
      cTerm <- store.cancel("t-def", None)
      gTerm <- store.get("t-def", None)
      cMiss <- store.cancel("missing", None)
      uMiss <- store.update("missing", Map.empty, None)
      _     <- IO.sleep(100.millis)
      // Trigger TTL eviction on create
      _     <- store.create("t-new", pollIntervalMs = 100L, ttlMs = 100L, cancelHook = IO.unit, owner = None)
      evicted <- store.get("t-def", None)
    yield
      assertEquals(c0.pollIntervalMs: Option[Long], Some(250L))
      assertEquals(c0.ttlMs: Option[Long], Some(50L))
      assertEquals(g1.map(_.status), Some(TaskStatus.InputRequired))
      assertEquals(u1, Some(UpdateTaskResult()))
      assertEquals(g2.map(_.status), Some(TaskStatus.Working))
      assertEquals(u2, Some(UpdateTaskResult()))
      assertEquals(cTerm, Some(CancelTaskResult()))
      assertEquals(gTerm.map(_.status), Some(TaskStatus.Failed))
      assertEquals(cMiss, None)
      assertEquals(uMiss, None)
      assertEquals(evicted, None)

  test("store.get, store.cancel, and store.update return None for expired finished tasks without waiting for store.create"):
    import scala.concurrent.duration.*
    for
      hookRan <- Ref.of[IO, Boolean](false)
      store   <- TaskStore.inMemory[IO](defaultPollIntervalMs = 100L, defaultTtlMs = 20L)
      _       <- store.create("t-done", pollIntervalMs = 100L, ttlMs = 20L, cancelHook = hookRan.set(true), owner = None)
      _       <- store.create("t-running", pollIntervalMs = 100L, ttlMs = 20L, cancelHook = IO.unit, owner = None)
      _       <- store.complete("t-done", CallToolResult(content = Nil))
      _       <- IO.sleep(50.millis)
      // No store.create called after expiry: get, cancel, and update all check current clock
      expiredGet    <- store.get("t-done", None)
      expiredCancel <- store.cancel("t-done", None)
      expiredUpdate <- store.update("t-done", Map.empty, None)
      didRunHook    <- hookRan.get
      stillRun      <- store.get("t-running", None)
    yield
      assertEquals(expiredGet, None)
      assertEquals(expiredCancel, None)
      assertEquals(expiredUpdate, None)
      assertEquals(didRunHook, false)
      assertEquals(stillRun.map(_.status), Some(TaskStatus.Working))

  test("TaskStore rejects empty taskId on create, returns None for empty taskId on cancel/update, and clears empty statusMessage"):
    for
      store      <- TaskStore.inMemory[IO]()
      badCreate  <- store.create("", pollIntervalMs = 100L, ttlMs = 1000L, cancelHook = IO.unit, owner = None).attempt
      badCancel  <- store.cancel("", None)
      badUpdate  <- store.update("", Map.empty, None)
      _          <- store.create("t-msg", pollIntervalMs = 100L, ttlMs = 1000L, cancelHook = IO.unit, owner = None)
      _          <- store.setStatusMessage("t-msg", "working hard")
      withMsg    <- store.get("t-msg", None)
      _          <- store.setStatusMessage("t-msg", "")
      clearedMsg <- store.get("t-msg", None)
    yield
      assert(badCreate.left.exists(_.isInstanceOf[IllegalArgumentException]), badCreate)
      assertEquals(badCancel, None)
      assertEquals(badUpdate, None)
      assertEquals(withMsg.flatMap(_.statusMessage).map(identity[String]), Some("working hard"))
      assertEquals(clearedMsg.flatMap(_.statusMessage), None)

  test("subscribeTransitions emits every observable lifecycle transition and skips internal bookkeeping"):
    import io.circe.Json
    import io.circe.syntax.*
    import ironmcp.protocol.ErrorCode
    import scala.concurrent.duration.*

    for
      store <- TaskStore.inMemory[IO]()
      observed <- store.subscribeTransitions.use { stream =>
        for
          collected <- Ref.of[IO, List[TaskRecord]](Nil)
          fiber     <- stream.evalTap(r => collected.update(_ :+ r)).take(7).compile.drain.start
          _         <- store.create("t-1", 100L, 60000L, IO.unit, Some("alice"))
          _         <- store.setStatusMessage("t-1", "step 1")
          _         <- store.recordCheckpoint("t-1", "k1", Json.fromInt(1)) // internal: not emitted
          _         <- store.setRetention("t-1", 120000L)                   // retention: not emitted
          _         <- store.requireInput("t-1", Map("q" -> Json.obj("prompt" -> "ok?".asJson)))
          _         <- store.update("t-1", Map("q" -> Json.True), Some("alice"))
          _         <- store.complete("t-1", CallToolResult.text("done"))
          _         <- store.fail("t-1", JsonRpcError(ErrorCode.InternalError, "ignored")) // terminal no-op
          _         <- store.create("t-2", 100L, 60000L, IO.unit, Some("bob"))
          _         <- store.cancel("t-2", Some("bob"))
          _         <- fiber.joinWithNever.timeout(2.seconds)
          items     <- collected.get
        yield items
      }
    yield
      assertEquals(
        observed.map(r => (r.taskId, r.status, r.statusMessage)),
        List(
          ("t-1", TaskStatus.Working, None),
          ("t-1", TaskStatus.Working, Some("step 1")),
          ("t-1", TaskStatus.InputRequired, Some("step 1")),
          ("t-1", TaskStatus.Working, Some("step 1")),
          ("t-1", TaskStatus.Completed, Some("step 1")),
          ("t-2", TaskStatus.Working, None),
          ("t-2", TaskStatus.Cancelled, None)
        )
      )
      assertEquals(observed(4).owner, Some("alice"))
      assertEquals(observed(4).result.isDefined, true)

  test("subscribeTransitions does not block writers when a subscriber stops draining"):
    import cats.syntax.all.*
    import scala.concurrent.duration.*

    for
      store <- TaskStore.inMemory[IO]()
      _ <- store.subscribeTransitions.use { _ =>
        // Never pull from stream while pushing more than SubscriberQueueCapacity (256) transitions
        (1 to 300).toList.traverse_ { i =>
          val id = s"t-$i"
          store.create(id, 100L, 60000L, IO.unit, None) *> store.complete(id, CallToolResult.text(id))
        }
      }.timeout(5.seconds)
      last <- store.get("t-300", None)
    yield assertEquals(last.map(_.status), Some(TaskStatus.Completed))
