package ironmcp
package tasks

import cats.effect.{IO, Ref, Resource}
import ironmcp.laws.{Coverage, EffectCommands, LawSuite, TestRuntime}
import ironmcp.tasks.TaskStoreCommandsSuite.{BaseTaskStoreCommands, DefaultPollMs, DefaultTtlMs}
import org.scalacheck.{Gen, Prop}

import java.nio.file.{Files, Path, StandardCopyOption}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** JVM-only stateful `EffectCommands` + `TestRuntime` model-based verification for `TaskStore.journaled(FileTaskJournal)` with `RestartJournal`. */
class JournaledTaskStoreCommandsSuite extends LawSuite:

  import JournaledTaskStoreCommandsSuite.*

  checkLaws(
    EffectCommands.laws(
      name = "TaskStoreCommands(FileTaskJournal)",
      cmds = JournaledTaskStoreCommands,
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
        Coverage.hit("RestartJournal"),
        Coverage.hit("restart-clean"),
        Coverage.hit("restart-crash"),
        Coverage.hit("cancel-hook-fired"),
        Coverage.hit("expired-hidden")
      ),
      scale = 0.5
    )
  )

object JournaledTaskStoreCommandsSuite:

  private def openStore(dir: Path, snapshotEvery: Int): Resource[IO, TaskStore[IO]] =
    FileTaskJournal
      .open[IO](dir, snapshotEvery = snapshotEvery, fsync = false)
      .flatMap(TaskStore.journaled[IO](_, defaultTtlMs = DefaultTtlMs, defaultPollIntervalMs = DefaultPollMs, maxBatch = 4))

  private def copyDirSnapshot(src: Path): Path =
    val dst = Files.createTempDirectory("iron-mcp-tasks-crash-")
    val s   = Files.list(src)
    try
      s.iterator.asScala.foreach { p =>
        if Files.isRegularFile(p) then
          Files.copy(p, dst.resolve(p.getFileName), StandardCopyOption.REPLACE_EXISTING): Unit
      }
    finally s.close()
    dst

  private def deleteRecursively(root: Path): Unit =
    if Files.exists(root) then
      val s = Files.walk(root)
      try s.iterator.asScala.toList.reverse.foreach(p => Files.deleteIfExists(p): Unit)
      finally s.close()

  final class JournaledSut(
      var dir: Path,
      val snapshotEvery: Int,
      val runtime: TestRuntime,
      var store: TaskStore[IO],
      var release: IO[Unit],
      val cancelCounts: Ref[IO, Map[String, Int]]
  ):
    def restart(clean: Boolean): Unit =
      if clean then
        runtime.run(release)
      else
        val crashedDir = copyDirSnapshot(dir)
        runtime.run(release)
        deleteRecursively(dir)
        dir = crashedDir
      val (nextStore, nextRel) = runtime.acquire(openStore(dir, snapshotEvery))
      store = nextStore
      release = nextRel

    def close(): Unit =
      try runtime.run(release)
      finally deleteRecursively(dir)

  object JournaledTaskStoreCommands extends BaseTaskStoreCommands[JournaledSut](supportsRestart = true):

    override def newSut(state: State): JournaledSut =
      val dir       = Files.createTempDirectory("iron-mcp-tasks-cmds-")
      val rt        = TestRuntime(88L)
      val (s, rel)  = rt.acquire(openStore(dir, snapshotEvery = 4))
      val counts    = rt.run(Ref.of[IO, Map[String, Int]](Map.empty))
      new JournaledSut(dir, snapshotEvery = 4, rt, s, rel, counts)

    override def destroySut(sut: JournaledSut): Unit = sut.close()

    override def storeOf(sut: JournaledSut): TaskStore[IO] = sut.store
    override def cancelCountsOf(sut: JournaledSut): Ref[IO, Map[String, Int]] = sut.cancelCounts
    override def runIO[A](sut: JournaledSut, io: IO[A]): A = sut.runtime.run(io)
    override def advanceTime(sut: JournaledSut, dtMs: Long): Unit = sut.runtime.advance(dtMs.millis)

    override def genCommand(state: State): Gen[Command] =
      Gen.frequency(
        10 -> genBaseCommand(state),
        2  -> Gen.oneOf(true, false).map(RestartJournal.apply)
      )

    final case class RestartJournal(clean: Boolean) extends Command:
      override type Result = Set[UnfinishedTask]

      override def run(sut: Sut): Result =
        sut.restart(clean)
        sut.runtime.run(sut.store.unattachedUnfinished.map(_.toSet))

      override def nextState(state: State): State =
        // After a process restart, all live in-memory cancel hooks are gone until re-attached.
        state.copy(attachedIds = Set.empty)

      override def preCondition(state: State): Boolean = true

      override def postCondition(state: State, result: Try[Result]): Prop =
        val expectedUnattached = state.taskState.tasks.valuesIterator
          .filter(_.running)
          .map(t => UnfinishedTask(t.taskId, t.call, t.owner))
          .toSet
        val prop =
          Prop(result.toOption.contains(expectedUnattached)) :|
            s"RestartJournal(clean=$clean) unattachedUnfinished mismatch: got $result expected $expectedUnattached"
        EffectCommands.tagCommand("RestartJournal")(
          Prop.classify(clean, "restart-clean", "restart-crash")(prop)
        )
