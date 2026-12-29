package ironmcp
package eventlog

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import ironmcp.eventlog.EventLogLawsSuite.{LedgerEvent, LedgerState, genLedgerEvent}
import ironmcp.laws.{Coverage, EffectCommands, LawSuite, Laws, TestRuntime}
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll
import org.scalacheck.commands.Commands

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** JVM-only disk-journal law & stateful model-based verification suite for [[FileEventJournal]]. */
class FileEventJournalLawsSuite extends LawSuite:

  import FileEventJournalLawsSuite.*

  // ---------------------------------------------------------------------------
  // 1. Codec-Evolve snapshot-replay equivalence across arbitrary snapshotEvery & restarts
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "FileEventJournal: snapshot-replay equivalence across arbitrary snapshotEvery and clean/crash restart boundaries",
    Coverage.atLeast("snapshot-every-1", 0.10),
    Coverage.atLeast("clean-restart", 0.30),
    Coverage.atLeast("crash-restart", 0.30),
    Coverage.atLeast("multi-segment", 0.30)
  ) {
    val genSession = for
      batches <- Gen.choose(0, 4).flatMap(n => Gen.listOfN(n, Gen.choose(1, 3).flatMap(k => Gen.listOfN(k, genLedgerEvent))))
      clean   <- Gen.oneOf(true, false)
    yield Session(batches, clean)

    val genSnapshotEvery = Gen.frequency(
      2 -> Gen.const(1),
      3 -> Gen.choose(2, 5),
      2 -> Gen.choose(6, 20)
    )

    forAll(genSnapshotEvery, Gen.choose(1, 4).flatMap(n => Gen.listOfN(n, genSession))) { (snapshotEvery, sessions) =>
      val rt = TestRuntime(101L)
      withTempDir { dir =>
        var currentDir = dir
        val allEvents  = sessions.flatMap(_.batches.flatten)
        val expected   = Evolve.replay(Evolve[LedgerState, LedgerEvent].initial, allEvents)

        sessions.foreach { session =>
          val (log, release) = rt.acquire(openLog(currentDir, snapshotEvery, fsync = false))
          session.batches.foreach { batch =>
            rt.run(log.submit((_, _) => (batch, ())).void)
          }
          if session.clean then
            rt.run(release)
          else
            val crashedCopy = copyDirSnapshot(currentDir)
            rt.run(release)
            deleteRecursively(currentDir)
            currentDir = crashedCopy
        }

        val recovered = rt.run(openLog(currentDir, snapshotEvery, fsync = false).use(_.state))
        val anyClean  = sessions.exists(_.clean)
        val anyCrash  = sessions.exists(!_.clean)
        val multi     = sessions.size >= 2

        if currentDir != dir then deleteRecursively(currentDir)

        Prop.classify(snapshotEvery == 1, "snapshot-every-1")(
          Prop.classify(anyClean, "clean-restart")(
            Prop.classify(anyCrash, "crash-restart")(
              Prop.classify(multi, "multi-segment")(
                Prop(recovered == expected) :| s"recovered $recovered != expected $expected (snapshotEvery=$snapshotEvery, sessions=$sessions)"
              )
            )
          )
        )
      }
    }
  }

  // ---------------------------------------------------------------------------
  // 2. Torn-tail recovery & idempotency (truncated JSON & malformed UTF-8)
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "FileEventJournal: torn-tail recovery drops only the incomplete final line, truncates cleanly, and is idempotent across double crash",
    Coverage.atLeast("torn-json", 0.25),
    Coverage.atLeast("torn-utf8", 0.25),
    Coverage.atLeast("empty-valid-prefix", 0.10)
  ) {
    val genPrefix = Gen.frequency(
      2 -> Gen.const(Nil),
      5 -> Gen.choose(1, 6).flatMap(n => Gen.listOfN(n, genLedgerEvent))
    )
    forAll(genPrefix, genTornTail) { (events, torn) =>
      val rt = TestRuntime(202L)
      withTempDir { dir =>
        val (log, release) = rt.acquire(openLog(dir, snapshotEvery = 1000, fsync = false))
        events.foreach(e => rt.run(log.submit((_, _) => (List(e), ())).void))
        val crashedDir = copyDirSnapshot(dir)
        rt.run(release)
        try
          val seg = lastSegment(crashedDir).getOrElse(fail(s"expected segment in $crashedDir"))
          val validSize = Files.size(seg)
          Files.write(seg, torn.bytes, StandardOpenOption.APPEND): Unit

          // First reopen recovers and truncates torn tail, then simulates a second crash (no snapshot)
          val (reopen1, rel1) = rt.acquire(openLog(crashedDir, snapshotEvery = 1000, fsync = false))
          val state1          = rt.run(reopen1.state)
          val sizeAfterTrunc  = Files.size(seg)
          val crashedDir2     = copyDirSnapshot(crashedDir)
          rt.run(rel1)
          try
            // Second reopen without snapshot must yield identical state (idempotent recovery)
            val state2   = rt.run(openLog(crashedDir2, snapshotEvery = 1000, fsync = false).use(_.state))
            val expected = Evolve.replay(Evolve[LedgerState, LedgerEvent].initial, events)

            Prop.classify(torn.kind == "torn-json", "torn-json")(
              Prop.classify(torn.kind == "torn-utf8", "torn-utf8")(
                Prop.classify(events.isEmpty, "empty-valid-prefix")(
                  Prop(state1 == expected) :| s"first recovery $state1 != $expected" &&
                    Prop(state2 == expected) :| s"second recovery $state2 != $expected" &&
                    Prop(sizeAfterTrunc == validSize) :| s"file size after truncate $sizeAfterTrunc != valid $validSize"
                )
              )
            )
          finally deleteRecursively(crashedDir2)
        finally deleteRecursively(crashedDir)
      }
    }
  }

  // ---------------------------------------------------------------------------
  // 3. Fail-closed corruption detection
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "FileEventJournal: fail-closed on non-final line corruption, sequence gaps, and corrupt snapshots",
    Coverage.atLeast("corrupt-non-final-line", 0.15),
    Coverage.atLeast("sequence-gap", 0.15),
    Coverage.atLeast("corrupt-snapshot", 0.15)
  ) {
    val genPrefix = Gen.choose(1, 5).flatMap(n => Gen.listOfN(n, genLedgerEvent))
    val genMode   = Gen.oneOf("corrupt-non-final-line", "sequence-gap", "corrupt-snapshot")
    val genGap    = Gen.choose(2L, 100L)

    forAll(genPrefix, genMode, genGap, genTornTail) { (events, mode, gap, torn) =>
      val rt = TestRuntime(303L)
      withTempDir { dir =>
        mode match
          case "corrupt-non-final-line" =>
            val (log, release) = rt.acquire(openLog(dir, snapshotEvery = 1000, fsync = false))
            events.foreach(e => rt.run(log.submit((_, _) => (List(e), ())).void))
            val crashedDir = copyDirSnapshot(dir)
            rt.run(release)
            try
              val seg   = lastSegment(crashedDir).getOrElse(fail("missing segment"))
              val orig  = Files.readAllBytes(seg)
              val dirty = torn.bytes ++ "\n".getBytes(UTF_8) ++ orig
              Files.write(seg, dirty, StandardOpenOption.TRUNCATE_EXISTING): Unit
              val opened = rt.run(openLog(crashedDir, snapshotEvery = 1000, fsync = false).use(_.state).attempt)
              Laws.tag("corrupt-non-final-line")(
                Prop(opened.left.exists(_.isInstanceOf[IllegalStateException])) :| s"expected IllegalStateException, got $opened"
              )
            finally deleteRecursively(crashedDir)

          case "sequence-gap" =>
            val (log, release) = rt.acquire(openLog(dir, snapshotEvery = 1000, fsync = false))
            events.foreach(e => rt.run(log.submit((_, _) => (List(e), ())).void))
            val crashedDir = copyDirSnapshot(dir)
            rt.run(release)
            try
              val seg       = lastSegment(crashedDir).getOrElse(fail("missing segment"))
              val jumpedSeq = events.size.toLong + gap
              val badEntry  = s"""{"seq":$jumpedSeq,"event":{"Reset":{}}}""" + "\n"
              Files.writeString(seg, badEntry, StandardOpenOption.APPEND): Unit
              val opened = rt.run(openLog(crashedDir, snapshotEvery = 1000, fsync = false).use(_.state).attempt)
              Laws.tag("sequence-gap")(
                Prop(opened.left.exists {
                  case e: IllegalStateException => e.getMessage.contains("follows")
                  case _                        => false
                }) :| s"expected IllegalStateException(follows), got $opened"
              )
            finally deleteRecursively(crashedDir)

          case _ => // "corrupt-snapshot"
            // Clean release guarantees a snapshot file is written (since events is non-empty)
            rt.run(openLog(dir, snapshotEvery = 1000, fsync = false).use(l => events.traverse_(e => l.submit((_, _) => (List(e), ())))))
            val snap = listFiles(dir, "snapshot-", ".json").lastOption.getOrElse(fail("expected snapshot file"))
            Files.write(snap, torn.bytes, StandardOpenOption.TRUNCATE_EXISTING): Unit
            val opened = rt.run(openLog(dir, snapshotEvery = 1000, fsync = false).use(_.state).attempt)
            Laws.tag("corrupt-snapshot")(
              Prop(opened.left.exists(_.isInstanceOf[IllegalStateException])) :| s"expected IllegalStateException on corrupt snapshot, got $opened"
            )
      }
    }
  }

  // ---------------------------------------------------------------------------
  // 4. Disk-backed Stateful Commands model test
  // ---------------------------------------------------------------------------

  checkLaws(
    EffectCommands.laws(
      name = "FileEventJournalCommands",
      cmds = FileEventJournalCommands,
      coverage = List(
        Coverage.hit("Submit"),
        Coverage.hit("SubmitNoOp"),
        Coverage.hit("SubmitThrowing"),
        Coverage.hit("ReadState"),
        Coverage.hit("ReopenClean"),
        Coverage.hit("ReopenCrashTorn")
      ),
      scale = 0.5
    )
  )

  // ---------------------------------------------------------------------------
  // 5. Negative controls (mutation resistance)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "negative control: broken replay that drops the final event fails snapshot-replay equivalence",
    forAll(Gen.nonEmptyListOf(genLedgerEvent)) { es =>
      val full    = Evolve.replay(Evolve[LedgerState, LedgerEvent].initial, es)
      val dropped = Evolve.replay(Evolve[LedgerState, LedgerEvent].initial, es.dropRight(1))
      Prop(full == dropped)
    }
  )

object FileEventJournalLawsSuite:

  final case class Session(batches: List[List[LedgerEvent]], clean: Boolean)

  final case class TornTail(kind: String, bytes: Array[Byte])

  val genTornTail: Gen[TornTail] =
    val validLine = """{"seq":999,"event":{"Put":{"key":"acct-1","delta":42}}}"""
    val tornJson = Gen.choose(1, validLine.length - 1).map { cut =>
      TornTail("torn-json", validLine.take(cut).getBytes(UTF_8))
    }
    val tornUtf8 = Gen.oneOf(
      """{"seq":999,"event":{"Put":{"key":"caf""".getBytes(UTF_8) ++ Array[Byte](0xc3.toByte),
      """{"seq":999,"event":{"Put":{"key":"hi""".getBytes(UTF_8) ++ Array[Byte](0xf0.toByte, 0x9f.toByte),
      Array[Byte]('{', 0xe2.toByte, 0x82.toByte)
    ).map(TornTail("torn-utf8", _))
    Gen.frequency(1 -> tornJson, 1 -> tornUtf8)

  given shrinkSession: Shrink[Session] = Shrink.withLazyList { s =>
    Shrink.shrink(s.batches).to(LazyList).map(bs => s.copy(batches = bs))
  }

  given shrinkTornTail: Shrink[TornTail] = Shrink.shrinkAny

  def openLog(dir: Path, snapshotEvery: Int, fsync: Boolean): Resource[IO, EventLog[IO, LedgerEvent, LedgerState]] =
    FileEventJournal
      .open[IO, LedgerEvent, LedgerState](dir, snapshotEvery = snapshotEvery, fsync = fsync)
      .flatMap(EventLog.journaled[IO, LedgerEvent, LedgerState](_, maxBatch = 4))

  def withTempDir[A](f: Path => A): A =
    val dir = Files.createTempDirectory("iron-mcp-eventlog-laws-")
    try f(dir)
    finally deleteRecursively(dir)

  def copyDirSnapshot(src: Path): Path =
    val dst = Files.createTempDirectory("iron-mcp-eventlog-crash-")
    val s   = Files.list(src)
    try
      s.iterator.asScala.foreach { p =>
        if Files.isRegularFile(p) then
          Files.copy(p, dst.resolve(p.getFileName), StandardCopyOption.REPLACE_EXISTING): Unit
      }
    finally s.close()
    dst

  def deleteRecursively(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try
        stream.iterator.asScala.toList.reverse.foreach(p => Files.deleteIfExists(p): Unit)
      finally stream.close()

  def listFiles(dir: Path, prefix: String, suffix: String): List[Path] =
    val s = Files.list(dir)
    try
      s.iterator.asScala
        .filter { p =>
          val n = p.getFileName.toString
          n.startsWith(prefix) && n.endsWith(suffix)
        }
        .toList
        .sortBy(_.getFileName.toString)
    finally s.close()

  def lastSegment(dir: Path): Option[Path] =
    listFiles(dir, "events-", ".jsonl").lastOption

  // ---------------------------------------------------------------------------
  // Disk-backed Commands SUT + Model
  // ---------------------------------------------------------------------------

  final case class DiskModel(state: LedgerState, snapshotEvery: Int)

  final class DiskSut(
      var dir: Path,
      val snapshotEvery: Int,
      val runtime: TestRuntime,
      var log: EventLog[IO, LedgerEvent, LedgerState],
      var release: IO[Unit]
  ):
    def reopenClean(): LedgerState =
      runtime.run(release)
      val (nextLog, nextRel) = runtime.acquire(openLog(dir, snapshotEvery, fsync = false))
      log = nextLog
      release = nextRel
      runtime.run(log.state)

    def reopenCrashWithTornTail(torn: TornTail): LedgerState =
      val crashedDir = copyDirSnapshot(dir)
      runtime.run(release)
      deleteRecursively(dir)
      dir = crashedDir
      lastSegment(dir).foreach(seg => Files.write(seg, torn.bytes, StandardOpenOption.APPEND): Unit)
      val (nextLog, nextRel) = runtime.acquire(openLog(dir, snapshotEvery, fsync = false))
      log = nextLog
      release = nextRel
      runtime.run(log.state)

    def close(): Unit =
      try runtime.run(release)
      finally deleteRecursively(dir)

  object FileEventJournalCommands extends Commands:
    override type State = DiskModel
    override type Sut   = DiskSut

    override def canCreateNewSut(
        newState: State,
        initSuts: Iterable[State],
        runningSuts: Iterable[Sut]
    ): Boolean = true

    override def initialPreCondition(state: State): Boolean = true

    override def genInitialState: Gen[State] =
      Gen.oneOf(1, 2, 3, 5, 16).map(se => DiskModel(Evolve[LedgerState, LedgerEvent].initial, se))

    override def newSut(state: State): Sut =
      val dir       = Files.createTempDirectory("iron-mcp-eventlog-cmds-")
      val rt        = TestRuntime(505L)
      val (l, rel)  = rt.acquire(openLog(dir, state.snapshotEvery, fsync = false))
      new DiskSut(dir, state.snapshotEvery, rt, l, rel)

    override def destroySut(sut: Sut): Unit = sut.close()

    override def genCommand(state: State): Gen[Command] =
      Gen.frequency(
        5 -> Gen.choose(1, 3).flatMap(n => Gen.listOfN(n, genLedgerEvent)).map(Submit.apply),
        2 -> Gen.const(SubmitNoOp),
        2 -> Gen.const(SubmitThrowing),
        3 -> Gen.const(ReadState),
        2 -> Gen.const(ReopenClean),
        2 -> genTornTail.map(ReopenCrashTorn.apply)
      )

    final case class Submit(events: List[LedgerEvent]) extends Command:
      override type Result = (List[LedgerEvent], LedgerState)
      override def run(sut: Sut): Result =
        sut.runtime.run(sut.log.submit((s, _) => (events, Evolve.replay(s, events))))
      override def nextState(state: State): State =
        state.copy(state = Evolve.replay(state.state, events))
      override def preCondition(state: State): Boolean = events.nonEmpty
      override def postCondition(state: State, result: Try[Result]): Prop =
        val expected = Evolve.replay(state.state, events)
        EffectCommands.tagCommand("Submit")(
          Prop(result.toOption.contains((events, expected))) :| s"expected ($events, $expected), got $result"
        )

    case object SubmitNoOp extends Command:
      override type Result = (List[LedgerEvent], LedgerState)
      override def run(sut: Sut): Result =
        sut.runtime.run(sut.log.submit((s, _) => (Nil, s)))
      override def nextState(state: State): State = state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("SubmitNoOp")(
          Prop(result.toOption.contains((Nil, state.state))) :| s"expected (Nil, ${state.state}), got $result"
        )

    case object SubmitThrowing extends Command:
      override type Result = Either[Throwable, Unit]
      override def run(sut: Sut): Result =
        sut.runtime.run(sut.log.submit[Unit]((_, _) => throw IllegalStateException("rejected")).attempt.map(_.void))
      override def nextState(state: State): State = state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        val ok = result.toOption.exists(_.left.exists(_.getMessage == "rejected"))
        EffectCommands.tagCommand("SubmitThrowing")(Prop(ok) :| s"expected Left(rejected), got $result")

    case object ReadState extends Command:
      override type Result = LedgerState
      override def run(sut: Sut): Result = sut.runtime.run(sut.log.state)
      override def nextState(state: State): State = state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("ReadState")(
          Prop(result.toOption.contains(state.state)) :| s"expected ${state.state}, got $result"
        )

    case object ReopenClean extends Command:
      override type Result = LedgerState
      override def run(sut: Sut): Result = sut.reopenClean()
      override def nextState(state: State): State = state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("ReopenClean")(
          Prop(result.toOption.contains(state.state)) :| s"clean reopen mismatch: expected ${state.state}, got $result"
        )

    final case class ReopenCrashTorn(torn: TornTail) extends Command:
      override type Result = LedgerState
      override def run(sut: Sut): Result = sut.reopenCrashWithTornTail(torn)
      override def nextState(state: State): State = state
      override def preCondition(state: State): Boolean = true
      override def postCondition(state: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("ReopenCrashTorn")(
          Prop(result.toOption.contains(state.state)) :| s"crash+torn reopen mismatch: expected ${state.state}, got $result"
        )
