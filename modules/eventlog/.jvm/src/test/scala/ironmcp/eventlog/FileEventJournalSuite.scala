package ironmcp
package eventlog

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.Codec
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path, StandardOpenOption}
import scala.jdk.CollectionConverters.*

/** A list of notes, kept on disk: events and snapshots, state in memory. */
final case class Noted(text: String) derives Codec.AsObject

object Noted:
  given Evolve[List[String], Noted] with
    def initial: List[String]                                 = Nil
    def apply(state: List[String], event: Noted): List[String] = state :+ event.text

class FileEventJournalSuite extends CatsEffectSuite:

  private def tempDir = IO.blocking(Files.createTempDirectory("iron-mcp-eventlog"))

  private def log(dir: Path, snapshotEvery: Int = 4096): Resource[IO, EventLog[IO, Noted, List[String]]] =
    FileEventJournal.open[IO, Noted, List[String]](dir, snapshotEvery).flatMap(EventLog.journaled[IO, Noted, List[String]](_))

  private def note(text: String): (List[String], Long) => (List[Noted], Unit) = (_, _) => (List(Noted(text)), ())

  private def files(dir: Path): List[String] =
    val s = Files.list(dir)
    try s.iterator.asScala.map(_.getFileName.toString).toList.sorted
    finally s.close()

  test("the state survives a clean restart and a crash (no final snapshot)") {
    for
      dir     <- tempDir
      _       <- log(dir).use(l => l.submit(note("a")) *> l.submit(note("b")))
      crashed <- log(dir).allocated.map(_._1)
      _       <- crashed.submit(note("c"))
      state   <- log(dir).use(_.state)
    yield assertEquals(state, List("a", "b", "c"))
  }

  test("snapshots cover the events before them, and the files they cover go") {
    for
      dir   <- tempDir
      _     <- log(dir, snapshotEvery = 2).use(l => List("a", "b", "c", "d", "e").traverse_(t => l.submit(note(t))))
      names  = files(dir)
      state <- log(dir).use(_.state)
    yield
      assertEquals(state, List("a", "b", "c", "d", "e"))
      assertEquals(names.count(_.startsWith("snapshot")), 1, names)
      assert(names.forall(!_.endsWith(".tmp")), names)
  }

  test("a last line cut short by a crash is dropped; damage anywhere else fails the open") {
    for
      dir     <- tempDir
      crashed <- log(dir).allocated.map(_._1)
      _       <- crashed.submit(note("kept"))
      segment  = dir.resolve(files(dir).filter(_.startsWith("events")).last)
      _       <- IO.blocking(Files.writeString(segment, """{"seq":2,"ev""", StandardOpenOption.APPEND))
      kept    <- log(dir).use(_.state)
      _       <- IO.blocking(Files.writeString(segment, "garbage\n" + Files.readString(segment)))
      broken  <- log(dir).use_.attempt
    yield
      assertEquals(kept, List("kept"))
      assert(broken.left.exists(_.getMessage.contains("unreadable")), broken)
  }

  test("an event out of sequence fails the open") {
    for
      dir    <- tempDir
      _      <- IO.blocking(Files.writeString(dir.resolve("events-00000000000000000001.jsonl"), """{"seq":5,"event":{"text":"x"}}""" + "\n"))
      broken <- log(dir).use_.attempt
    yield assert(broken.left.exists(_.getMessage.contains("event 5 follows 0")), broken)
  }

  test("the journal is readable by its owner only") {
    for
      dir   <- tempDir
      sub    = dir.resolve("log")
      _     <- log(sub).use(_.submit(note("secret")))
      perms <- IO.blocking(files(sub).map(f => PosixFilePermissions.toString(Files.getPosixFilePermissions(sub.resolve(f)))))
      dperm <- IO.blocking(PosixFilePermissions.toString(Files.getPosixFilePermissions(sub)))
    yield
      assert(perms.nonEmpty && perms.forall(_ == "rw-------"), perms)
      assertEquals(dperm, "rwx------")
  }

  test("a torn multi-byte UTF-8 last line is dropped instead of failing the open") {
    for
      dir     <- tempDir
      crashed <- log(dir).allocated.map(_._1)
      _       <- crashed.submit(note("kept"))
      segment  = dir.resolve(files(dir).filter(_.startsWith("events")).lastOption.getOrElse(fail("missing segment")))
      // Truncate a 2-byte UTF-8 character ('é' = 0xC3 0xA9) and a 4-byte character (0xF0 0x9F 0x98 0x80) at EOF
      tornUtf8 = """{"seq":2,"event":{"text":"caf""".getBytes(UTF_8) ++ Array[Byte](0xc3.toByte)
      _       <- IO.blocking(Files.write(segment, tornUtf8, StandardOpenOption.APPEND))
      kept    <- log(dir).use(_.state)
      // Malformed UTF-8 in a non-final line still fails the open
      _       <- IO.blocking(Files.write(segment, tornUtf8 ++ "\n".getBytes(UTF_8) ++ """{"seq":2,"event":{"text":"after"}}""".getBytes(UTF_8)))
      broken  <- log(dir).use_.attempt
    yield
      assertEquals(kept, List("kept"))
      assert(broken.left.exists(_.getMessage.contains("unreadable")), broken)
  }

  test("double-crash recovery truncates a torn trailing line so a second reopen without snapshot succeeds") {
    for
      dir         <- tempDir
      crashed1    <- log(dir).allocated.map(_._1)
      _           <- crashed1.submit(note("kept"))
      segment      = dir.resolve(files(dir).filter(_.startsWith("events")).lastOption.getOrElse(fail("missing segment")))
      validSize   <- IO.blocking(Files.size(segment))
      tornBytes    = """{"seq":2,"event":{"text":"partial""".getBytes(UTF_8) ++ Array[Byte](0xf0.toByte, 0x9f.toByte)
      _           <- IO.blocking(Files.write(segment, tornBytes, StandardOpenOption.APPEND))
      // First reopen drops and truncates the torn tail, then crashes before any snapshot is written
      reopen1     <- log(dir).allocated.map(_._1)
      afterFirst  <- reopen1.state
      sizeAfter   <- IO.blocking(Files.size(segment))
      // Second reopen reads the older segment cleanly without any snapshot
      afterSecond <- log(dir).use(_.state)
      // Also verify a segment whose very first line is torn truncates to 0 bytes (even when startSegment writes a different file)
      dir2        <- tempDir
      seg2         = dir2.resolve("events-00000000000000000002.jsonl")
      _           <- IO.blocking(Files.write(seg2, Array[Byte]('{', 0xc3.toByte)))
      _           <- log(dir2).allocated
      emptySize   <- IO.blocking(Files.size(seg2))
      emptySecond <- log(dir2).use(_.state)
    yield
      assertEquals(afterFirst, List("kept"))
      assertEquals(sizeAfter, validSize)
      assertEquals(afterSecond, List("kept"))
      assertEquals(emptySize, 0L)
      assertEquals(emptySecond, Nil)
  }

  test("release after a journal failure does not attempt a snapshot") {
    for
      dir          <- tempDir
      allocated    <- log(dir, snapshotEvery = 2).allocated
      (l, release)  = allocated
      _            <- l.submit(note("a"))
      // Block snapshot-00000000000000000002.json.tmp with a directory so the snapshot on event 2 fails
      blocker       = dir.resolve("snapshot-00000000000000000002.json.tmp")
      _            <- IO.blocking(Files.createDirectory(blocker))
      failed       <- l.submit(note("b")).attempt
      // Remove the blocker before release: a snapshot would succeed if the release hook attempted one
      _            <- IO.blocking(Files.delete(blocker))
      _            <- release
      snaps         = files(dir).filter(_.startsWith("snapshot-"))
    yield
      assert(failed.left.exists(_.isInstanceOf[JournalFailed]), failed)
      assertEquals(snaps, Nil)
  }
