package ironmcp
package transport

import cats.effect.{Deferred, IO}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import io.circe.{Decoder, HCursor}
import io.circe.parser.parse
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import scala.concurrent.duration.*

/** Stdio's bounds on line length, requests in flight and queued output. */
class StdioLimitsSuite extends CatsEffectSuite:

  final case class Args(text: String :| Not[Empty]) derives Decoder, JsonSchemaOf

  private def split(max: Int, input: String, chunk: Int): List[Line] =
    Stream.emits(input.getBytes(UTF_8).toSeq).chunkLimit(chunk).flatMap(Stream.chunk).through(Line.split[fs2.Pure](max)).toList

  test("Line.split cuts on newlines across chunks, drops a \\r before one, and keeps a last line with no newline"):
    List(1, 2, 3, 64).foreach { chunk =>
      assertEquals(
        split(5, "ab\r\ncde\n\nhéllo-\nxyz", chunk),
        List(Line.Text("ab"), Line.Text("cde"), Line.Text(""), Line.Oversized, Line.Text("xyz")),
        s"chunks of $chunk"
      )
    }

  test("Line.split accepts a line of exactly maxBytes, and marks a longer one however it is chunked"):
    List(1, 4, 64).foreach { chunk =>
      assertEquals(split(4, "abcd\nabcdefghij\nok\n", chunk), List(Line.Text("abcd"), Line.Oversized, Line.Text("ok")), s"chunks of $chunk")
      assertEquals(split(4, "ok\nabcdefghij", chunk), List(Line.Text("ok"), Line.Oversized), s"unterminated, chunks of $chunk")
    }
    assertEquals(split(4, "", 1), Nil)
    assertEquals(split(4, "ok\n", 1), List(Line.Text("ok")))

  test("Line.split drops a byte-order mark before the first line only"):
    assertEquals(split(16, "\uFEFFab\n\uFEFFcd\n", 1), List(Line.Text("ab"), Line.Text("\uFEFFcd")))

  test("Line.split holds no more than maxBytes of a line that never ends"):
    val endless = Stream.chunk(Chunk.array(Array.fill(1 << 16)('x'.toByte))).repeat.take(8L << 20) ++ Stream.chunk(Chunk.array("\nok\n".getBytes(UTF_8)))
    assertEquals(endless.through(Line.split[fs2.Pure](1024)).toList, List(Line.Oversized, Line.Text("ok")))

  private val meta = """{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}}"""
  private def call(id: Int, tool: String = "wait") =
    s"""{"jsonrpc":"2.0","id":$id,"method":"tools/call","params":{"name":"$tool","arguments":{"text":"x"},"_meta":$meta}}"""
  private def cancel(id: Int) = s"""{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":$id}}"""
  private def cursor(line: String): HCursor = parse(line).fold(fail(s"not JSON: $line", _), identity).hcursor

  /** A server whose `wait` tool runs until `gate` opens, joined to `Stdio.pipe` through queues. */
  private def piped(limits: Stdio.Limits)(body: (String => IO[Unit], IO[HCursor], Deferred[IO, Unit]) => IO[Unit]): IO[Unit] =
    for
      gate <- Deferred[IO, Unit]
      started = McpServer[IO](
                  Implementation("limits", "0"),
                  tools = Some(ToolSet.of(McpTool[Args]("wait", "Waits for the gate.")(_ => gate.get.as("opened"))))
                )
      in   <- Queue.unbounded[IO, Option[String]]
      out  <- Queue.unbounded[IO, String]
      _ <- Stream
             .fromQueueNoneTerminated(in)
             .through(Stdio.pipe(started, limits))
             .evalMap(out.offer)
             .compile
             .drain
             .background
             .use(_ => body(l => in.offer(Some(l)), out.take.timeout(5.seconds).map(cursor), gate) *> in.offer(None))
    yield ()

  test("a line longer than maxLineBytes is answered with -32600 against a null id, and the next line is still read"):
    piped(Stdio.Limits(maxLineBytes = 512)) { (send, next, gate) =>
      for
        _     <- send(s"""{"jsonrpc":"2.0","id":1,"method":"ping","params":{"pad":"${"x" * 600}"}}""")
        error <- next
        _     <- gate.complete(())
        _     <- send(call(2))
        reply <- next
      yield
        assertEquals(error.downField("error").get[Int]("code"), Right(-32600))
        assertEquals(error.downField("error").downField("data").get[Int]("maxLineBytes"), Right(512))
        assert(error.downField("id").focus.exists(_.isNull), error.value.noSpaces)
        assertEquals(reply.get[Int]("id"), Right(2))
        assert(reply.downField("result").succeeded, reply.value.noSpaces)
    }

  test("pipe counts maxLineBytes in UTF-8 bytes, not characters"):
    val server = McpServer[IO](Implementation("limits", "0"))
    // 200 characters, 400 bytes
    Stream(s"""{"jsonrpc":"2.0","method":"x/y","params":{"pad":"${"é" * 200}"}}""")
      .through(Stdio.pipe(server, Stdio.Limits(maxLineBytes = 300)))
      .compile
      .toList
      .map(lines => assertEquals(lines.map(cursor(_).downField("error").get[Int]("code")), List(Right(-32600))))

  test("beyond maxConcurrentRequests a request is refused with -32025 at once, and a cancel still frees a slot"):
    piped(Stdio.Limits(maxConcurrentRequests = 2)) { (send, next, gate) =>
      for
        _       <- send(call(1)) *> send(call(2)) *> send(call(3))
        refused <- next
        _       <- send(cancel(1))
        // the cancelled request's slot is free again; once the gate opens, 2 and 4 both answer
        _       <- IO.sleep(50.millis) *> send(call(4))
        _       <- IO.sleep(50.millis) *> gate.complete(())
        replies <- next.product(next)
      yield
        assertEquals(refused.get[Int]("id"), Right(3))
        assertEquals(refused.downField("error").get[Int]("code"), Right(-32025))
        assertEquals(refused.downField("error").downField("data").get[Int]("maxConcurrentRequests"), Right(2))
        assertEquals(Set(replies._1, replies._2).flatMap(_.get[Int]("id").toOption), Set(2, 4))
        assert(replies._1.downField("result").succeeded && replies._2.downField("result").succeeded)
    }

  test("a request reusing the id of one in flight is refused with -32600, and the first still answers"):
    piped(Stdio.Limits()) { (send, next, gate) =>
      for
        _       <- send(call(7)) *> send(call(7))
        refused <- next
        _       <- gate.complete(())
        reply   <- next
      yield
        assertEquals(refused.downField("error").get[Int]("code"), Right(-32600))
        assert(refused.downField("id").focus.exists(_.isNull), refused.value.noSpaces)
        assertEquals(refused.downField("error").downField("data").get[Int]("id"), Right(7))
        assertEquals(reply.get[Int]("id"), Right(7))
        assert(reply.downField("result").succeeded, reply.value.noSpaces)
    }

  test("with a queue of one message, every notification and reply still arrives, in order"):
    final case class Steps(steps: Int :| Positive) derives Decoder, JsonSchemaOf
    val countdown = McpTool.reporting[IO, Steps]("countdown", "Reports each step.") { (args, emit) =>
      (1 to (args.steps: Int)).toList.traverse_(i => emit.progress(i.toDouble, None, None)).as("done")
    }
    val server = McpServer[IO](Implementation("limits", "0"), tools = Some(ToolSet.of(countdown)))
    val withToken = meta.dropRight(1) + ""","progressToken":1}"""
    val line = s"""{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"countdown","arguments":{"steps":50},"_meta":$withToken}}"""
    Stream(line)
      .through(Stdio.pipe(server, Stdio.Limits(maxQueuedMessages = 1)))
      .evalTap(_ => IO.sleep(1.milli))
      .compile
      .toList
      .map { lines =>
        val parsed = lines.map(cursor)
        assertEquals(parsed.size, 51)
        assertEquals(parsed.init.flatMap(_.downField("params").get[Double]("progress").toOption), (1 to 50).map(_.toDouble).toList)
        assertEquals(parsed.last.get[Int]("id"), Right(1))
      }
