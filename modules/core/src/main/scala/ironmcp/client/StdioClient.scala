package ironmcp
package client

import cats.effect.{Async, Deferred, Resource}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.{text, Stream}
import fs2.io.file.Path
import fs2.io.process.{ProcessBuilder, Processes}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.numeric.Positive
import ironmcp.protocol.JsonRpcMessage
import ironmcp.server.NotificationSink
import ironmcp.transport.Line

import scala.concurrent.duration.*

/** A server run as a child process, spoken to over its stdin and stdout: how
  * every local host starts an MCP server.
  *
  * The child's stderr is passed through to ours, since that is where a stdio
  * server logs. Closing the resource closes the child's stdin, which a
  * well-behaved server takes as its cue to exit; one that has not exited after
  * `exitGrace` is killed.
  *
  * What the child can make the client hold is bounded by [[StdioClient.Limits]]:
  * a line from the child longer than `maxLineBytes` closes the connection
  * (every pending request fails with [[McpClientError.Closed]]), since its
  * reply can no longer be told apart; and once `maxQueuedLines` lines wait for
  * a child that is not reading its stdin, sending fails at once with
  * [[StdioClient.Backlogged]] rather than waiting, so a caller's timeout or
  * cancellation still works and a notification handler that sends cannot
  * deadlock against a server that has stopped reading.
  *
  * Needs `Async`, to run the process and read its blocking streams.
  */
object StdioClient:

  /** @param maxLineBytes the longest line read from the child, in UTF-8 bytes
    *   without its newline
    * @param maxQueuedLines lines waiting to be written to the child's stdin
    */
  final case class Limits(
      maxLineBytes: Int :| Positive = 4194304,
      maxQueuedLines: Int :| Positive = 1024
  )

  /** The child has not read the last [[Limits.maxQueuedLines]] lines sent to it. */
  final case class Backlogged(maxQueuedLines: Int)
      extends Exception(s"the server has not read the last $maxQueuedLines lines sent to it")

  /** A line from the child was longer than [[Limits.maxLineBytes]]. */
  final case class LineTooLong(maxLineBytes: Int) extends Exception(s"the server sent a line longer than $maxLineBytes bytes")

  def spawn[F[_]](
      command: String,
      args: List[String] = Nil,
      env: Map[String, String] = Map.empty,
      workingDirectory: Option[String] = None,
      onNotification: Option[JsonRpcMessage.Notification => F[Unit]] = None,
      exitGrace: FiniteDuration = 2.seconds,
      limits: Limits = Limits()
  )(using F: Async[F]): Resource[F, ClientTransport[F]] =
    given Processes[F] = Processes.forAsync[F]
    Sigpipe.ignore()
    val builder = workingDirectory.foldLeft(ProcessBuilder(command, args).withExtraEnv(env))((b, dir) => b.withWorkingDirectory(Path(dir)))
    for
      process <- builder.spawn[F]
      lines   <- Resource.eval(Queue.bounded[F, Option[String]](limits.maxQueuedLines))
      _ <- F.background(
             Stream.fromQueueNoneTerminated(lines).map(_ + "\n").through(text.utf8.encode).through(process.stdin).compile.drain
           )
      // Blocking writes rather than fs2.io.stderr: on Scala Native that goes through
      // epoll, which refuses a regular file, so a redirected stderr would stop the
      // pass-through and leave the child to block on a full pipe.
      stderrDone <- F.background(
                      process.stderr.chunks.evalMap(chunk => F.blocking { System.err.write(chunk.toArray); System.err.flush() }).compile.drain
                    )
      stdoutDone <- Resource.eval(Deferred[F, Unit])
      transport <- ClientTransport.lines(
                     process.stdout
                       .through(Line.split(limits.maxLineBytes))
                       .evalMap {
                         case Line.Text(line) => F.pure(line)
                         case Line.Oversized  => F.raiseError[String](LineTooLong(limits.maxLineBytes))
                       }
                       .onFinalize(stdoutDone.complete(()).void),
                     line => lines.tryOffer(Some(line)).flatMap(F.raiseUnless(_)(Backlogged(limits.maxQueuedLines))),
                     onNotification.getOrElse(NotificationSink.discard[F])
                   )
      // Runs before the transport and the process are released: end stdin (the
      // queue may be full of lines for a child that stopped reading), give
      // the server a moment to exit on its own, and let both readers reach the end
      // of their streams. A reader that is cancelled instead destroys the process,
      // which on Scala Native throws once the child has already been reaped.
      _ <- Resource.onFinalize(
             F.timeoutTo(lines.offer(None) >> process.exitValue >> stdoutDone.get >> stderrDone.void, exitGrace, F.unit)
           )
    yield transport
