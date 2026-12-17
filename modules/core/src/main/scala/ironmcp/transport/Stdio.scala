package ironmcp
package transport

import cats.effect.{Async, Concurrent, Deferred, Fiber, Ref, Resource}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.{text, Pipe, Stream}
import fs2.concurrent.Channel
import ironmcp.protocol.{CancelledParams, JsonRpcMessage, Method, RequestId}
import ironmcp.server.{NotificationSink, ServerHandler}

import java.nio.charset.StandardCharsets.UTF_8

/** Newline-delimited JSON-RPC over stdin/stdout — what every local harness
  * (Claude Code, omp, agy) spawns.
  *
  * Diagnostics go to stderr, never stdout: anything on stdout that is not a
  * JSON-RPC message corrupts the stream.
  *
  * Requests run concurrently on their own fibers so long-lived requests (such
  * as event streams) never block stdin. A request's notifications are written
  * as it emits them, before its reply; `notifications/cancelled` cancels the
  * matching in-flight fiber and suppresses its reply.
  *
  * Serving needs `Async`, since reading stdin blocks; [[pipe]], the server as
  * lines in and lines out, needs `Concurrent` to run requests concurrently and
  * merge notifications into the replies.
  */
object Stdio:

  /** Reads and writes the standard streams with plain blocking calls rather
    * than `fs2.io.stdin`/`stdout`: on Scala Native those go through epoll, which
    * refuses a regular file, so `server < requests > replies` would fail.
    */
  def serve[F[_]](server: ServerHandler[F])(using F: Async[F]): F[Unit] =
    fs2.io
      .readInputStream(F.delay(System.in), 8192, closeAfterUse = false)
      .through(text.utf8.decode)
      .through(text.lines)
      .through(pipe(server))
      .evalMap(line => F.blocking { System.out.write((line + "\n").getBytes(UTF_8)); System.out.flush() })
      .compile
      .drain

  /** The server as a stream of lines in, lines out: what [[serve]] runs between
    * stdin and stdout. A client can be joined to it in memory, with no process.
    */
  def pipe[F[_]](server: ServerHandler[F])(using F: Concurrent[F]): Pipe[F, String, String] = in =>
    type Active = Map[RequestId, (AnyRef, Fiber[F, Throwable, Unit])]
    Stream.eval((Channel.unbounded[F, String], Ref.of[F, Active](Map.empty)).tupled).flatMap { (out, active) =>
      val emit: NotificationSink[F] = n => out.send(Wire.encode(n)).void
      val sendReply: Option[JsonRpcMessage] => F[Unit] = _.traverse_(reply => out.send(Wire.encode(reply)).void)

      def startRequest(req: JsonRpcMessage.Request): F[Unit] =
        F.uncancelable { _ =>
          for
            registered <- Deferred[F, Unit]
            token       = new AnyRef
            fiber      <- F.start {
                            (registered.get *>
                              server.handleEmittingRecovering(req, emit).flatMap(sendReply))
                              .guarantee(active.update(_.updatedWith(req.id)(_.filter(_._1 != token))))
                          }
            _          <- active.update(_.updated(req.id, (token, fiber)))
            _          <- registered.complete(()).void
          yield ()
        }

      def handleLine(line: String): F[Unit] =
        Wire.decode(line) match
          case Left(error) =>
            out.send(Wire.errorResponse(error)).void
          case Right(req: JsonRpcMessage.Request) =>
            startRequest(req)
          case Right(JsonRpcMessage.Notification(method, params)) if (method: String) == Method.Cancelled.wire =>
            params
              .flatMap(_.as[CancelledParams].toOption)
              .traverse_(c => active.modify(m => (m - c.requestId, m.get(c.requestId))).flatMap(_.traverse_(_._2.cancel)))
          case Right(other) =>
            server.handleEmittingRecovering(other, emit).flatMap(sendReply)

      // One channel for notifications and replies, written in the order they
      // happen, so a request's progress always comes before its reply.
      val requests = in
        .filter(_.trim.nonEmpty)
        .evalMap(handleLine)
        .onFinalizeCase {
          case Resource.ExitCase.Succeeded =>
            active.get.flatMap(_.values.toList.traverse_(_._2.join.void)) *> out.close.void
          case _ =>
            active.get.flatMap(_.values.toList.traverse_(_._2.cancel)) *> out.close.void
        }
      out.stream.concurrently(requests)
    }

  /** Convenience for a main method. */
  def run[F[_]: Async](server: ServerHandler[F]): Stream[F, Nothing] = Stream.eval(serve(server)).drain
