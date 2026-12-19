package ironmcp
package transport

import cats.effect.{Async, Concurrent, Deferred, Fiber, Ref, Resource}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.{Pipe, Stream}
import fs2.concurrent.Channel
import io.circe.Json
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.numeric.Positive
import ironmcp.protocol.{CancelledParams, ErrorCode, JsonRpcError, JsonRpcMessage, Method, RequestId}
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
  *
  * Both are bounded by [[Stdio.Limits]], so a peer cannot exhaust memory: a
  * line longer than `maxLineBytes` is discarded as it arrives and answered
  * with `-32600`; a request beyond `maxConcurrentRequests` in flight is
  * answered at once with `-32025` (resource exhausted) rather than queued, so
  * `notifications/cancelled` is always read; a request whose id is already in
  * flight is refused with `-32600` against a null id; and at most `maxQueuedMessages` replies and
  * notifications wait for stdout, after which requests wait to write and
  * stdin is no longer read.
  */
object Stdio:

  /** Bounds on what one peer can make the transport hold.
    *
    * @param maxLineBytes the longest line read, in UTF-8 bytes without its
    *   newline; the default matches `McpHttp`'s 4 MiB body cap
    * @param maxConcurrentRequests requests running at once; more are refused
    *   with `-32025` until one finishes (an open event stream counts until it
    *   ends)
    * @param maxQueuedMessages replies and notifications waiting to be written
    */
  final case class Limits(
      maxLineBytes: Int :| Positive = 4194304,
      maxConcurrentRequests: Int :| Positive = 64,
      maxQueuedMessages: Int :| Positive = 1024
  )

  /** Reads and writes the standard streams with plain blocking calls rather
    * than `fs2.io.stdin`/`stdout`: on Scala Native those go through epoll, which
    * refuses a regular file, so `server < requests > replies` would fail.
    */
  def serve[F[_]](server: ServerHandler[F], limits: Limits = Limits())(using F: Async[F]): F[Unit] =
    fs2.io
      .readInputStream(F.delay(System.in), 8192, closeAfterUse = false)
      .through(Line.split(limits.maxLineBytes))
      .through(framed(server, limits))
      .evalMap(line => F.blocking { System.out.write((line + "\n").getBytes(UTF_8)); System.out.flush() })
      .compile
      .drain

  /** The server as a stream of lines in, lines out: what [[serve]] runs between
    * stdin and stdout. A client can be joined to it in memory, with no process.
    */
  def pipe[F[_]](server: ServerHandler[F], limits: Limits = Limits())(using F: Concurrent[F]): Pipe[F, String, String] =
    _.map(line => if line.getBytes(UTF_8).length > limits.maxLineBytes then Line.Oversized else Line.Text(line))
      .through(framed(server, limits))

  private def framed[F[_]](server: ServerHandler[F], limits: Limits)(using F: Concurrent[F]): Pipe[F, Line, String] = in =>
    type Active = Map[RequestId, (AnyRef, Fiber[F, Throwable, Unit])]
    Stream.eval((Channel.bounded[F, String](limits.maxQueuedMessages), Ref.of[F, Active](Map.empty)).tupled).flatMap { (out, active) =>
      val emit: NotificationSink[F] = n => out.send(Wire.encode(n)).void
      val sendReply: Option[JsonRpcMessage] => F[Unit] = _.traverse_(reply => out.send(Wire.encode(reply)).void)
      def refuse(id: Option[RequestId], code: ErrorCode, message: String, data: (String, Json)): F[Unit] =
        out.send(Wire.encode(JsonRpcMessage.Failure(id, JsonRpcError(code, Wire.nonEmpty(message), Some(Json.obj(data)))))).void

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

      // Only this reader adds to `active`, one line at a time, so the count
      // checked here can only fall before the request is registered.
      def admit(req: JsonRpcMessage.Request): F[Unit] =
        active.get.flatMap { running =>
          if running.contains(req.id) then
            // Against a null id: with the request's own, the client would take
            // the refusal as the reply to the request already running.
            refuse(None, ErrorCode.InvalidRequest, "a request with this id is already in flight", "id" -> io.circe.Encoder[RequestId].apply(req.id))
          else if running.size >= limits.maxConcurrentRequests then
            refuse(
              Some(req.id),
              ErrorCode.ResourceExhausted,
              s"too many requests in flight (at most ${limits.maxConcurrentRequests})",
              "maxConcurrentRequests" -> Json.fromInt(limits.maxConcurrentRequests)
            )
          else startRequest(req)
        }

      def handleLine(line: String): F[Unit] =
        Wire.decode(line) match
          case Left(error) =>
            out.send(Wire.errorResponse(error)).void
          case Right(req: JsonRpcMessage.Request) =>
            admit(req)
          case Right(JsonRpcMessage.Notification(method, params)) if (method: String) == Method.Cancelled.wire =>
            params
              .flatMap(_.as[CancelledParams].toOption)
              .traverse_(c => active.modify(m => (m - c.requestId, m.get(c.requestId))).flatMap(_.traverse_(_._2.cancel)))
          case Right(other) =>
            server.handleEmittingRecovering(other, emit).flatMap(sendReply)

      // One channel for notifications and replies, written in the order they
      // happen, so a request's progress always comes before its reply.
      val requests = in
        .evalMap {
          case Line.Text(line) if line.trim.nonEmpty => handleLine(line)
          case Line.Text(_)                          => F.unit
          case Line.Oversized =>
            refuse(
              None,
              ErrorCode.InvalidRequest,
              s"line longer than ${limits.maxLineBytes} bytes",
              "maxLineBytes" -> Json.fromInt(limits.maxLineBytes)
            )
        }
        .onFinalizeCase {
          case Resource.ExitCase.Succeeded =>
            active.get.flatMap(_.values.toList.traverse_(_._2.join.void)) *> out.close.void
          case _ =>
            active.get.flatMap(_.values.toList.traverse_(_._2.cancel)) *> out.close.void
        }
      out.stream.concurrently(requests)
    }

  /** Convenience for a main method. */
  def run[F[_]: Async](server: ServerHandler[F], limits: Limits = Limits()): Stream[F, Nothing] = Stream.eval(serve(server, limits)).drain
