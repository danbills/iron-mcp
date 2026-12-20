package ironmcp
package otel

import cats.effect.{Async, Clock, Concurrent}
import cats.syntax.flatMap.*
import fs2.{Pipe, Stream}
import ironmcp.server.{OnUnhandled, ServerHandler}
import ironmcp.transport.Stdio

object OtelStdio:

  /** The server as an instrumented stream of lines in, lines out, progress
    * notifications included (see `Stdio.pipe`).
    */
  def pipe[F[_]: {Concurrent, Clock}](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      onUnhandled: Option[OnUnhandled[F]] = None,
      limits: Stdio.Limits = Stdio.Limits()
  ): Pipe[F, String, String] = in =>
    Stream.eval(OtelServer.instrument(server, telemetry, onUnhandled = onUnhandled)).flatMap { otel =>
      in.through(Stdio.pipe(otel.handlerFor("pipe"), limits))
    }

  /** Reads and writes the standard streams with OpenTelemetry instrumentation,
    * within `limits` (see `Stdio.Limits`).
    */
  def serve[F[_]: Async](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      onUnhandled: Option[OnUnhandled[F]] = None,
      limits: Stdio.Limits = Stdio.Limits()
  ): F[Unit] =
    OtelServer.instrument(server, telemetry, onUnhandled = onUnhandled).flatMap { otel =>
      Stdio.serve(otel.handlerFor("pipe"), limits)
    }

  /** Convenience for a main method. */
  def run[F[_]: Async](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      onUnhandled: Option[OnUnhandled[F]] = None,
      limits: Stdio.Limits = Stdio.Limits()
  ): Stream[F, Nothing] =
    Stream.eval(serve(server, telemetry, onUnhandled, limits)).drain
