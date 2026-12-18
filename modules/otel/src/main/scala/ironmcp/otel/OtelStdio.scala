package ironmcp
package otel

import cats.effect.{Async, Clock, Concurrent}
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
      onUnhandled: Option[OnUnhandled[F]] = None
  ): Pipe[F, String, String] =
    Stdio.pipe(new OtelServer(server, telemetry, onUnhandled).handlerFor("pipe"))

  /** Reads and writes the standard streams with OpenTelemetry instrumentation. */
  def serve[F[_]: Async](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      onUnhandled: Option[OnUnhandled[F]] = None
  ): F[Unit] =
    Stdio.serve(new OtelServer(server, telemetry, onUnhandled).handlerFor("pipe"))

  /** Convenience for a main method. */
  def run[F[_]: Async](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      onUnhandled: Option[OnUnhandled[F]] = None
  ): Stream[F, Nothing] =
    Stream.eval(serve(server, telemetry, onUnhandled)).drain
