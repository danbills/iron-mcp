package ironmcp
package otel

import cats.effect.{Clock, Concurrent}
import cats.syntax.all.*
import ironmcp.http.McpHttp
import ironmcp.server.{OnUnhandled, ServerHandler}
import org.http4s.{HttpRoutes, Request, Response}

object OtelHttp:

  def routes[F[_]: {Concurrent, Clock}](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      config: McpHttp.Config = McpHttp.Config(),
      onUnhandled: Option[OnUnhandled[F]] = None
  ): HttpRoutes[F] =
    routesFor(telemetry, config, onUnhandled)(_ => Concurrent[F].pure(Right(server)))

  def routesFor[F[_]: {Concurrent, Clock}](
      telemetry: McpTelemetry[F],
      config: McpHttp.Config = McpHttp.Config(),
      onUnhandled: Option[OnUnhandled[F]] = None
  )(
      serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]]
  ): HttpRoutes[F] =
    McpHttp.routesFor(config) { request =>
      val httpContext = TraceContext.fromHeaders(request.headers)
      serverFor(request).map(_.map(server => new OtelServer(server, telemetry, onUnhandled).handlerFor("http", httpContext)))
    }
