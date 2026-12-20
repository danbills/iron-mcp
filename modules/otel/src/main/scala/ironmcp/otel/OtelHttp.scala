package ironmcp
package otel

import cats.data.{Kleisli, OptionT}
import cats.effect.{Clock, Concurrent, MonadCancelThrow}
import cats.syntax.all.*
import io.circe.Json
import ironmcp.http.McpHttp
import ironmcp.server.{OnUnhandled, ServerHandler}
import org.http4s.{HttpRoutes, Request, Response}
import org.typelevel.otel4s.{Attribute, AttributeKey}
import org.typelevel.otel4s.trace.{SpanKind, StatusCode, Tracer}

object OtelHttp:

  def routes[F[_]: {Concurrent, Clock}](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      config: McpHttp.Config = McpHttp.Config(),
      onUnhandled: Option[OnUnhandled[F]] = None
  ): HttpRoutes[F] =
    routesFor(telemetry, config, onUnhandled)(_ => Concurrent[F].pure(Right(server)))

  /** Like [[routes]], with an effectful per-request `Mcp-Param-*` header lookup. */
  def routes[F[_]: {Concurrent, Clock}](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      config: McpHttp.Config,
      paramHeadersF: (String, Option[Json]) => F[Map[String, String]]
  ): HttpRoutes[F] =
    routes(server, telemetry, config, paramHeadersF, None)

  /** Like [[routes]], with an effectful per-request `Mcp-Param-*` header lookup and `onUnhandled` hook. */
  def routes[F[_]: {Concurrent, Clock}](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      config: McpHttp.Config,
      paramHeadersF: (String, Option[Json]) => F[Map[String, String]],
      onUnhandled: Option[OnUnhandled[F]]
  ): HttpRoutes[F] =
    routesFor(telemetry, config, paramHeadersF, onUnhandled)(_ => Concurrent[F].pure(Right(server)))

  def routesFor[F[_]: {Concurrent, Clock}](
      telemetry: McpTelemetry[F],
      config: McpHttp.Config = McpHttp.Config(),
      onUnhandled: Option[OnUnhandled[F]] = None
  )(
      serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]]
  ): HttpRoutes[F] =
    routesForImpl(telemetry, config, None, onUnhandled)(serverFor)

  /** Like [[routesFor]], with an effectful per-request `Mcp-Param-*` header lookup. */
  def routesFor[F[_]: {Concurrent, Clock}](
      telemetry: McpTelemetry[F],
      config: McpHttp.Config,
      paramHeadersF: (String, Option[Json]) => F[Map[String, String]]
  )(
      serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]]
  ): HttpRoutes[F] =
    routesFor(telemetry, config, paramHeadersF, None)(serverFor)

  /** Like [[routesFor]], with an effectful per-request `Mcp-Param-*` header lookup and `onUnhandled` hook. */
  def routesFor[F[_]: {Concurrent, Clock}](
      telemetry: McpTelemetry[F],
      config: McpHttp.Config,
      paramHeadersF: (String, Option[Json]) => F[Map[String, String]],
      onUnhandled: Option[OnUnhandled[F]]
  )(
      serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]]
  ): HttpRoutes[F] =
    routesForImpl(telemetry, config, Some(paramHeadersF), onUnhandled)(serverFor)

  private def routesForImpl[F[_]: {Concurrent, Clock}](
      telemetry: McpTelemetry[F],
      config: McpHttp.Config,
      paramHeadersF: Option[(String, Option[Json]) => F[Map[String, String]]],
      onUnhandled: Option[OnUnhandled[F]]
  )(
      serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]]
  ): HttpRoutes[F] =
    val build: Request[F] => F[Either[Response[F], ServerHandler[F]]] = { request =>
      val httpContext = TraceContext.fromHeaders(request.headers)
      serverFor(request).map(_.map(server => new OtelServer(server, telemetry, onUnhandled).handlerFor("http", httpContext)))
    }
    paramHeadersF match
      case Some(lookup) => McpHttp.routesFor(config, lookup)(build)
      case None         => McpHttp.routesFor(config)(build)

  /** Wraps `routes` in an HTTP `SpanKind.Server` span parented from W3C
    * `traceparent`/`tracestate` headers (if present), keeping the span active
    * while `routes` runs so span events recorded before handler dispatch — such
    * as `OtelAuth.audit` decisions on early `401`/`403`/`503` responses — are
    * attached to a real span.
    */
  def traceRequests[F[_]: MonadCancelThrow](tracer: Tracer[F])(routes: HttpRoutes[F]): HttpRoutes[F] =
    Kleisli { (req: Request[F]) =>
      OptionT {
        val base = tracer
          .spanBuilder(s"HTTP ${req.method.name}")
          .withSpanKind(SpanKind.Server)
          .addAttribute(Attribute(AttributeKey.string("http.request.method"), req.method.name))
          .addAttribute(Attribute(AttributeKey.string("url.path"), req.uri.path.renderString))
        val parented = TraceContext.fromHeaders(req.headers).fold(base.root)(base.withParent)
        parented.build.use { span =>
          routes
            .run(req)
            .value
            .flatTap {
              case Some(resp) =>
                val statusAttr = span.addAttribute(Attribute(AttributeKey.long("http.response.status_code"), resp.status.code.toLong))
                val setStatus =
                  if resp.status.code >= 500 then span.setStatus(StatusCode.Error, resp.status.reason)
                  else MonadCancelThrow[F].unit
                statusAttr *> setStatus
              case None => MonadCancelThrow[F].unit
            }
            .onError { case err =>
              span.recordException(err) *> span.setStatus(StatusCode.Error, Option(err.getMessage).getOrElse(err.getClass.getSimpleName))
            }
        }
      }
    }
