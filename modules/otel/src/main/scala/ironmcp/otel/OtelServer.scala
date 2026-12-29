package ironmcp
package otel

import cats.ApplicativeThrow
import cats.effect.{Clock, MonadCancelThrow}
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*
import ironmcp.server.{McpException, McpServer, NotificationSink, OnUnhandled, ServerHandler, ToolProvider}
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.trace.{SpanBuilder, SpanContext, SpanKind, StatusCode}

final class OtelServer[F[_]](
    val underlying: ServerHandler[F],
    val telemetry: McpTelemetry[F],
    val onUnhandled: Option[OnUnhandled[F]] = None
)(using F: MonadCancelThrow[F], clock: Clock[F]):

  private val hook: OnUnhandled[F] =
    onUnhandled
      .orElse(underlying match
        case mcp: McpServer[F] => mcp.onUnhandled
        case _                 => None
      )
      .getOrElse(OnUnhandled.noop[F])

  def handle(
      message: JsonRpcMessage,
      transport: String = "unknown",
      httpContext: Option[SpanContext] = None,
      emit: NotificationSink[F] = (_: JsonRpcMessage.Notification) => F.unit
  ): F[Option[JsonRpcMessage]] =
    process(message, transport, httpContext, recovering = false, emit)

  def handleRecovering(
      message: JsonRpcMessage,
      transport: String = "unknown",
      httpContext: Option[SpanContext] = None,
      emit: NotificationSink[F] = (_: JsonRpcMessage.Notification) => F.unit
  ): F[Option[JsonRpcMessage]] =
    process(message, transport, httpContext, recovering = true, emit)

  /** This server as a [[ServerHandler]] for one transport, so the core
    * transports (`Stdio.pipe`, `McpHttp.answer`) can serve it, progress
    * notifications included.
    */
  def handlerFor(transport: String, httpContext: Option[SpanContext] = None): ServerHandler[F] =
    val self = this
    new ServerHandler[F]:
      def handle(message: JsonRpcMessage): F[Option[JsonRpcMessage]] = self.handle(message, transport, httpContext)
      def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[F]): F[Option[JsonRpcMessage]] =
        self.handleRecovering(message, transport, httpContext)
      override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[F]): F[Option[JsonRpcMessage]] =
        self.handle(message, transport, httpContext, emit)
      override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[F])(using
          ApplicativeThrow[F]
      ): F[Option[JsonRpcMessage]] =
        self.handleRecovering(message, transport, httpContext, emit)

  private def process(
      message: JsonRpcMessage,
      transport: String,
      httpContext: Option[SpanContext],
      recovering: Boolean,
      emit: NotificationSink[F]
  ): F[Option[JsonRpcMessage]] =
    message match
      case req @ JsonRpcMessage.Request(id, method, params) =>
        traceRequest(req, id, method, params, transport, httpContext, recovering, emit)
      case other =>
        if recovering then
          onUnhandled match
            case Some(custom) => OnUnhandled.recover(other, custom)(underlying.handleEmitting(other, emit))
            case None         => underlying.handleEmittingRecovering(other, emit)
        else underlying.handleEmitting(other, emit)

  private def requestIdString(id: RequestId): String = id match
    case RequestId.Num(v)  => v.toString
    case RequestId.Text(v) => v: String

  private def traceRequest(
      req: JsonRpcMessage.Request,
      id: RequestId,
      method: NonEmptyString,
      params: Option[Json],
      transport: String,
      httpContext: Option[SpanContext],
      recovering: Boolean,
      emit: NotificationSink[F]
  ): F[Option[JsonRpcMessage]] =
    val methodStr = method: String
    val targetOpt = McpSemantics.extractTarget(methodStr, params)

    val spanName = targetOpt.fold(methodStr)(t => s"$methodStr $t")
    val metaCtx  = TraceContext.fromMeta(params)
    val stitched = TraceContext.stitch(metaCtx, httpContext)

    val baseBuilder: SpanBuilder[F] = telemetry.tracer.spanBuilder(spanName).withSpanKind(SpanKind.Server)
    val parented: SpanBuilder[F]    = stitched.parent.fold(baseBuilder.root)(baseBuilder.withParent)
    val linked: SpanBuilder[F]      = stitched.links.foldLeft(parented)((b, l) => b.addLink(l))

    val version = params
      .flatMap(_.hcursor.downField("_meta").get[String](ReservedMeta.ProtocolVersion).toOption)
      .getOrElse(LatestProtocolVersion: String)

    val sessionOpt = params.flatMap(_.hcursor.downField("_meta").get[String]("sessionId").toOption)

    val spanAttrs = List(
      Attribute(McpSemantics.Attributes.MethodName, methodStr),
      Attribute(McpSemantics.Attributes.RequestId, requestIdString(id)),
      Attribute(McpSemantics.Attributes.NetworkTransport, transport),
      Attribute(McpSemantics.Attributes.ProtocolVersion, version)
    ) ++ sessionOpt.map(s => Attribute(McpSemantics.Attributes.SessionId, s)) ++
      (methodStr match
        case "tools/call" =>
          targetOpt.toList.flatMap(t =>
            List(
              Attribute(McpSemantics.Attributes.GenAiToolName, t),
              Attribute(McpSemantics.Attributes.GenAiOperationName, "execute_tool")
            )
          )
        case "resources/read" =>
          targetOpt.toList.map(u => Attribute(McpSemantics.Attributes.ResourceUri, u))
        case "prompts/get" =>
          targetOpt.toList.map(p => Attribute(McpSemantics.Attributes.GenAiPromptName, p))
        case _ => Nil
      )

    val safeToolName = targetOpt
      .filter(t => telemetry.knownTools.isEmpty || telemetry.knownTools.contains(t))
      .getOrElse("unknown")

    // Every distinct value here is a new time series held in memory, so nothing
    // a client can make up goes in. A refused request may name any method or tool.
    def metricAttrs(refused: Boolean) = List(
      Attribute(McpSemantics.Attributes.MethodName, if refused then OtelServer.knownMethod(methodStr) else methodStr),
      Attribute(McpSemantics.Attributes.NetworkTransport, transport),
      Attribute(McpSemantics.Attributes.ProtocolVersion, OtelServer.knownProtocolVersion(version))
    ) ++ (methodStr match
      case "tools/call" =>
        targetOpt.toList.flatMap(_ =>
          List(
            Attribute(McpSemantics.Attributes.GenAiToolName, if refused && telemetry.knownTools.isEmpty then "unknown" else safeToolName),
            Attribute(McpSemantics.Attributes.GenAiOperationName, "execute_tool")
          )
        )
      case _ => Nil
    )

    val configuredBuilder = linked.addAttributes(spanAttrs)

    configuredBuilder.build.use { span =>
      for
        start <- Clock[F].monotonic
        // The plain handler even when recovering, so an exception reaches the
        // span before it becomes a reply. An McpException is the handler's
        // chosen answer: recovering, it is that reply, as the server would send.
        callResult <- underlying.handleEmitting(req, emit).attempt.map {
                        case Left(error @ McpException(_)) if recovering => Right(OnUnhandled.reply(req, error))
                        case other                                       => other
                      }
        end   <- Clock[F].monotonic
        durationSec = (end - start).toNanos.toDouble / 1e9
        reply <- callResult match
                   case Left(ex) =>
                     val exName          = ex.getClass.getName
                     val refusedToolName = if telemetry.knownTools.isEmpty then "unknown" else safeToolName
                     val recordToolError =
                       if methodStr == "tools/call" then
                         span.addAttribute(Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.ToolError.wire)) >>
                           telemetry.metrics.toolCalls.inc(
                             Seq(
                               Attribute(McpSemantics.Attributes.ToolName, refusedToolName),
                               Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.ToolError.wire)
                             )
                           )
                       else F.unit

                     for
                       _ <- span.recordException(ex)
                       _ <- span.setStatus(StatusCode.Error, ex.getMessage)
                       _ <- span.addAttribute(Attribute(McpSemantics.Attributes.ErrorType, exName))
                       _ <- recordToolError
                       _ <- telemetry.metrics.serverOperationDuration.record(
                              durationSec,
                              metricAttrs(refused = true) :+ Attribute(McpSemantics.Attributes.ErrorType, exName)
                            )
                       res <- if recovering then OnUnhandled.recover(req, hook)(F.raiseError(ex)) else F.raiseError(ex)
                     yield res

                   case Right(Some(JsonRpcMessage.Failure(reqId, rpcError))) =>
                     val codeStr = rpcError.code.code.toString
                     val recordProtocol =
                       if methodStr == "tools/call" then
                         span.addAttribute(Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.Protocol.wire)) >>
                           telemetry.metrics.toolCalls.inc(
                             Seq(
                               Attribute(McpSemantics.Attributes.ToolName, "unknown"),
                               Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.Protocol.wire)
                             )
                           )
                       else F.unit

                     for
                       _ <- span.setStatus(StatusCode.Error, s"JSON-RPC error $codeStr: ${rpcError.message: String}")
                       _ <- span.addAttribute(Attribute(McpSemantics.Attributes.ErrorType, codeStr))
                       _ <- recordProtocol
                       _ <- telemetry.metrics.serverOperationDuration.record(
                              durationSec,
                              metricAttrs(refused = true) :+ Attribute(McpSemantics.Attributes.ErrorType, codeStr)
                            )
                     yield Some(JsonRpcMessage.Failure(reqId, rpcError))

                   case Right(Some(JsonRpcMessage.Success(reqId, resultJson))) =>
                     for
                       _ <- inspectSuccess(methodStr, targetOpt, resultJson, span)
                       _ <- telemetry.metrics.serverOperationDuration.record(durationSec, metricAttrs(refused = false))
                     yield Some(JsonRpcMessage.Success(reqId, resultJson))

                   case Right(other) =>
                     for
                       _ <- span.setStatus(StatusCode.Ok)
                       _ <- telemetry.metrics.serverOperationDuration.record(durationSec, metricAttrs(refused = false))
                     yield other
      yield reply
    }

  private def inspectSuccess(
      method: String,
      targetOpt: Option[String],
      resultJson: Json,
      span: org.typelevel.otel4s.trace.Span[F]
  ): F[Unit] =
    if method == "tools/call" then
      val isError = resultJson.hcursor.get[Boolean]("isError").getOrElse(false)
      val safeToolName = targetOpt
        .filter(t => telemetry.knownTools.isEmpty || telemetry.knownTools.contains(t))
        .getOrElse("unknown")

      if isError then
        for
          _ <- span.addAttribute(Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.ToolError.wire))
          _ <- span.addAttribute(Attribute(McpSemantics.Attributes.ErrorType, "tool_error"))
          _ <- span.setStatus(StatusCode.Error, "tool error")
          _ <- telemetry.metrics.toolCalls.inc(
                 Seq(
                   Attribute(McpSemantics.Attributes.ToolName, safeToolName),
                   Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.ToolError.wire)
                 )
               )
        yield ()
      else if resultJson.hcursor.get[String]("resultType").toOption.contains("input_required") then
        for
          _ <- span.addAttribute(Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.Ok.wire))
          _ <- span.setStatus(StatusCode.Ok)
          _ <- telemetry.metrics.toolCalls.inc(
                 Seq(
                   Attribute(McpSemantics.Attributes.ToolName, safeToolName),
                   Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.Ok.wire)
                 )
               )
        yield ()
      else
        resultJson.as[CallToolResult].toOption match
          case Some(callResult) =>
            val isDud  = targetOpt.exists(t => telemetry.dudDetector.isDud(t, callResult))
            val rung   = if isDud then ErrorRung.DudSuspect else ErrorRung.Ok
            val tokens = CostHistogram.toolResultTokens(callResult)
            for
              _ <- span.addAttribute(Attribute(McpSemantics.Attributes.ErrorRung, rung.wire))
              _ <- span.setStatus(StatusCode.Ok)
              _ <- telemetry.metrics.toolCalls.inc(
                     Seq(
                       Attribute(McpSemantics.Attributes.ToolName, safeToolName),
                       Attribute(McpSemantics.Attributes.ErrorRung, rung.wire)
                     )
                   )
              _ <- telemetry.metrics.toolResultTokens.record(
                     tokens,
                     Seq(Attribute(McpSemantics.Attributes.ToolName, safeToolName))
                   )
            yield ()
          case None =>
            for
              _ <- span.addAttribute(Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.Ok.wire))
              _ <- span.setStatus(StatusCode.Ok)
              _ <- telemetry.metrics.toolCalls.inc(
                     Seq(
                       Attribute(McpSemantics.Attributes.ToolName, safeToolName),
                       Attribute(McpSemantics.Attributes.ErrorRung, ErrorRung.Ok.wire)
                     )
                   )
            yield ()
    else if method == "tools/list" then
      for
        _ <- span.setStatus(StatusCode.Ok)
        _ <- resultJson.as[ListToolsResult].toOption.traverse_ { listResult =>
               val tokens = CostHistogram.toolsListTokens(listResult)
               telemetry.metrics.toolsListTokens.record(tokens)
             }
      yield ()
    else span.setStatus(StatusCode.Ok)

object OtelServer:

  val extensionMethods: Set[String] = Set(
    "tasks/get", "tasks/cancel", "tasks/update",
    "events/list", "events/poll", "events/stream", "events/subscribe", "events/unsubscribe",
    "skills/list", "skills/get", "resources/directory/read"
  )

  /** `method` if the spec or an extension defines it, else `_OTHER`. */
  def knownMethod(method: String): String = Method.parse(method) match
    case Method.Unknown(raw) if !extensionMethods.contains(raw) => "_OTHER"
    case _                                                      => method

  /** `version` if it matches [[LatestProtocolVersion]], else `unsupported`. */
  def knownProtocolVersion(version: String): String =
    if version == (LatestProtocolVersion: String) then version else "unsupported"

  /** Instruments a [[ServerHandler]], automatically discovering its registered
    * tools for metric cardinality protection when `telemetry.knownTools` is
    * empty.
    *
    * When `server` is an [[McpServer]], its `tools` provider and `onUnhandled`
    * hook are extracted automatically unless overridden. For other
    * [[ServerHandler]]s (such as `TaskServer`, `EventsServer`, or custom
    * handlers), tools are discovered via `tools/list` unless `tools` is
    * supplied explicitly.
    */
  def instrument[F[_]](
      server: ServerHandler[F],
      telemetry: McpTelemetry[F],
      tools: Option[ToolProvider[F]] = None,
      onUnhandled: Option[OnUnhandled[F]] = None
  )(using F: MonadCancelThrow[F], clock: Clock[F]): F[OtelServer[F]] =
    val discoverTools: F[Set[String]] =
      if telemetry.knownTools.nonEmpty then F.pure(Set.empty)
      else
        val providerOpt = tools.orElse(server match
          case mcp: McpServer[F] => mcp.tools
          case _                 => None
        )
        val listParams = ListToolsParams(
          RequestMeta(LatestProtocolVersion, ClientCapabilities(), None)
        )
        providerOpt match
          case Some(provider) =>
            provider
              .list(listParams)
              .map(_.tools.map(t => (t.name: String)).toSet)
              .handleError(_ => Set.empty)
          case None =>
            server match
              case _: McpServer[F] => F.pure(Set.empty)
              case _ =>
                val req = JsonRpcMessage.Request(
                  RequestId.Num(0L),
                  "tools/list",
                  Some(listParams.asJson)
                )
                server
                  .handle(req)
                  .map {
                    case Some(JsonRpcMessage.Success(_, json)) =>
                      json.as[ListToolsResult].toOption.fold(Set.empty[String])(_.tools.map(t => (t.name: String)).toSet)
                    case _ => Set.empty[String]
                  }
                  .handleError(_ => Set.empty)

    discoverTools.map { known =>
      val updatedTel = if telemetry.knownTools.isEmpty && known.nonEmpty then telemetry.withKnownTools(known) else telemetry
      new OtelServer(server, updatedTel, onUnhandled)
    }
