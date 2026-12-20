package ironmcp
package otel

import cats.effect.IO
import io.circe.{Decoder, Json, JsonObject}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.opentelemetry.api.common.AttributeKey as JAttributeKey
import io.opentelemetry.sdk.OpenTelemetrySdk
import io.opentelemetry.sdk.metrics.SdkMeterProvider
import io.opentelemetry.sdk.metrics.data.MetricData
import io.opentelemetry.sdk.testing.exporter.{InMemoryMetricReader, InMemorySpanExporter}
import io.opentelemetry.sdk.trace.SdkTracerProvider
import io.opentelemetry.sdk.trace.`export`.SimpleSpanProcessor
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite
import org.typelevel.otel4s.oteljava.OtelJava

import scala.jdk.CollectionConverters.*

class OtelServerSuite extends CatsEffectSuite:

  final case class ForecastArgs(city: String, days: Option[Int] = None) derives Decoder, JsonSchemaOf
  final case class SearchArgs(query: String) derives Decoder, JsonSchemaOf
  final case class EmptyArgs() derives Decoder, JsonSchemaOf

  private val getForecast = McpTool[ForecastArgs]("get_forecast", "Gets forecast.") { args =>
    IO.pure(s"Forecast for ${args.city}: sunny")
  }

  private val searchIncidents = McpTool[SearchArgs]("search_incidents", "Searches incidents.") { args =>
    if args.query == "zzzz" then IO.pure("(no matches)")
    else IO.pure("Incident 2026-03-14: burst signature")
  }

  private val checkDependency = McpTool[EmptyArgs]("check_dependency", "Checks upstream.") { _ =>
    IO.raiseError[String](new RuntimeException("Upstream archive service returned 503."))
  }

  private val defaultServer = McpServer[IO](
    info = Implementation(name = "otel-test", version = "1.0.0"),
    tools = Some(ToolSet.of(getForecast, searchIncidents, checkDependency))
  )

  private def setup(server: McpServer[IO] = defaultServer): IO[(OtelServer[IO], InMemorySpanExporter, InMemoryMetricReader)] =
    for
      spanExporter <- IO(InMemorySpanExporter.create())
      metricReader <- IO(InMemoryMetricReader.create())
      tracerProvider <- IO(
        SdkTracerProvider
          .builder()
          .addSpanProcessor(SimpleSpanProcessor.create(spanExporter))
          .build()
      )
      meterProvider <- IO(
        SdkMeterProvider
          .builder()
          .registerMetricReader(metricReader)
          .build()
      )
      jOtel <- IO(
        OpenTelemetrySdk
          .builder()
          .setTracerProvider(tracerProvider)
          .setMeterProvider(meterProvider)
          .build()
      )
      otelJava  <- OtelJava.fromJOpenTelemetry[IO](jOtel)
      telemetry <- McpTelemetry.fromOtelJava[IO](otelJava)
      otelServer <- OtelServer.instrument(server, telemetry)
    yield (otelServer, spanExporter, metricReader)

  private val meta = Json.obj(
    ReservedMeta.ProtocolVersion -> Json.fromString(LatestProtocolVersion),
    ReservedMeta.ClientCapabilities -> Json.obj()
  )

  private def callToolMsg(name: String, args: JsonObject): JsonRpcMessage.Request =
    new JsonRpcMessage.Request(
      RequestId.Num(1L),
      "tools/call",
      Some(
        Json.obj(
          "name"      -> Json.fromString(name),
          "arguments" -> Json.fromJsonObject(args),
          "_meta"     -> meta
        )
      )
    )

  test("tools/call get_forecast generates server span and ok error_rung"):
    setup().flatMap { (server, spanExporter, metricReader) =>
      val msg = callToolMsg("get_forecast", JsonObject("city" -> Json.fromString("Oslo")))
      for
        res <- server.handleRecovering(msg)
        _ = assert(res.isDefined)
        spans = spanExporter.getFinishedSpanItems.asScala.toList
        _ = assertEquals(spans.size, 1)
        span = spans.head
        _ = assertEquals(span.getName, "tools/call get_forecast")
        _ = assertEquals(span.getKind.name(), "SERVER")
        _ = assertEquals(span.getAttributes.get(JAttributeKey.stringKey("mcp.method.name")), "tools/call")
        _ = assertEquals(span.getAttributes.get(JAttributeKey.stringKey("gen_ai.tool.name")), "get_forecast")
        _ = assertEquals(span.getAttributes.get(JAttributeKey.stringKey("gen_ai.operation.name")), "execute_tool")
        _ = assertEquals(span.getAttributes.get(JAttributeKey.stringKey("mcp.error_rung")), "ok")
        metrics = metricReader.collectAllMetrics().asScala.toList
        toolCalls = findMetric(metrics, McpSemantics.Metrics.ToolCalls)
        _ = assert(toolCalls.isDefined)
      yield ()
    }

  test("tools/call search_incidents with no matches stamps dud_suspect"):
    setup().flatMap { (server, spanExporter, metricReader) =>
      val msg = callToolMsg("search_incidents", JsonObject("query" -> Json.fromString("zzzz")))
      for
        res <- server.handleRecovering(msg)
        _ = assert(res.isDefined)
        spans = spanExporter.getFinishedSpanItems.asScala.toList
        _ = assertEquals(spans.size, 1)
        span = spans.head
        _ = assertEquals(span.getAttributes.get(JAttributeKey.stringKey("mcp.error_rung")), "dud_suspect")
        metrics = metricReader.collectAllMetrics().asScala.toList
        callsMetric = findMetric(metrics, McpSemantics.Metrics.ToolCalls)
        _ = assert(callsMetric.isDefined)
      yield ()
    }

  test("tools/call check_dependency throwing exception stamps tool_error"):
    setup().flatMap { (server, spanExporter, metricReader) =>
      val msg = callToolMsg("check_dependency", JsonObject.empty)
      for
        res <- server.handleRecovering(msg)
        _ = assert(res.isDefined)
        spans = spanExporter.getFinishedSpanItems.asScala.toList
        _ = assertEquals(spans.size, 1)
        span = spans.head
        _ = assertEquals(span.getAttributes.get(JAttributeKey.stringKey("mcp.error_rung")), "tool_error")
        _ = assertEquals(span.getAttributes.get(JAttributeKey.stringKey("error.type")), "tool_error")
        metrics = metricReader.collectAllMetrics().asScala.toList
        toolCalls = findMetric(metrics, McpSemantics.Metrics.ToolCalls)
        _ = assert(toolCalls.isDefined)
      yield ()
    }

  test("tools/call with unknown tool stamps protocol rung and records unknown in metric dimension"):
    setup().flatMap { (server, spanExporter, metricReader) =>
      val msg = callToolMsg("unregistered_tool", JsonObject.empty)
      for
        res <- server.handleRecovering(msg)
        _ = assert(res.isDefined)
        spans = spanExporter.getFinishedSpanItems.asScala.toList
        _ = assertEquals(spans.size, 1)
        span = spans.head
        // An unknown tool is a -32602 protocol error, so the call never reached a tool
        _ = assertEquals(span.getAttributes.get(JAttributeKey.stringKey("mcp.error_rung")), "protocol")
        metrics = metricReader.collectAllMetrics().asScala.toList
        toolCalls = findMetric(metrics, McpSemantics.Metrics.ToolCalls)
        // Cardinality protection: since "unregistered_tool" is not in registered tools, metric stamped as "unknown"
        hasUnknownDim = toolCalls.getOrElse(fail("no tool-calls metric")).getLongSumData.getPoints.asScala.exists { pt =>
          pt.getAttributes.get(JAttributeKey.stringKey("mcp.tool.name")) == "unknown"
        }
        _ = assert(hasUnknownDim)
      yield ()
    }

  test("tools/list records tools_list.tokens_estimate"):
    setup().flatMap { (server, spanExporter, metricReader) =>
      val msg = new JsonRpcMessage.Request(
        RequestId.Num(2L),
        "tools/list",
        Some(Json.obj("_meta" -> meta))
      )
      for
        res <- server.handleRecovering(msg)
        _ = assert(res.isDefined)
        spans = spanExporter.getFinishedSpanItems.asScala.toList
        _ = assertEquals(spans.size, 1)
        span = spans.head
        _ = assertEquals(span.getName, "tools/list")
        metrics = metricReader.collectAllMetrics().asScala.toList
        listTokens = findMetric(metrics, McpSemantics.Metrics.ToolsListTokens)
        _ = assert(listTokens.isDefined)
      yield ()
    }

  private def findMetric(metrics: List[MetricData], name: String): Option[MetricData] =
    metrics.find(_.getName == name)

  // A provider that throws, rather than a tool (whose failure is an isError result).
  private val failingResources = new ResourceProvider[IO]:
    def list(params: ListResourcesParams): IO[ListResourcesResult] = IO.raiseError(RuntimeException("db password is hunter2"))
    def read(params: ReadResourceParams): IO[ReadResourceResult | InputRequiredResult] =
      IO.raiseError(McpException.resourceNotFound(params.uri))

  private def request(method: String, params: Json): JsonRpcMessage.Request =
    new JsonRpcMessage.Request(RequestId.Num(9L), method.assume, Some(params.deepMerge(Json.obj("_meta" -> meta))))

  test("recovering, an unexpected exception is on the span, goes to onUnhandled, and replies -32603"):
    for
      seen <- IO.ref(List.empty[Throwable])
      server = McpServer[IO](
        info = Implementation(name = "otel-test", version = "1.0.0"),
        resources = Some(failingResources),
        onUnhandled = Some((_, error) => seen.update(error :: _))
      )
      (otel, spanExporter, _) <- setup(server)
      reply <- otel.handleRecovering(request("resources/list", Json.obj()))
      spans = spanExporter.getFinishedSpanItems.asScala.toList
      hooked <- seen.get
    yield
      reply match
        case Some(JsonRpcMessage.Failure(_, error)) => assertEquals(error.code, ErrorCode.InternalError)
        case other                                 => fail(s"expected a -32603 reply, got $other")
      assertEquals(spans.map(_.getEvents.asScala.map(_.getName).toList), List(List("exception")))
      assertEquals(hooked.map(_.getMessage), List("db password is hunter2"))

  test("recovering, an McpException is the reply and does not reach onUnhandled"):
    for
      seen <- IO.ref(List.empty[Throwable])
      server = McpServer[IO](
        info = Implementation(name = "otel-test", version = "1.0.0"),
        resources = Some(failingResources),
        onUnhandled = Some((_, error) => seen.update(error :: _))
      )
      (otel, _, _) <- setup(server)
      reply <- otel.handleRecovering(request("resources/read", Json.obj("uri" -> Json.fromString("file:///nope"))))
      hooked <- seen.get
    yield
      reply match
        case Some(JsonRpcMessage.Failure(_, error)) => assertEquals((error.code, error.isResourceNotFound), (ErrorCode.InvalidParams, true))
        case other                                 => fail(s"expected a -32602 reply, got $other")
      assertEquals(hooked, Nil)

  private def setupHandler(
      handler: ServerHandler[IO],
      onUnhandled: Option[OnUnhandled[IO]] = None
  ): IO[(OtelServer[IO], InMemorySpanExporter, InMemoryMetricReader)] =
    for
      spanExporter <- IO(InMemorySpanExporter.create())
      metricReader <- IO(InMemoryMetricReader.create())
      tracerProvider <- IO(
        SdkTracerProvider
          .builder()
          .addSpanProcessor(SimpleSpanProcessor.create(spanExporter))
          .build()
      )
      meterProvider <- IO(
        SdkMeterProvider
          .builder()
          .registerMetricReader(metricReader)
          .build()
      )
      jOtel <- IO(
        OpenTelemetrySdk
          .builder()
          .setTracerProvider(tracerProvider)
          .setMeterProvider(meterProvider)
          .build()
      )
      otelJava   <- OtelJava.fromJOpenTelemetry[IO](jOtel)
      telemetry  <- McpTelemetry.fromOtelJava[IO](otelJava)
      otelServer <- OtelServer.instrument(handler, telemetry, onUnhandled = onUnhandled)
    yield (otelServer, spanExporter, metricReader)

  test("OtelServer wraps a non-McpServer ServerHandler, discovers tools, emits notifications, and honors onUnhandled"):
    val extensionWrapper = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] =
        handleEmitting(message, NotificationSink.discard[IO])

      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
        handleEmittingRecovering(message, NotificationSink.discard[IO])

      override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
        message match
          case JsonRpcMessage.Request(id, method, _) if (method: String) == "events/stream" =>
            emit(JsonRpcMessage.Notification("notifications/events/event", Some(Json.obj("seq" -> Json.fromInt(1))))) *>
              IO.pure(Some(JsonRpcMessage.Success(id, Json.obj("status" -> Json.fromString("closed")))))
          case JsonRpcMessage.Request(_, method, _) if (method: String) == "custom/boom" =>
            IO.raiseError(new RuntimeException("wrapper boom"))
          case other =>
            defaultServer.handleEmitting(other, emit)

      override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
          cats.ApplicativeThrow[IO]
      ): IO[Option[JsonRpcMessage]] =
        OnUnhandled.recover(message, OnUnhandled.noop[IO])(handleEmitting(message, emit))

    for
      unhandled <- IO.ref(List.empty[Throwable])
      emitted   <- IO.ref(List.empty[JsonRpcMessage.Notification])
      (otel, spanExporter, metricReader) <- setupHandler(
        extensionWrapper,
        onUnhandled = Some((_, err) => unhandled.update(err :: _))
      )
      handler = otel.handlerFor("pipe")
      streamReply <- handler.handleEmittingRecovering(
        request("events/stream", Json.obj("name" -> Json.fromString("alerts"))),
        n => emitted.update(_ :+ n)
      )
      unknownToolReply <- handler.handleRecovering(callToolMsg("unregistered_tool", JsonObject.empty))
      boomReply        <- handler.handleRecovering(request("custom/boom", Json.obj()))
      notifs           <- emitted.get
      hooked           <- unhandled.get
      spans             = spanExporter.getFinishedSpanItems.asScala.toList
      metrics           = metricReader.collectAllMetrics().asScala.toList
    yield
      assert(streamReply.exists {
        case JsonRpcMessage.Success(_, _) => true
        case _                            => false
      })
      assertEquals(notifs.map(n => n.method: String), List("notifications/events/event"))
      assertEquals(otel.telemetry.knownTools, Set("get_forecast", "search_incidents", "check_dependency"))
      assert(unknownToolReply.exists {
        case JsonRpcMessage.Failure(_, err) => err.code == ErrorCode.InvalidParams
        case _                              => false
      })
      assert(boomReply.exists {
        case JsonRpcMessage.Failure(_, err) => err.code == ErrorCode.InternalError
        case _                              => false
      })
      assertEquals(hooked.map(_.getMessage), List("wrapper boom"))
      assertEquals(spans.map(_.getName), List("events/stream alerts", "tools/call unregistered_tool", "custom/boom"))
      val toolCalls = findMetric(metrics, McpSemantics.Metrics.ToolCalls).getOrElse(fail("no tool-calls metric"))
      assert(
        toolCalls.getLongSumData.getPoints.asScala.exists(pt =>
          pt.getAttributes.get(JAttributeKey.stringKey("mcp.tool.name")) == "unknown"
        )
      )

  test("OtelServer extracts target names for events/*, tasks/*, and skills/get spans"):
    val stubHandler = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = message match
        case JsonRpcMessage.Request(id, _, _) => IO.pure(Some(JsonRpcMessage.Success(id, Json.obj())))
        case _                                => IO.pure(None)
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
        handle(message)

    val cases: List[(String, Json, String)] = List(
      ("events/poll", Json.obj("name" -> Json.fromString("deploy.events")), "events/poll deploy.events"),
      ("events/stream", Json.obj("name" -> Json.fromString("alerts")), "events/stream alerts"),
      ("events/subscribe", Json.obj("name" -> Json.fromString("billing")), "events/subscribe billing"),
      ("events/unsubscribe", Json.obj("name" -> Json.fromString("billing")), "events/unsubscribe billing"),
      ("events/list", Json.obj(), "events/list"),
      ("tasks/get", Json.obj("taskId" -> Json.fromString("task-42")), "tasks/get task-42"),
      ("tasks/cancel", Json.obj("taskId" -> Json.fromString("task-42")), "tasks/cancel task-42"),
      ("tasks/update", Json.obj("taskId" -> Json.fromString("task-42")), "tasks/update task-42"),
      ("skills/get", Json.obj("uri" -> Json.fromString("skill://triage")), "skills/get skill://triage")
    )

    for
      (otel, spanExporter, _) <- setupHandler(stubHandler)
      _ <- cases.foldLeft(IO.unit) { case (acc, (method, params, _)) =>
             acc *> otel.handleRecovering(request(method, params)).void
           }
      spans = spanExporter.getFinishedSpanItems.asScala.toList
    yield
      assertEquals(spans.map(_.getName), cases.map(_._3))
      assertEquals(McpSemantics.extractTarget("events/poll", Some(Json.obj("name" -> Json.fromString("")))), None)
      assertEquals(McpSemantics.extractTarget("tasks/get", None), None)

  test("serverOperationDuration excludes high-cardinality attributes and sanitizes unknown tool names"):
    setup().flatMap { (server, spanExporter, metricReader) =>
      val withSession = Json.obj(
        ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
        ReservedMeta.ClientCapabilities -> Json.obj(),
        "sessionId"                     -> Json.fromString("sess-123")
      )
      val toolKnown = new JsonRpcMessage.Request(
        RequestId.Num(101L),
        "tools/call",
        Some(Json.obj("name" -> Json.fromString("get_forecast"), "arguments" -> Json.obj("city" -> Json.fromString("Oslo")), "_meta" -> withSession))
      )
      val toolUnknown = new JsonRpcMessage.Request(
        RequestId.Num(102L),
        "tools/call",
        Some(Json.obj("name" -> Json.fromString("evil_random_tool_42"), "arguments" -> Json.obj(), "_meta" -> withSession))
      )
      val resRead = new JsonRpcMessage.Request(
        RequestId.Num(103L),
        "resources/read",
        Some(Json.obj("uri" -> Json.fromString("file:///secret/user-42"), "_meta" -> withSession))
      )
      val promptGet = new JsonRpcMessage.Request(
        RequestId.Num(104L),
        "prompts/get",
        Some(Json.obj("name" -> Json.fromString("user-prompt-99"), "_meta" -> withSession))
      )
      for
        _ <- server.handleRecovering(toolKnown)
        _ <- server.handleRecovering(toolUnknown)
        _ <- server.handleRecovering(resRead)
        _ <- server.handleRecovering(promptGet)
        spans   = spanExporter.getFinishedSpanItems.asScala.toList
        metrics = metricReader.collectAllMetrics().asScala.toList
        dur     = findMetric(metrics, McpSemantics.Metrics.ServerOperationDuration).getOrElse(fail("no server duration metric"))
        points  = dur.getHistogramData.getPoints.asScala.toList
      yield
        val toolSpan = spans.find(_.getName == "tools/call evil_random_tool_42").getOrElse(fail("missing unknown tool span"))
        assertEquals(toolSpan.getAttributes.get(JAttributeKey.stringKey("jsonrpc.request.id")), "102")
        assertEquals(toolSpan.getAttributes.get(JAttributeKey.stringKey("mcp.session.id")), "sess-123")
        assertEquals(toolSpan.getAttributes.get(JAttributeKey.stringKey("gen_ai.tool.name")), "evil_random_tool_42")

        val forbidden = Set("jsonrpc.request.id", "mcp.session.id", "mcp.resource.uri", "gen_ai.prompt.name")
        points.foreach { pt =>
          val keys = pt.getAttributes.asMap.asScala.keys.map(_.getKey).toSet
          assertEquals(keys.intersect(forbidden), Set.empty, s"high-cardinality attribute leaked onto duration histogram: $keys")
          Option(pt.getAttributes.get(JAttributeKey.stringKey("gen_ai.tool.name"))).foreach { name =>
            assertNotEquals(name, "evil_random_tool_42")
          }
        }
        val toolNames = points.flatMap(pt => Option(pt.getAttributes.get(JAttributeKey.stringKey("gen_ai.tool.name")))).toSet
        assertEquals(toolNames, Set("get_forecast", "unknown"))
    }

  test("a client cannot add metric series by making up versions, methods or tools"):
    setup().flatMap { (server, _, metricReader) =>
      def meta(version: String) = Json.obj(
        ReservedMeta.ProtocolVersion    -> Json.fromString(version),
        ReservedMeta.ClientCapabilities -> Json.obj()
      )
      def call(id: Long, method: String, version: String, name: String) =
        server.handleRecovering(
          new JsonRpcMessage.Request(
            RequestId.Num(id),
            method.refineUnsafe,
            Some(Json.obj("name" -> Json.fromString(name), "arguments" -> Json.obj(), "_meta" -> meta(version)))
          )
        )
      for
        _ <- (1 to 20).toList.foldLeft(IO.unit) { (acc, i) =>
               acc *> call(i.toLong, "tools/call", s"v$i", s"tool-$i") *> call(100L + i, s"made/up-$i", LatestProtocolVersion, "x").void
             }
        metrics = metricReader.collectAllMetrics().asScala.toList
        dur     = findMetric(metrics, McpSemantics.Metrics.ServerOperationDuration).getOrElse(fail("no server duration metric"))
        points  = dur.getHistogramData.getPoints.asScala.toList
        values  = (key: String) => points.flatMap(p => Option(p.getAttributes.get(JAttributeKey.stringKey(key)))).toSet
      yield
        assertEquals(points.size, 2)
        assertEquals(values("mcp.protocol.version"), Set("unsupported", LatestProtocolVersion: String))
        assertEquals(values("mcp.method.name"), Set("tools/call", "_OTHER"))
        assertEquals(values("gen_ai.tool.name"), Set("unknown"))
    }
