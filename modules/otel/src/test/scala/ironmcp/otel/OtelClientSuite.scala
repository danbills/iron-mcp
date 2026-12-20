package ironmcp
package otel

import cats.effect.IO
import io.circe.{Decoder, JsonObject}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import io.opentelemetry.api.common.AttributeKey as JAttributeKey
import io.opentelemetry.sdk.OpenTelemetrySdk
import io.opentelemetry.sdk.metrics.SdkMeterProvider
import io.opentelemetry.sdk.testing.exporter.{InMemoryMetricReader, InMemorySpanExporter}
import io.opentelemetry.sdk.trace.SdkTracerProvider
import io.opentelemetry.sdk.trace.`export`.SimpleSpanProcessor
import ironmcp.client.{ClientTransport, InputHandlers, McpClient}
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite
import org.typelevel.otel4s.oteljava.OtelJava

import scala.jdk.CollectionConverters.*

class OtelClientSuite extends CatsEffectSuite:

  final case class EchoArgs(message: String :| Not[Empty]) derives Decoder, JsonSchemaOf

  private val echo = McpTool[EchoArgs]("echo", "Echoes.")(args => IO.pure(s"Echo: ${args.message: String}"))

  private def setup(): IO[(McpClient[IO], InMemorySpanExporter, InMemoryMetricReader)] =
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
      server = McpServer[IO](
        info = Implementation(name = "server", version = "0.1.0"),
        tools = Some(ToolSet.of(echo))
      )
      otelServer <- OtelServer.instrument(server, telemetry)
      baseTransport = new ClientTransport[IO]:
        def request(message: JsonRpcMessage.Request): IO[JsonRpcMessage] =
          otelServer.handleRecovering(message, transport = "inprocess").flatMap {
            case Some(reply) => IO.pure(reply)
            case None        => IO.raiseError(new RuntimeException("no reply"))
          }
        def notify(message: JsonRpcMessage.Notification): IO[Unit] =
          otelServer.handleRecovering(message, transport = "inprocess").void

      instrumentedTransport = OtelClient.instrument(baseTransport, telemetry, "inprocess")
      client <- McpClient[IO](
        instrumentedTransport,
        Implementation(name = "client", version = "0.1.0"),
        InputHandlers.none
      )
    yield (client, spanExporter, metricReader)

  test("OtelClient traces tool calls and injects trace context into _meta"):
    setup().flatMap { (client, spanExporter, metricReader) =>
      val args = JsonObject("message" -> io.circe.Json.fromString("hello"))
      for
        res <- client.callTool("echo", args)
        _ = assert(!res.isInstanceOf[InputRequiredResult])
        spans = spanExporter.getFinishedSpanItems.asScala.toList
        // Should have 2 spans: the server span and the client span
        _ = assertEquals(spans.size, 2)
        serverSpan = spans.find(_.getKind.name() == "SERVER").getOrElse(fail("no server span"))
        clientSpan = spans.find(_.getKind.name() == "CLIENT").getOrElse(fail("no client span"))

        // Both spans share the same trace ID (distributed trace propagation works!)
        _ = assertEquals(serverSpan.getTraceId, clientSpan.getTraceId)
        // Server span is parented by the client span
        _ = assertEquals(serverSpan.getParentSpanId, clientSpan.getSpanId)

        _ = assertEquals(clientSpan.getName, "tools/call echo")
        _ = assertEquals(clientSpan.getAttributes.get(JAttributeKey.stringKey("mcp.method.name")), "tools/call")
        _ = assertEquals(clientSpan.getAttributes.get(JAttributeKey.stringKey("gen_ai.tool.name")), "echo")

        metrics = metricReader.collectAllMetrics().asScala.toList
        cliDur = metrics.find(_.getName == McpSemantics.Metrics.ClientOperationDuration)
        _ = assert(cliDur.isDefined)
        _ <- client.listTools()
        rpcErr <- client.readResource("file:///missing").attempt
        _ = assert(rpcErr.isLeft)
      yield ()
    }

  test("OtelClient extracts target names for events/*, tasks/*, and skills/get spans"):
    val cases: List[(NonEmptyString, io.circe.Json, String)] = List(
      ("events/poll", io.circe.Json.obj("name" -> io.circe.Json.fromString("deploy.events")), "events/poll deploy.events"),
      ("events/stream", io.circe.Json.obj("name" -> io.circe.Json.fromString("alerts")), "events/stream alerts"),
      ("events/subscribe", io.circe.Json.obj("name" -> io.circe.Json.fromString("billing")), "events/subscribe billing"),
      ("events/unsubscribe", io.circe.Json.obj("name" -> io.circe.Json.fromString("billing")), "events/unsubscribe billing"),
      ("tasks/get", io.circe.Json.obj("taskId" -> io.circe.Json.fromString("task-99")), "tasks/get task-99"),
      ("tasks/cancel", io.circe.Json.obj("taskId" -> io.circe.Json.fromString("task-99")), "tasks/cancel task-99"),
      ("tasks/update", io.circe.Json.obj("taskId" -> io.circe.Json.fromString("task-99")), "tasks/update task-99"),
      ("skills/get", io.circe.Json.obj("uri" -> io.circe.Json.fromString("skill://deploy")), "skills/get skill://deploy")
    )
    for
      spanExporter <- IO(InMemorySpanExporter.create())
      metricReader <- IO(InMemoryMetricReader.create())
      tracerProvider <- IO(
        SdkTracerProvider
          .builder()
          .addSpanProcessor(SimpleSpanProcessor.create(spanExporter))
          .build()
      )
      meterProvider <- IO(SdkMeterProvider.builder().registerMetricReader(metricReader).build())
      jOtel <- IO(
        OpenTelemetrySdk
          .builder()
          .setTracerProvider(tracerProvider)
          .setMeterProvider(meterProvider)
          .build()
      )
      otelJava  <- OtelJava.fromJOpenTelemetry[IO](jOtel)
      telemetry <- McpTelemetry.fromOtelJava[IO](otelJava)
      seenTraceParents <- IO.ref(List.empty[Option[String]])
      baseTransport = new ClientTransport[IO]:
        def request(message: JsonRpcMessage.Request): IO[JsonRpcMessage] =
          val tp = message.params.flatMap(_.hcursor.downField("_meta").get[String](TraceContext.TraceParentField).toOption)
          seenTraceParents.update(_ :+ tp).as(JsonRpcMessage.Success(message.id, io.circe.Json.obj()))
        def notify(message: JsonRpcMessage.Notification): IO[Unit] = IO.unit
      tr = OtelClient.instrument(baseTransport, telemetry, "http")
      _ <- cases.zipWithIndex.foldLeft(IO.unit) { case (acc, ((method, params, _), idx)) =>
             acc *> tr.request(JsonRpcMessage.Request(RequestId.Num(idx.toLong + 1L), method, Some(params))).void
           }
      tps  <- seenTraceParents.get
      spans = spanExporter.getFinishedSpanItems.asScala.toList
    yield
      assertEquals(spans.map(_.getName), cases.map(_._3))
      assert(tps.forall(_.isDefined))

  test("clientOperationDuration excludes high-cardinality attributes"):
    setup().flatMap { (client, spanExporter, metricReader) =>
      val args = JsonObject("message" -> io.circe.Json.fromString("hello"))
      for
        _ <- client.callTool("echo", args)
        _ <- client.readResource("file:///per-user-resource-42").attempt
        _ <- client.getPrompt("dynamic-prompt-99").attempt
        spans   = spanExporter.getFinishedSpanItems.asScala.toList
        metrics = metricReader.collectAllMetrics().asScala.toList
        dur     = metrics.find(_.getName == McpSemantics.Metrics.ClientOperationDuration).getOrElse(fail("no client duration metric"))
        points  = dur.getHistogramData.getPoints.asScala.toList
      yield
        val clientToolSpan = spans.find(s => s.getKind.name() == "CLIENT" && s.getName == "tools/call echo").getOrElse(fail("missing client tool span"))
        assertEquals(clientToolSpan.getAttributes.get(JAttributeKey.stringKey("gen_ai.tool.name")), "echo")
        assert(Option(clientToolSpan.getAttributes.get(JAttributeKey.stringKey("jsonrpc.request.id"))).isDefined)

        val forbidden = Set("jsonrpc.request.id", "mcp.session.id", "mcp.resource.uri", "gen_ai.prompt.name", "gen_ai.tool.name")
        points.foreach { pt =>
          val keys = pt.getAttributes.asMap.asScala.keys.map(_.getKey).toSet
          assertEquals(keys.intersect(forbidden), Set.empty, s"high-cardinality attribute leaked onto client duration histogram: $keys")
        }
        assert(points.nonEmpty)
    }
