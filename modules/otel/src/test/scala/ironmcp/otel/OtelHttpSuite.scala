package ironmcp
package otel

import cats.effect.IO
import io.circe.{Decoder, Json, parser}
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
import ironmcp.http.{McpHeaders, McpHttp}
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import org.typelevel.otel4s.oteljava.OtelJava

import java.nio.charset.StandardCharsets.UTF_8
import scala.jdk.CollectionConverters.*

class OtelHttpSuite extends CatsEffectSuite:

  final case class EchoArgs(message: String :| Not[Empty]) derives Decoder, JsonSchemaOf

  private val echo = McpTool[EchoArgs]("echo", "Echoes.")(args => IO.pure(s"Echo: ${args.message: String}"))

  private val failTool = McpTool[EchoArgs]("fail", "Fails.")(_ => IO.raiseError[String](new RuntimeException("boom")))

  private def defaultServer: McpServer[IO] =
    McpServer[IO](
      info = Implementation(name = "otel-http", version = "0.1.0"),
      tools = Some(ToolSet.of(echo, failTool))
    )

  private def setupTelemetry(): IO[(McpTelemetry[IO], InMemorySpanExporter, InMemoryMetricReader)] =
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
    yield (telemetry, spanExporter, metricReader)

  private def setup(
      server: ServerHandler[IO] = defaultServer,
      config: McpHttp.Config = McpHttp.Config()
  ): IO[(HttpApp[IO], InMemorySpanExporter, InMemoryMetricReader)] =
    setupTelemetry().map { (telemetry, spanExporter, metricReader) =>
      val routes = OtelHttp.routes(server, telemetry, config)
      (routes.orNotFound, spanExporter, metricReader)
    }

  private val standardHeaders = List(
    "MCP-Protocol-Version" -> LatestProtocolVersion,
    "Mcp-Method"           -> "tools/call",
    "Mcp-Name"             -> McpHeaders.encode("echo"),
    "Host"                 -> "localhost:5000"
  )

  private val metaJsonDefault: Json = Json.obj(
    ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
    ReservedMeta.ClientCapabilities -> Json.obj()
  )

  private def callBody(name: String, meta: Option[Json] = None) =
    val metaJson = meta.getOrElse(metaJsonDefault)
    s"""{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"$name","arguments":{"message":"hi"},"_meta":$metaJson}}"""

  private def post(
      app: HttpApp[IO],
      body: String,
      headers: List[(String, String)] = standardHeaders
  ): IO[(Status, Json)] =
    val request = Request[IO](org.http4s.Method.POST, uri"/mcp")
      .withEntity(body)
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders(headers.map((k, v) => Header.Raw(CIString(k), v))*)
    app.run(request).flatMap { response =>
      response.as[String].map(text => (response.status, parser.parse(text).getOrElse(Json.Null)))
    }

  private def postRaw(
      app: HttpApp[IO],
      body: String,
      headers: List[(String, String)]
  ): IO[Response[IO]] =
    app.run(
      Request[IO](
        org.http4s.Method.POST,
        uri"/mcp",
        headers = Headers(headers.map((k, v) => Header.Raw(CIString(k), v))),
        body = fs2.Stream.emits(body.getBytes(UTF_8))
      )
    )

  private def header(response: Response[IO], name: String): Option[String] =
    response.headers.get(CIString(name)).map(_.head.value)

  test("HTTP POST executes tool with server span, MCP-Protocol-Version header, and correct attributes"):
    setup().flatMap { (app, spanExporter, metricReader) =>
      val req = Request[IO](org.http4s.Method.POST, uri"/mcp")
        .withEntity(callBody("echo"))
        .withContentType(`Content-Type`(MediaType.application.json))
        .putHeaders(standardHeaders.map((k, v) => Header.Raw(CIString(k), v))*)
      for
        response <- app.run(req)
        text     <- response.as[String]
        json      = parser.parse(text).getOrElse(Json.Null)
      yield
        assertEquals(response.status, Status.Ok)
        assertEquals(header(response, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))
        assertEquals(
          json.hcursor.downField("result").downField("content").downArray.get[String]("text"),
          Right("Echo: hi")
        )
        val spans = spanExporter.getFinishedSpanItems.asScala.toList
        assertEquals(spans.size, 1)
        val span = spans.head
        assertEquals(span.getName, "tools/call echo")
        assertEquals(span.getKind.name(), "SERVER")
        assertEquals(span.getAttributes.get(JAttributeKey.stringKey("network.transport")), "http")
        assertEquals(span.getAttributes.get(JAttributeKey.stringKey("mcp.error_rung")), "ok")

        val metrics = metricReader.collectAllMetrics().asScala.toList
        val opDur   = metrics.find(_.getName == McpSemantics.Metrics.ServerOperationDuration)
        assert(opDur.isDefined)
    }

  test("HTTP traceparent header only: span adopts header trace ID as parent"):
    setup().flatMap { (app, spanExporter, _) =>
      val traceId = "11111111111111111111111111111111"
      val spanId  = "aaaaaaaaaaaaaaaa"
      val hdr     = s"00-$traceId-$spanId-01"
      val headers = standardHeaders :+ ("traceparent" -> hdr)
      post(app, callBody("echo"), headers).map { (status, _) =>
        assertEquals(status, Status.Ok)
        val spans = spanExporter.getFinishedSpanItems.asScala.toList
        assertEquals(spans.size, 1)
        val span = spans.head
        assertEquals(span.getTraceId, traceId)
        assertEquals(span.getParentSpanId, spanId)
        assert(span.getLinks.isEmpty)
      }
    }

  test("params._meta traceparent only: span adopts meta trace ID as parent"):
    setup().flatMap { (app, spanExporter, _) =>
      val traceId = "22222222222222222222222222222222"
      val spanId  = "bbbbbbbbbbbbbbbb"
      val metaJson = Json.obj(
        ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
        ReservedMeta.ClientCapabilities -> Json.obj(),
        TraceContext.TraceParentField   -> Json.fromString(s"00-$traceId-$spanId-01")
      )
      post(app, callBody("echo", Some(metaJson))).map { (status, _) =>
        assertEquals(status, Status.Ok)
        val spans = spanExporter.getFinishedSpanItems.asScala.toList
        assertEquals(spans.size, 1)
        val span = spans.head
        assertEquals(span.getTraceId, traceId)
        assertEquals(span.getParentSpanId, spanId)
        assert(span.getLinks.isEmpty)
      }
    }

  test("Section 10.2.3: both header and _meta differ -> meta is parent and header trace is attached as link"):
    setup().flatMap { (app, spanExporter, _) =>
      val httpTraceId = "11111111111111111111111111111111"
      val httpSpanId  = "aaaaaaaaaaaaaaaa"
      val metaTraceId = "22222222222222222222222222222222"
      val metaSpanId  = "bbbbbbbbbbbbbbbb"

      val headers = standardHeaders :+ ("traceparent" -> s"00-$httpTraceId-$httpSpanId-01")
      val metaJson = Json.obj(
        ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
        ReservedMeta.ClientCapabilities -> Json.obj(),
        TraceContext.TraceParentField   -> Json.fromString(s"00-$metaTraceId-$metaSpanId-01")
      )

      post(app, callBody("echo", Some(metaJson)), headers).map { (status, _) =>
        assertEquals(status, Status.Ok)
        val spans = spanExporter.getFinishedSpanItems.asScala.toList
        assertEquals(spans.size, 1)
        val span = spans.head
        assertEquals(span.getTraceId, metaTraceId)
        assertEquals(span.getParentSpanId, metaSpanId)
        assertEquals(span.getLinks.size(), 1)
        val link = span.getLinks.get(0)
        assertEquals(link.getSpanContext.getTraceId, httpTraceId)
        assertEquals(link.getSpanContext.getSpanId, httpSpanId)
      }
    }

  test("tool error via HTTP produces isError result with tool_error rung"):
    setup().flatMap { (app, spanExporter, _) =>
      val headers = standardHeaders.map {
        case ("Mcp-Name", _) => ("Mcp-Name", McpHeaders.encode("fail"))
        case other           => other
      }
      post(app, callBody("fail"), headers).map { (status, json) =>
        assertEquals(status, Status.Ok)
        assertEquals(json.hcursor.downField("result").get[Boolean]("isError"), Right(true))
        val spans = spanExporter.getFinishedSpanItems.asScala.toList
        assertEquals(spans.size, 1)
        val span = spans.head
        assertEquals(span.getAttributes.get(JAttributeKey.stringKey("mcp.error_rung")), "tool_error")
      }
    }

  test("OtelHttp rejects bad origin/host/size/json/responses/headers, handles notifications and routesFor Left"):
    setup().flatMap { (app, _, _) =>
      val base = standardHeaders
      val notifHeaders = List(
        "MCP-Protocol-Version" -> LatestProtocolVersion,
        "Mcp-Method"           -> "notifications/initialized",
        "Host"                 -> "localhost:5000"
      )
      for
        noopTel <- McpTelemetry.noop[IO]
        rOrig   <- post(app, callBody("echo"), ("Origin" -> "https://evil.example") :: base)
        rHost   <- post(app, callBody("echo"), base.map { case ("Host", _) => ("Host", "evil.example"); case x => x })
        rSize   <- {
          val small = OtelHttp.routes(McpServer[IO](Implementation("x", "0")), noopTel, McpHttp.Config(maxBodyBytes = 10)).orNotFound
          post(small, callBody("echo"))
        }
        rJson   <- post(app, "{bad", base)
        rNotif  <- post(app, """{"jsonrpc":"2.0","method":"notifications/initialized"}""", notifHeaders)
        rResp   <- post(app, """{"jsonrpc":"2.0","id":1,"result":{}}""", base)
        rNoVer  <- post(app, callBody("echo"), Nil)
        rBadVer <- post(app, callBody("echo"), ("MCP-Protocol-Version" -> "1999-01-01") :: base.tail)
        rMetaV  <- post(app, callBody("echo", Some(Json.obj(ReservedMeta.ProtocolVersion -> Json.fromString("1999-01-01")))), base)
        rNoMeth <- post(app, callBody("echo"), List("MCP-Protocol-Version" -> LatestProtocolVersion, "Host" -> "localhost:5000"))
        rBadMet <- post(app, callBody("echo"), List("MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/list", "Host" -> "localhost:5000"))
        rNoName <- post(app, callBody("echo"), List("MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/call", "Host" -> "localhost:5000"))
        rBadB64 <- post(app, callBody("echo"), List("MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/call", "Mcp-Name" -> "=?base64?!!!?=", "Host" -> "localhost:5000"))
        rWrongN <- post(app, callBody("echo"), List("MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/call", "Mcp-Name" -> McpHeaders.encode("other"), "Host" -> "localhost:5000"))
        rList   <- post(app, """{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}""", List("MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/list", "Host" -> "localhost:5000"))
        rLeft   <- {
          val denied = OtelHttp.routesFor[IO](noopTel)(_ => IO.pure(Left(Response[IO](Status.Unauthorized)))).orNotFound
          post(denied, """{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}""", List("MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/list", "Host" -> "localhost:5000"))
        }
      yield
        assertEquals(rOrig._1, Status.Forbidden)
        assertEquals(rHost._1, Status.Forbidden)
        assertEquals(rSize._1, Status.PayloadTooLarge)
        assertEquals(rJson._1, Status.BadRequest)
        assertEquals(rNotif._1, Status.Accepted)
        assertEquals(rResp._1, Status.BadRequest)
        assertEquals(rNoVer._1, Status.BadRequest)
        assertEquals(rBadVer._1, Status.BadRequest)
        assertEquals(rMetaV._1, Status.BadRequest)
        assertEquals(rNoMeth._1, Status.BadRequest)
        assertEquals(rBadMet._1, Status.BadRequest)
        assertEquals(rNoName._1, Status.BadRequest)
        assertEquals(rBadB64._1, Status.BadRequest)
        assertEquals(rWrongN._1, Status.BadRequest)
        assertEquals(rList._1, Status.Ok)
        assertEquals(rLeft._1, Status.Unauthorized)
    }

  test("OtelHttp enforces Content-Type application/json (415), duplicate Origin/Host, and MCP-Protocol-Version on errors"):
    setup().flatMap { (app, _, _) =>
      val jsonHdrs = ("Content-Type" -> "application/json") :: standardHeaders
      for
        noCt     <- postRaw(app, callBody("echo"), standardHeaders)
        plainCt  <- postRaw(app, callBody("echo"), ("Content-Type" -> "text/plain") :: standardHeaders)
        dupCt    <- postRaw(app, callBody("echo"), ("Content-Type" -> "application/json") :: ("Content-Type" -> "text/plain") :: standardHeaders)
        utf8Ct   <- postRaw(app, callBody("echo"), ("Content-Type" -> "application/json; charset=utf-8") :: standardHeaders)
        dupOrig  <- postRaw(app, callBody("echo"), ("Origin" -> "http://localhost:3000") :: ("Origin" -> "https://evil.example") :: jsonHdrs)
        dupHost  <- postRaw(app, callBody("echo"), ("Host" -> "attacker.example") :: jsonHdrs)
        getReply <- app.run(Request[IO](org.http4s.Method.GET, uri"/mcp"))
      yield
        assertEquals(noCt.status, Status.UnsupportedMediaType)
        assertEquals(header(noCt, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))
        assertEquals(plainCt.status, Status.UnsupportedMediaType)
        assertEquals(dupCt.status, Status.UnsupportedMediaType)
        assertEquals(utf8Ct.status, Status.Ok)
        assertEquals(header(utf8Ct, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))
        assertEquals(dupOrig.status, Status.BadRequest)
        assertEquals(header(dupOrig, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))
        assertEquals(dupHost.status, Status.BadRequest)
        assertEquals(getReply.status, Status.MethodNotAllowed)
        assertEquals(header(getReply, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))
    }

  test("OtelHttp preserves CORS OPTIONS preflight and CORS response headers on POST with OTel spans"):
    setup(config = McpHttp.Config(cors = true)).flatMap { (app, spanExporter, _) =>
      val okPreflight = Request[IO](
        org.http4s.Method.OPTIONS,
        uri"/mcp",
        headers = Headers(
          Header.Raw(CIString("Origin"), "http://localhost:3000"),
          Header.Raw(CIString("Access-Control-Request-Method"), "POST"),
          Header.Raw(CIString("Access-Control-Request-Headers"), "content-type, mcp-method")
        )
      )
      val badPreflight = Request[IO](
        org.http4s.Method.OPTIONS,
        uri"/mcp",
        headers = Headers(
          Header.Raw(CIString("Origin"), "https://evil.example"),
          Header.Raw(CIString("Access-Control-Request-Method"), "POST")
        )
      )
      val corsPost = Request[IO](org.http4s.Method.POST, uri"/mcp")
        .withEntity(callBody("echo"))
        .withContentType(`Content-Type`(MediaType.application.json))
        .putHeaders((("Origin" -> "http://localhost:3000") :: standardHeaders).map((k, v) => Header.Raw(CIString(k), v))*)
      for
        rOk   <- app.run(okPreflight)
        rBad  <- app.run(badPreflight)
        rPost <- app.run(corsPost)
      yield
        assertEquals(rOk.status, Status.NoContent)
        assertEquals(header(rOk, "Access-Control-Allow-Origin"), Some("http://localhost:3000"))
        assertEquals(header(rOk, "Access-Control-Allow-Methods"), Some("POST, OPTIONS"))
        assertEquals(header(rOk, "Access-Control-Allow-Headers"), Some("content-type, mcp-method"))
        assertEquals(header(rOk, "Vary"), Some("Origin"))

        assertEquals(rBad.status, Status.Forbidden)
        assertEquals(header(rBad, "Access-Control-Allow-Origin"), None)

        assertEquals(rPost.status, Status.Ok)
        assertEquals(header(rPost, "Access-Control-Allow-Origin"), Some("http://localhost:3000"))
        assert(header(rPost, "Access-Control-Expose-Headers").exists(_.contains("MCP-Protocol-Version")))
        assertEquals(header(rPost, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))

        val spans = spanExporter.getFinishedSpanItems.asScala.toList
        assertEquals(spans.map(_.getName), List("tools/call echo"))
    }

  test("OtelHttp validates Mcp-Name for events/*, streams SSE notifications, and records target spans + traceparent"):
    val eventsHandler = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] =
        handleEmitting(message, NotificationSink.discard[IO])
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
        handleEmittingRecovering(message, NotificationSink.discard[IO])
      override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
        message match
          case JsonRpcMessage.Request(id, method, _) if (method: String) == "events/stream" =>
            emit(JsonRpcMessage.Notification("notifications/events/event", Some(Json.obj("data" -> Json.fromString("ping"))))) *>
              IO.pure(Some(JsonRpcMessage.Success(id, Json.obj("closed" -> Json.fromBoolean(true)))))
          case JsonRpcMessage.Request(id, method, _) if (method: String).startsWith("events/") =>
            IO.pure(Some(JsonRpcMessage.Success(id, Json.obj("ok" -> Json.fromBoolean(true)))))
          case other =>
            defaultServer.handleEmitting(other, emit)
      override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
          cats.ApplicativeThrow[IO]
      ): IO[Option[JsonRpcMessage]] =
        OnUnhandled.recover(message, OnUnhandled.noop[IO])(handleEmitting(message, emit))

    val traceId = "33333333333333333333333333333333"
    val spanId  = "cccccccccccccccc"

    setup(server = eventsHandler).flatMap { (app, spanExporter, _) =>
      val pollBody = s"""{"jsonrpc":"2.0","id":10,"method":"events/poll","params":{"name":"alerts","_meta":$metaJsonDefault}}"""
      val streamBody = s"""{"jsonrpc":"2.0","id":11,"method":"events/stream","params":{"name":"alerts","_meta":$metaJsonDefault}}"""
      val baseEventHdrs = (method: String) =>
        List(
          "MCP-Protocol-Version" -> LatestProtocolVersion,
          "Mcp-Method"           -> method,
          "Host"                 -> "localhost:5000",
          "traceparent"          -> s"00-$traceId-$spanId-01"
        )
      val sseReq = Request[IO](org.http4s.Method.POST, uri"/mcp")
        .withEntity(streamBody)
        .withContentType(`Content-Type`(MediaType.application.json))
        .putHeaders(
          (("Mcp-Name" -> "alerts") :: ("Accept" -> "text/event-stream") :: baseEventHdrs("events/stream"))
            .map((k, v) => Header.Raw(CIString(k), v))*
        )
      for
        missingName <- post(app, pollBody, baseEventHdrs("events/poll"))
        wrongName   <- post(app, pollBody, ("Mcp-Name" -> "other") :: baseEventHdrs("events/poll"))
        okPoll      <- post(app, pollBody, ("Mcp-Name" -> "alerts") :: baseEventHdrs("events/poll"))
        sseResp     <- app.run(sseReq)
        sseBody     <- sseResp.as[String]
      yield
        assertEquals(missingName._1, Status.BadRequest)
        assertEquals(missingName._2.hcursor.downField("error").get[Int]("code"), Right(-32020))
        assertEquals(wrongName._1, Status.BadRequest)
        assertEquals(wrongName._2.hcursor.downField("error").get[Int]("code"), Right(-32020))
        assertEquals(okPoll._1, Status.Ok)

        assertEquals(sseResp.status, Status.Ok)
        assertEquals(header(sseResp, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))
        assert(sseBody.contains("notifications/events/event"), s"expected event notification in SSE: $sseBody")
        assert(sseBody.contains("\"closed\":true"), s"expected reply in SSE: $sseBody")

        val spans = spanExporter.getFinishedSpanItems.asScala.toList
        assertEquals(spans.map(_.getName), List("events/poll alerts", "events/stream alerts"))
        assert(spans.forall(_.getTraceId == traceId))
        assert(spans.forall(_.getParentSpanId == spanId))
    }

  test("OtelHttp enforces config.paramHeaders (Mcp-Param-*) and records spans when valid"):
    val cfg = McpHttp.Config(
      paramHeaders = (method, _) => if method == "tools/call" then Map("message" -> "Message") else Map.empty
    )
    setup(config = cfg).flatMap { (app, spanExporter, _) =>
      for
        missing <- post(app, callBody("echo"), standardHeaders)
        wrong   <- post(app, callBody("echo"), ("Mcp-Param-Message" -> "wrong") :: standardHeaders)
        ok      <- post(app, callBody("echo"), ("Mcp-Param-Message" -> "hi") :: standardHeaders)
      yield
        assertEquals(missing._1, Status.BadRequest)
        assertEquals(missing._2.hcursor.downField("error").get[Int]("code"), Right(-32020))
        assertEquals(wrong._1, Status.BadRequest)
        assertEquals(wrong._2.hcursor.downField("error").get[Int]("code"), Right(-32020))
        assertEquals(ok._1, Status.Ok)
        val spans = spanExporter.getFinishedSpanItems.asScala.toList
        assertEquals(spans.map(_.getName), List("tools/call echo"))
    }

  test("OtelHttp.routesFor authenticates and delivers notifications to the underlying ServerHandler"):
    val notifBody = """{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}"""
    val validHdrs = List(
      "MCP-Protocol-Version" -> LatestProtocolVersion,
      "Mcp-Method"           -> "notifications/cancelled",
      "Host"                 -> "localhost:5000"
    )
    for
      (telemetry, _, _) <- setupTelemetry()
      authCalls         <- IO.ref(0)
      delivered         <- IO.ref(List.empty[String])
      observer = new ServerHandler[IO]:
        def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = message match
          case JsonRpcMessage.Notification(m, _) => delivered.update(_ :+ (m: String)).as(None)
          case other                             => defaultServer.handle(other)
        def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
          handle(message)
      app = OtelHttp
        .routesFor[IO](telemetry) { req =>
          authCalls.update(_ + 1) *> IO.pure(
            req.headers.get(CIString("Authorization")).map(_.head.value) match
              case Some("Bearer ok") => Right(observer)
              case _                 => Left(Response[IO](Status.Unauthorized))
          )
        }
        .orNotFound
      badHdrs <- postRaw(app, notifBody, List("Content-Type" -> "application/json", "Mcp-Method" -> "notifications/cancelled"))
      c1      <- authCalls.get
      unauth  <- postRaw(app, notifBody, ("Content-Type" -> "application/json") :: validHdrs)
      authed  <- postRaw(app, notifBody, ("Content-Type" -> "application/json") :: ("Authorization" -> "Bearer ok") :: validHdrs)
      c2      <- authCalls.get
      seen    <- delivered.get
    yield
      assertEquals(badHdrs.status, Status.BadRequest)
      assertEquals(c1, 0)
      assertEquals(unauth.status, Status.Unauthorized)
      assertEquals(header(unauth, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))
      assertEquals(authed.status, Status.Accepted)
      assertEquals(header(authed, "MCP-Protocol-Version"), Some(LatestProtocolVersion: String))
      assertEquals(c2, 2)
      assertEquals(seen, List("notifications/cancelled"))

  test("OtelStdio.pipe instruments a non-McpServer ServerHandler emitting notifications and McpTelemetry builders work"):
    val emittingHandler = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] =
        handleEmitting(message, NotificationSink.discard[IO])
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
        handleEmittingRecovering(message, NotificationSink.discard[IO])
      override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
        message match
          case JsonRpcMessage.Request(id, method, _) if (method: String) == "events/stream" =>
            emit(JsonRpcMessage.Notification("notifications/events/event", Some(Json.obj("seq" -> Json.fromInt(7))))) *>
              IO.pure(Some(JsonRpcMessage.Success(id, Json.obj("done" -> Json.fromBoolean(true)))))
          case other =>
            defaultServer.handleEmitting(other, emit)
      override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
          cats.ApplicativeThrow[IO]
      ): IO[Option[JsonRpcMessage]] =
        OnUnhandled.recover(message, OnUnhandled.noop[IO])(handleEmitting(message, emit))

    val streamLine = s"""{"jsonrpc":"2.0","id":5,"method":"events/stream","params":{"name":"alerts","_meta":$metaJsonDefault}}"""
    for
      (tel, spanExporter, _) <- setupTelemetry()
      t2 = tel.withDudDetector(DudDetector.never).withKnownTools(Set("echo"))
      out <- fs2.Stream
               .emits(List(callBody("echo"), streamLine))
               .through(OtelStdio.pipe(emittingHandler, t2))
               .compile
               .toList
      spans = spanExporter.getFinishedSpanItems.asScala.toList
    yield
      assert(out.exists(_.contains("Echo: hi")), s"missing echo reply: $out")
      assert(out.exists(_.contains("notifications/events/event")), s"missing emitted notification: $out")
      assert(out.exists(_.contains("\"done\":true")), s"missing stream reply: $out")
      assertEquals(spans.map(_.getName).toSet, Set("tools/call echo", "events/stream alerts"))
      assert(spans.forall(_.getAttributes.get(JAttributeKey.stringKey("network.transport")) == "pipe"))

  test("OtelStdio.pipe discovers known tools via OtelServer.instrument for metric cardinality protection"):
    val unknownCall = callBody("unregistered_stdio_tool").replace(""""id":1""", """"id":2""")
    for
      (tel, _, metricReader) <- setupTelemetry()
      out <- fs2.Stream
               .emits(List(callBody("echo"), unknownCall))
               .through(OtelStdio.pipe(defaultServer, tel))
               .compile
               .toList
      metrics = metricReader.collectAllMetrics().asScala.toList
      dur     = metrics.find(_.getName == McpSemantics.Metrics.ServerOperationDuration).getOrElse(fail("no duration metric"))
      names   = dur.getHistogramData.getPoints.asScala.flatMap(pt => Option(pt.getAttributes.get(JAttributeKey.stringKey("gen_ai.tool.name")))).toSet
    yield
      assert(out.exists(_.contains("Echo: hi")))
      assertEquals(names, Set("echo", "unknown"))

  test("OtelHttp.routes and routesFor forward effectful paramHeadersF"):
    val dynamicLookup: (String, Option[Json]) => IO[Map[String, String]] = (method, _) =>
      IO.pure(if method == "tools/call" then Map("message" -> "Message") else Map.empty)
    for
      (telemetry, _, _) <- setupTelemetry()
      appRoutes = OtelHttp.routes(defaultServer, telemetry, McpHttp.Config(), dynamicLookup).orNotFound
      appFor    = OtelHttp.routesFor[IO](telemetry, McpHttp.Config(), dynamicLookup)(_ => IO.pure(Right(defaultServer))).orNotFound
      missing1 <- post(appRoutes, callBody("echo"), standardHeaders)
      ok1      <- post(appRoutes, callBody("echo"), ("Mcp-Param-Message" -> "hi") :: standardHeaders)
      missing2 <- post(appFor, callBody("echo"), standardHeaders)
      ok2      <- post(appFor, callBody("echo"), ("Mcp-Param-Message" -> "hi") :: standardHeaders)
    yield
      assertEquals(missing1._1, Status.BadRequest)
      assertEquals(ok1._1, Status.Ok)
      assertEquals(missing2._1, Status.BadRequest)
      assertEquals(ok2._1, Status.Ok)
