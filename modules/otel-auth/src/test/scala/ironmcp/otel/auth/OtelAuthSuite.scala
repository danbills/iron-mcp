package ironmcp
package otel
package auth

import cats.effect.IO
import io.circe.Decoder
import io.github.iltotore.iron.autoRefine
import io.opentelemetry.api.common.AttributeKey as JAttributeKey
import io.opentelemetry.sdk.OpenTelemetrySdk
import io.opentelemetry.sdk.metrics.SdkMeterProvider
import io.opentelemetry.sdk.testing.exporter.{InMemoryMetricReader, InMemorySpanExporter}
import io.opentelemetry.sdk.trace.SdkTracerProvider
import io.opentelemetry.sdk.trace.`export`.SimpleSpanProcessor
import ironmcp.auth.*
import ironmcp.http.McpHeaders
import ironmcp.otel.OtelHttp
import ironmcp.protocol.{Implementation, LatestProtocolVersion}
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{McpServer, McpTool, ToolSet}
import munit.CatsEffectSuite
import org.http4s.{Header, Headers, MediaType, Method, Request, Status}
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import org.typelevel.otel4s.oteljava.OtelJava

import java.nio.charset.StandardCharsets.UTF_8
import scala.jdk.CollectionConverters.*

class OtelAuthSuite extends CatsEffectSuite:

  final case class EmptyArgs(dummy: Option[String]) derives Decoder, JsonSchemaOf

  private def event(allowed: Boolean, reason: String) =
    AuthEvent(
      0L,
      allowed,
      reason,
      None,
      "tools/call",
      "tool:x",
      Some("alice"),
      Some("client-1"),
      Some("https://idp.example"),
      Some("jkt-1"),
      None,
      Set("a"),
      Set("a")
    )

  test("decisions are counted by outcome and reason"):
    for
      reader <- IO(InMemoryMetricReader.create())
      sdk    <- IO(OpenTelemetrySdk.builder().setMeterProvider(SdkMeterProvider.builder().registerMetricReader(reader).build()).build())
      otel   <- OtelJava.fromJOpenTelemetry[IO](sdk)
      meter  <- otel.meterProvider.get("test")
      tracer <- otel.tracerProvider.get("test")
      audit  <- OtelAuth.audit[IO](meter, tracer)
      _      <- audit.record(event(true, "ok"))
      _      <- audit.record(event(false, "audience"))
      _      <- audit.record(event(false, "audience"))
      data   <- IO(reader.collectAllMetrics().asScala.toList)
    yield
      val points = data.filter(_.getName == OtelAuth.Decisions).flatMap(_.getLongSumData.getPoints.asScala)
      val byReason = points.flatMap(p => p.getAttributes.asMap.asScala.collectFirst { case (k, v) if k.getKey == "mcp.auth.reason" => v.toString -> p.getValue }).toMap
      assertEquals(byReason.size, points.size, "every point carries mcp.auth.reason")
      assertEquals(byReason, Map("ok" -> 1L, "audience" -> 2L))

  test("OtelHttp.traceRequests captures mcp.auth.decision span events on early 401 and 403 responses"):
    val secret    = "otel-auth-test-secret-of-at-least-32-bytes".getBytes(UTF_8)
    val issuer    = "https://idp.example"
    val audience  = "http://localhost:5309/mcp"
    val resource  = ResourceIdentity.unsafe(audience)
    val tool      = McpTool[EmptyArgs]("secret_tool", "Needs scope.")(_ => IO.pure("ok")).requires("mcp:admin")
    val policy    = AuthPolicy.fromTools(tool)
    val config    = McpAuthServer.Config(resource, List(issuer), policy)
    val validator = TokenValidator.sharedSecret[IO](secret, TokenValidator.Config(issuer, audience, algorithms = Set(JwsAlgorithm.HS256)))
    val server    = McpServer[IO](Implementation("test", "1.0"), tools = Some(ToolSet.of(tool)))
    val now       = java.time.Instant.now().getEpochSecond
    val weakToken = Jwt.sign(
      JwsAlgorithm.HS256,
      new javax.crypto.spec.SecretKeySpec(secret, "HmacSHA256"),
      io.circe.JsonObject("typ" -> io.circe.Json.fromString("at+jwt")),
      io.circe.Json.obj(
        "iss"   -> io.circe.Json.fromString(issuer),
        "sub"   -> io.circe.Json.fromString("alice"),
        "aud"   -> io.circe.Json.fromString(audience),
        "exp"   -> io.circe.Json.fromLong(now + 300),
        "scope" -> io.circe.Json.fromString("mcp:read")
      )
    )
    val traceId = "44444444444444444444444444444444"
    val spanId  = "dddddddddddddddd"
    val body    = s"""{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"secret_tool","arguments":{},"_meta":{"io.modelcontextprotocol/protocolVersion":"$LatestProtocolVersion","clientCapabilities":{}}}}"""

    def req(token: Option[String]) =
      val base = List(
        Header.Raw(CIString("Host"), "localhost:5309"),
        Header.Raw(CIString("MCP-Protocol-Version"), LatestProtocolVersion),
        Header.Raw(CIString("Mcp-Method"), "tools/call"),
        Header.Raw(CIString("Mcp-Name"), McpHeaders.encode("secret_tool")),
        Header.Raw(CIString("traceparent"), s"00-$traceId-$spanId-01")
      ) ++ token.map(t => Header.Raw(CIString("Authorization"), s"Bearer $t"))
      Request[IO](Method.POST, uri"/mcp", headers = Headers(base))
        .withEntity(body)
        .withContentType(`Content-Type`(MediaType.application.json))

    for
      spanExporter <- IO(InMemorySpanExporter.create())
      metricReader <- IO(InMemoryMetricReader.create())
      sdk <- IO(
        OpenTelemetrySdk
          .builder()
          .setTracerProvider(SdkTracerProvider.builder().addSpanProcessor(SimpleSpanProcessor.create(spanExporter)).build())
          .setMeterProvider(SdkMeterProvider.builder().registerMetricReader(metricReader).build())
          .build()
      )
      otel   <- OtelJava.fromJOpenTelemetry[IO](sdk)
      meter  <- otel.meterProvider.get("test")
      tracer <- otel.tracerProvider.get("test")
      audit  <- OtelAuth.audit[IO](meter, tracer)
      routes  = McpAuthServer.routesFor(validator, config, audit)((_, _) => IO.pure(Right(server)))
      app     = OtelHttp.traceRequests(tracer)(routes).orNotFound
      r401   <- app.run(req(None))
      r403   <- app.run(req(Some(weakToken)))
      spans   = spanExporter.getFinishedSpanItems.asScala.toList
    yield
      assertEquals(r401.status, Status.Unauthorized)
      assertEquals(r403.status, Status.Forbidden)
      assertEquals(spans.size, 2)
      assert(spans.forall(_.getTraceId == traceId))
      assert(spans.forall(_.getParentSpanId == spanId))
      assert(spans.forall(_.getKind.name() == "SERVER"))

      val s401 = spans.find(_.getAttributes.get(JAttributeKey.longKey("http.response.status_code")) == 401L).getOrElse(fail("missing 401 span"))
      val s403 = spans.find(_.getAttributes.get(JAttributeKey.longKey("http.response.status_code")) == 403L).getOrElse(fail("missing 403 span"))
      assertEquals(s401.getEvents.asScala.map(_.getName).toList, List("mcp.auth.decision"))
      assertEquals(s401.getEvents.get(0).getAttributes.get(JAttributeKey.booleanKey("mcp.auth.allowed")), java.lang.Boolean.FALSE)
      assertEquals(s401.getEvents.get(0).getAttributes.get(JAttributeKey.stringKey("mcp.auth.reason")), "missing_token")

      assertEquals(s403.getEvents.asScala.map(_.getName).toList, List("mcp.auth.decision"))
      assertEquals(s403.getEvents.get(0).getAttributes.get(JAttributeKey.booleanKey("mcp.auth.allowed")), java.lang.Boolean.FALSE)
      assertEquals(s403.getEvents.get(0).getAttributes.get(JAttributeKey.stringKey("mcp.auth.reason")), "insufficient_scope")
      assertEquals(s403.getEvents.get(0).getAttributes.get(JAttributeKey.stringKey("enduser.id")), "alice")
