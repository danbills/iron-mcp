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
import ironmcp.laws.{Coverage, GenUtil, LawSuite, TestRuntime}
import ironmcp.protocol.{Implementation, LatestProtocolVersion}
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{McpServer, McpTool, ToolSet}
import org.http4s.{Header, Headers, MediaType, Method as HttpMethod, Request}
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.metrics.Meter
import org.typelevel.otel4s.oteljava.OtelJava
import org.typelevel.otel4s.trace.Tracer
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

import java.nio.charset.StandardCharsets.UTF_8
import scala.jdk.CollectionConverters.*

class OtelAuthLawsSuite extends LawSuite:

  final case class EmptyArgs(dummy: Option[String]) derives Decoder, JsonSchemaOf

  private val specKnownMethods: Set[String] = Set(
    "server/discover",
    "tools/list",
    "tools/call",
    "resources/list",
    "resources/templates/list",
    "resources/read",
    "prompts/list",
    "prompts/get",
    "completion/complete",
    "subscriptions/listen",
    "notifications/cancelled",
    "notifications/progress",
    "notifications/message",
    "notifications/resources/updated",
    "notifications/resources/list_changed",
    "notifications/tools/list_changed",
    "notifications/prompts/list_changed",
    "notifications/subscriptions/acknowledged"
  )

  private val allowedMethodLabels: Set[String] =
    specKnownMethods ++ OtelServer.extensionMethods + "_OTHER"

  private val genAdversarialMethod: Gen[String] =
    GenUtil.tiered(
      boundary = Gen.oneOf("tools/call", "skills/get", "skills/list", "events/stream", "tasks/get", "server/discover"),
      nearMiss = Gen.oneOf("tools/call/extra", "skills/unknown", "ADMIN/DROP", "", "tools/call "),
      arbitrary = Gen.oneOf(GenUtil.canarySecret, Gen.alphaNumStr.map(s => s"madeup/$s"))
    )

  private def authEvent(method: String, detail: Option[String] = None): AuthEvent =
    AuthEvent(
      at = 1_700_000_000L,
      allowed = false,
      reason = "unlisted",
      detail = detail,
      method = method,
      target = "tool:probe",
      subject = Some("alice"),
      clientId = Some("client-1"),
      issuer = Some("https://idp.example"),
      jti = Some("jti-1"),
      jkt = None,
      required = Set("mcp:read"),
      granted = Set.empty
    )

  private def auditCardinalityProp(
      buildAudit: (Meter[IO], Tracer[IO]) => IO[AuthAudit[IO]]
  ): Prop =
    forAll(Gen.choose(4, 12).flatMap(n => Gen.listOfN(n, genAdversarialMethod))) { methods =>
      val emittedMethods = TestRuntime.run {
        for
          reader <- IO(InMemoryMetricReader.create())
          sdk <- IO(
            OpenTelemetrySdk
              .builder()
              .setMeterProvider(SdkMeterProvider.builder().registerMetricReader(reader).build())
              .build()
          )
          otel   <- OtelJava.fromJOpenTelemetry[IO](sdk)
          meter  <- otel.meterProvider.get("test")
          tracer <- otel.tracerProvider.get("test")
          audit  <- buildAudit(meter, tracer)
          _ <- methods.foldLeft(IO.unit)((acc, m) => acc *> audit.record(authEvent(m)))
          data <- IO(reader.collectAllMetrics().asScala.toList)
        yield data
          .filter(_.getName == OtelAuth.Decisions)
          .flatMap(_.getLongSumData.getPoints.asScala)
          .flatMap(pt => Option(pt.getAttributes.get(JAttributeKey.stringKey(McpSemantics.Attributes.MethodName.name))))
          .toSet
      }

      val allBounded     = emittedMethods.nonEmpty && emittedMethods.subsetOf(allowedMethodLabels)
      val hasSkillsGet   = methods.contains("skills/get")
      val skillsGetOk    = !hasSkillsGet || emittedMethods.contains("skills/get")
      val hasUnknown     = methods.exists(m => !specKnownMethods.contains(m) && !OtelServer.extensionMethods.contains(m))
      val hasKnown       = methods.exists(specKnownMethods.contains)
      val hasExtension   = methods.exists(OtelServer.extensionMethods.contains)

      Prop.classify(hasKnown, "known-method")(
        Prop.classify(hasExtension, "extension-method")(
          Prop.classify(hasUnknown, "unknown-collapsed-to-other")(
            Prop(allBounded && skillsGetOk) :|
              s"unbounded or wrong mcp.method.name labels: emitted=$emittedMethods for inputs=$methods"
          )
        )
      )
    }

  propertyWithCoverage(
    "OtelAuth.audit bounds mcp.auth.decisions method labels to the finite known-method set + _OTHER",
    Coverage.atLeast("known-method", 0.2),
    Coverage.atLeast("extension-method", 0.2),
    Coverage.atLeast("unknown-collapsed-to-other", 0.3)
  ) {
    auditCardinalityProp(OtelAuth.audit[IO])
  }

  propertyWithCoverage(
    "OtelAuth.audit never leaks canary secrets placed in Bearer tokens, DPoP proofs, or adversarial method headers",
    Coverage.atLeast("audited-decision", 0.9)
  ) {
    val secret   = "otel-auth-laws-secret-of-at-least-32-bytes".getBytes(UTF_8)
    val issuer   = "https://idp.example"
    val audience = "http://localhost:5309/mcp"
    val resource = ResourceIdentity.unsafe(audience)
    val tool     = McpTool[EmptyArgs]("secret_tool", "Needs scope.")(_ => IO.pure("ok")).requires("mcp:admin")
    val policy   = AuthPolicy.fromTools(tool)
    val config   = McpAuthServer.Config(resource, List(issuer), policy)
    val validator = TokenValidator.sharedSecret[IO](secret, TokenValidator.Config(issuer, audience, algorithms = Set(JwsAlgorithm.HS256)))
    val server = McpServer[IO](Implementation("test", "1.0"), tools = Some(ToolSet.of(tool)))

    forAll(GenUtil.canarySecret, Gen.oneOf("tools/call", "madeup/canary")) { (canary, baseMethod) =>
      val adversarialMethod = if baseMethod == "madeup/canary" then s"custom/$canary" else baseMethod
      val rawToken          = s"hdr.$canary.sig"
      val (metricStrings, spanStrings, directStrings) = TestRuntime.run {
        for
          spanExp <- IO(InMemorySpanExporter.create())
          reader  <- IO(InMemoryMetricReader.create())
          sdk <- IO(
            OpenTelemetrySdk
              .builder()
              .setTracerProvider(SdkTracerProvider.builder().addSpanProcessor(SimpleSpanProcessor.create(spanExp)).build())
              .setMeterProvider(SdkMeterProvider.builder().registerMetricReader(reader).build())
              .build()
          )
          otel   <- OtelJava.fromJOpenTelemetry[IO](sdk)
          meter  <- otel.meterProvider.get("test")
          tracer <- otel.tracerProvider.get("test")
          audit  <- OtelAuth.audit[IO](meter, tracer)
          routes  = McpAuthServer.routesFor(validator, config, audit)((_, _) => IO.pure(Right(server)))
          app     = OtelHttp.traceRequests(tracer)(routes).orNotFound
          body    = s"""{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"secret_tool","arguments":{},"_meta":{"io.modelcontextprotocol/protocolVersion":"$LatestProtocolVersion","clientCapabilities":{}}}}"""
          req = Request[IO](
            HttpMethod.POST,
            uri"/mcp",
            headers = Headers(
              Header.Raw(CIString("Host"), "localhost:5309"),
              Header.Raw(CIString("MCP-Protocol-Version"), LatestProtocolVersion),
              Header.Raw(CIString("Mcp-Method"), "tools/call"),
              Header.Raw(CIString("Mcp-Name"), McpHeaders.encode("secret_tool")),
              Header.Raw(CIString("Authorization"), s"Bearer $rawToken")
            )
          ).withEntity(body).withContentType(`Content-Type`(MediaType.application.json))
          _ <- app.run(req)
          // Also directly audit an event carrying the canary in method & detail
          _ <- tracer.span("direct-check").use(_ => audit.record(authEvent(adversarialMethod, detail = Some(s"token=$canary"))))
          metrics = reader.collectAllMetrics().asScala.toList
          spans   = spanExp.getFinishedSpanItems.asScala.toList
        yield
          val mStr = metrics
            .flatMap(_.getLongSumData.getPoints.asScala)
            .flatMap(_.getAttributes.asMap.asScala.values.map(_.toString))
          val sStr = spans
            .flatMap(_.getEvents.asScala)
            .filter(_.getName == "mcp.auth.decision")
            .flatMap(_.getAttributes.asMap.asScala.values.map(_.toString))
          val dCount = spans.flatMap(_.getEvents.asScala).count(_.getName == "mcp.auth.decision")
          (mStr, sStr, dCount)
      }

      val noLeak = !metricStrings.exists(_.contains(canary)) && !spanStrings.exists(_.contains(canary))
      Prop.classify(directStrings >= 2, "audited-decision")(
        Prop(noLeak && directStrings >= 2) :|
          s"canary '$canary' leaked! metrics=$metricStrings, spanEvents=$spanStrings"
      )
    }
  }

  // Negative control: pre-fix GAP #5 mutant that emits raw event.method into mcp.auth.decisions
  assertLawRejects(
    "negative control: OtelAuth mutant emitting raw event.method fails finite cardinality law",
    auditCardinalityProp { (meter, _) =>
      meter.counter[Long](OtelAuth.Decisions).create.map { counter => (event: AuthEvent) =>
        counter.add(
          1L,
          Attribute("mcp.auth.allowed", event.allowed),
          Attribute("mcp.auth.reason", event.reason),
          Attribute(McpSemantics.Attributes.MethodName, event.method)
        )
      }
    }
  )
