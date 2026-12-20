package ironmcp
package apps

import cats.Show
import cats.effect.IO
import io.circe.{Json, JsonObject, parser}
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.client.*
import ironmcp.protocol.*
import ironmcp.server.*
import munit.CatsEffectSuite

class TraceAppSuite extends CatsEffectSuite:

  private def textOf(res: CallToolResult): String =
    res.content.collect { case ContentBlock.Text(t, _, _) => t }.mkString

  private def seededRecorder: IO[TraceRecorder[IO]] =
    for
      rec <- TraceRecorder.inMemory[IO]("demo", "0.1.0")
      _ <- rec.record(
        TraceSpan(
          "0".repeat(32),
          "1".repeat(16),
          None,
          "tools/call ping",
          "tools/call",
          Some("ping"),
          1_000_000_000L,
          5_000_000L,
          TraceStatus.Ok,
          Map("mcp.method" -> Json.fromString("tools/call"), "optional" -> Json.Null)
        )
      )
    yield rec

  private def clientFor(rec: TraceRecorder[IO]): IO[McpClient[IO]] =
    val server = McpServer[IO](
      Implementation("demo", "0.1.0"),
      tools = Some(ToolSet.of(TraceApp.tool(rec)))
    )
    McpClient[IO](ClientTransport.inProcess(server))

  private def callTrace(client: McpClient[IO], args: JsonObject = JsonObject.empty): IO[CallToolResult] =
    client.callTool("server_trace", args).map {
      case r: CallToolResult => r
      case other             => fail(s"unexpected tool result: $other")
    }

  test("TraceApp builds TraceReport with Perfetto and OTLP JSON from TraceRecorder"):
    for
      rec  <- seededRecorder
      snap <- rec.snapshot
      rep   = TraceApp.buildReport(snap)
      tool  = TraceApp.tool(rec)
    yield
      assertEquals(rep.spanCount, 1)
      assertEquals(rep.errorCount, 0)
      assertEquals(rep.p50Ms, 5.0)
      val spanJson = rep.spans.head.asJson
      assert(spanJson.hcursor.downField("parentSpanId").failed, s"expected parentSpanId omitted, got $spanJson")
      assert(spanJson.hcursor.downField("errorMessage").failed, s"expected errorMessage omitted, got $spanJson")
      assertEquals(spanJson.hcursor.downField("attributes").downField("optional").focus, Some(Json.Null))
      assertEquals(tool.definition.name: String, "server_trace")
      assert(tool.definition.outputSchema.isDefined, "expected TraceReport outputSchema to be preserved")
      assert(TraceApp.html.contains("Waterfall Timeline"))
      assertEquals(TraceApp.resource.meta.permissions, Some(UiPermissions.clipboardWrite))
      assert(TraceApp.html.contains("res.hostContext.toolInfo.tool.name"))
      assert(!TraceApp.html.contains("params.toolName"))

  test("TraceApp.tool honors TraceArgs(format) while keeping structuredContent as TraceReport"):
    for
      rec        <- seededRecorder
      snap       <- rec.snapshot
      rep         = TraceApp.buildReport(snap)
      c          <- clientFor(rec)
      defaultRes <- callTrace(c)
      summaryRes <- callTrace(c, JsonObject("format" -> Json.fromString(" Summary ")))
      perfRes    <- callTrace(c, JsonObject("format" -> Json.fromString("perfetto")))
      otlpRes    <- callTrace(c, JsonObject("format" -> Json.fromString("otlp")))
      rawRes     <- callTrace(c, JsonObject("format" -> Json.fromString("raw")))
      jsonRes    <- callTrace(c, JsonObject("format" -> Json.fromString("json")))
      badRes     <- callTrace(c, JsonObject("format" -> Json.fromString("xml")))
    yield
      val expectedSummary = Show[TraceApp.TraceReport].show(rep)
      assertEquals(defaultRes.isError, Some(false))
      assertEquals(textOf(defaultRes), expectedSummary)
      assertEquals(defaultRes.structuredContent.flatMap(_.apply("serviceName")), Some(Json.fromString("demo")))
      assertEquals(defaultRes.structuredContent.flatMap(_.apply("spanCount")), Some(Json.fromInt(1)))

      assertEquals(summaryRes.isError, Some(false))
      assertEquals(textOf(summaryRes), expectedSummary)
      assertEquals(summaryRes.structuredContent, defaultRes.structuredContent)

      assertEquals(perfRes.isError, Some(false))
      assertEquals(textOf(perfRes), TraceRenderer.render(snap, TraceFormat.Perfetto))
      assert(parser.parse(textOf(perfRes)).isRight, "perfetto output must be valid JSON")
      assertEquals(perfRes.structuredContent, defaultRes.structuredContent)

      assertEquals(otlpRes.isError, Some(false))
      assertEquals(textOf(otlpRes), TraceRenderer.render(snap, TraceFormat.OtlpJson))
      assert(parser.parse(textOf(otlpRes)).isRight, "otlp output must be valid JSON")
      assertEquals(otlpRes.structuredContent, defaultRes.structuredContent)

      assertEquals(rawRes.isError, Some(false))
      assertEquals(textOf(rawRes), rep.asJson.spaces2)
      assert(parser.parse(textOf(rawRes)).isRight, "raw output must be valid JSON")
      assertEquals(rawRes.structuredContent, defaultRes.structuredContent)

      assertEquals(jsonRes.isError, Some(false))
      assertEquals(textOf(jsonRes), rep.asJson.spaces2)
      assertEquals(jsonRes.structuredContent, defaultRes.structuredContent)

      assertEquals(badRes.isError, Some(true))
      assert(textOf(badRes).contains("Unknown trace format 'xml'"), s"unexpected error text: ${textOf(badRes)}")
      assertEquals(badRes.structuredContent, None)

  test("TraceApp.html removes stale dags check, guards document.body, and catches refresh errors"):
    val html = TraceApp.html
    assert(!html.contains("""startsWith("dags")"""), "stale dags method check should be removed")
    assert(!html.contains(".wf-bar.dag"), "stale .wf-bar.dag CSS class should be removed")
    assert(html.contains("if (document.body) new ResizeObserver(reportSize).observe(document.body);"), "document.body must be null-checked before ResizeObserver.observe")
    assert(!html.contains("\n  new ResizeObserver(reportSize).observe(document.body);"), "unguarded ResizeObserver.observe must not remain")
    val refreshIdx = html.indexOf("""getElementById("refreshBtn")""")
    assert(refreshIdx >= 0, "refreshBtn handler missing")
    val refreshBlock = html.slice(refreshIdx, math.min(html.length, refreshIdx + 400))
    assert(refreshBlock.contains(".catch("), s"refreshBtn RPC call must have .catch error handling: $refreshBlock")
