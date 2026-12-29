package ironmcp
package otel

import cats.effect.IO
import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.opentelemetry.api.common.AttributeKey as JAttributeKey
import io.opentelemetry.sdk.OpenTelemetrySdk
import io.opentelemetry.sdk.metrics.SdkMeterProvider
import io.opentelemetry.sdk.testing.exporter.{InMemoryMetricReader, InMemorySpanExporter}
import io.opentelemetry.sdk.trace.SdkTracerProvider
import io.opentelemetry.sdk.trace.`export`.SimpleSpanProcessor
import ironmcp.laws.{AlgebraicLaws, Coverage, GenUtil, LawSuite, Laws, TestRuntime}
import ironmcp.protocol.*
import ironmcp.server.ServerHandler
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll
import org.typelevel.otel4s.oteljava.OtelJava
import org.typelevel.otel4s.trace.{SpanContext, TraceFlags, TraceState}
import scodec.bits.ByteVector

import scala.jdk.CollectionConverters.*

class OtelLawsSuite extends LawSuite:

  // --- 1. DudDetector bounded join-semilattice ---

  private val probeTools: List[String] = List("search", "fetch", "calc")
  private val probeResults: List[CallToolResult] = List(
    CallToolResult(Nil),
    CallToolResult(List(ContentBlock.Text("(no matches)"))),
    CallToolResult(List(ContentBlock.Text("ok"))),
    CallToolResult(List(ContentBlock.Image("YWJj", "image/png")))
  )
  private val probeDomain: List[(String, CallToolResult)] =
    for
      t <- probeTools
      r <- probeResults
    yield (t, r)

  private def extEq(a: DudDetector, b: DudDetector): Boolean =
    probeDomain.forall { case (t, r) => a.isDud(t, r) == b.isDud(t, r) }

  private val genDudDetector: Gen[DudDetector] =
    for
      mask <- Gen.listOfN(probeDomain.size, Gen.oneOf(true, false))
      hits  = probeDomain.zip(mask).collect { case (pair, true) => pair }.toSet
    yield DudDetector((t, r) => hits.contains((t, r)))

  private given Shrink[DudDetector] = Shrink.shrinkAny

  checkLaws(
    AlgebraicLaws.boundedJoinSemilattice(
      name = "DudDetector.orElse",
      gen = genDudDetector,
      bottom = DudDetector.never,
      top = DudDetector.always,
      eqv = extEq
    )(_.orElse(_))
  )

  propertyWithCoverage(
    "DudDetector.matching isolates strictly to its target tool",
    Coverage.atLeast("target-hit", 0.08),
    Coverage.atLeast("other-tool-ignored", 0.25)
  ) {
    val genTool = Gen.oneOf("alpha", "beta", "gamma")
    forAll(genTool, Gen.oneOf(true, false), Gen.oneOf(true, false)) { (target, matchSame, predResult) =>
      val actual   = if matchSame then target else if target == "alpha" then "beta" else "alpha"
      val det      = DudDetector.matching(target)(_ => predResult)
      val out      = det.isDud(actual, CallToolResult(Nil))
      val expected = (actual == target) && predResult
      Prop.classify(actual == target && predResult, "target-hit")(
        Prop.classify(actual != target, "other-tool-ignored")(
          Prop(out == expected) :| s"matching($target)($predResult) on $actual returned $out"
        )
      )
    }
  }

  // --- 2. ErrorLadder totality & priority ordering ---

  private enum LadderCase(val label: String, val expected: ErrorRung):
    case ProtocolFailure(err: JsonRpcError, isErrorPayload: Boolean)
        extends LadderCase("protocol", ErrorRung.Protocol)
    case ThrownException(msg: String)
        extends LadderCase("exception", ErrorRung.ToolError)
    case ToolIsError(alsoInputRequired: Boolean, alsoDud: Boolean)
        extends LadderCase("tool-isError", ErrorRung.ToolError)
    case InputRequired(alsoDud: Boolean)
        extends LadderCase("input-required", ErrorRung.Ok)
    case DudContent(tool: String)
        extends LadderCase("dud-suspect", ErrorRung.DudSuspect)
    case HealthyContent(tool: String, text: String)
        extends LadderCase("ok", ErrorRung.Ok)

  private val genLadderCase: Gen[LadderCase] =
    Gen.oneOf(
      Gen
        .oneOf(ErrorCode.InvalidParams, ErrorCode.MethodNotFound, ErrorCode.InternalError)
        .flatMap(code => Gen.oneOf(true, false).map(f => LadderCase.ProtocolFailure(JsonRpcError(code, "err"), f))),
      Gen.alphaNumStr.map(LadderCase.ThrownException.apply),
      Gen.zip(Gen.oneOf(true, false), Gen.oneOf(true, false)).map { case (ir, d) => LadderCase.ToolIsError(ir, d) },
      Gen.oneOf(true, false).map(LadderCase.InputRequired.apply),
      Gen.oneOf("search", "query").map(LadderCase.DudContent.apply),
      Gen.zip(Gen.oneOf("search", "query"), Gen.alphaNumStr.suchThat(_.nonEmpty)).map { case (t, s) =>
        LadderCase.HealthyContent(t, s)
      }
    )

  private given Shrink[LadderCase] = Shrink.shrinkAny

  private def outcomeFor(c: LadderCase): (Either[Throwable, Option[JsonRpcMessage]], Option[String], DudDetector) =
    c match
      case LadderCase.ProtocolFailure(err, _) =>
        (Right(Some(JsonRpcMessage.Failure(Some(RequestId.Num(1L)), err))), Some("search"), DudDetector.always)
      case LadderCase.ThrownException(msg) =>
        (Left(new RuntimeException(msg)), Some("search"), DudDetector.always)
      case LadderCase.ToolIsError(alsoInputRequired, alsoDud) =>
        val base = JsonObject(
          "content" -> Json.arr(if alsoDud then Json.obj("type" -> Json.fromString("text"), "text" -> Json.fromString("(no matches)")) else Json.obj("type" -> Json.fromString("text"), "text" -> Json.fromString("boom"))),
          "isError" -> Json.True
        )
        val obj = if alsoInputRequired then base.add("resultType", Json.fromString("input_required")) else base
        (Right(Some(JsonRpcMessage.Success(RequestId.Num(1L), Json.fromJsonObject(obj)))), Some("search"), DudDetector.always)
      case LadderCase.InputRequired(alsoDud) =>
        val content = if alsoDud then Json.arr() else Json.arr(Json.obj("type" -> Json.fromString("text"), "text" -> Json.fromString("need input")))
        val obj = JsonObject(
          "resultType" -> Json.fromString("input_required"),
          "content"    -> content
        )
        (Right(Some(JsonRpcMessage.Success(RequestId.Num(1L), Json.fromJsonObject(obj)))), Some("search"), DudDetector.always)
      case LadderCase.DudContent(tool) =>
        val obj = JsonObject("content" -> Json.arr(Json.obj("type" -> Json.fromString("text"), "text" -> Json.fromString("(no matches)"))))
        (Right(Some(JsonRpcMessage.Success(RequestId.Num(1L), Json.fromJsonObject(obj)))), Some(tool), DudDetector.default)
      case LadderCase.HealthyContent(tool, text) =>
        val obj = JsonObject("content" -> Json.arr(Json.obj("type" -> Json.fromString("text"), "text" -> Json.fromString(s"data:$text"))))
        (Right(Some(JsonRpcMessage.Success(RequestId.Num(1L), Json.fromJsonObject(obj)))), Some(tool), DudDetector.default)

  private def errorLadderProp(
      classify: (Either[Throwable, Option[JsonRpcMessage]], Option[String], DudDetector) => ErrorRung
  ): Prop =
    forAll(genLadderCase) { c =>
      val (outcome, tool, det) = outcomeFor(c)
      val actual               = classify(outcome, tool, det)
      Laws.tag(c.label)(
        Prop(actual == c.expected) :| s"case=$c: expected ${c.expected}, got $actual"
      )
    }

  propertyWithCoverage(
    "ErrorLadder.classify is total and enforces priority Protocol > ToolError > Ok(input_required) > DudSuspect > Ok",
    Coverage.hit("protocol", 2),
    Coverage.hit("exception", 2),
    Coverage.hit("tool-isError", 2),
    Coverage.hit("input-required", 2),
    Coverage.hit("dud-suspect", 2),
    Coverage.hit("ok", 2)
  ) {
    errorLadderProp(ErrorLadder.classify)
  }

  propertyWithCoverage(
    "OtelServer Left(ex) never emits client-supplied tool names to mcp.tool.calls when knownTools is empty",
    Coverage.atLeast("sanitized-to-unknown", 0.9)
  ) {
    forAll(GenUtil.canarySecret) { toolName =>
      val throwingHandler = new ServerHandler[IO]:
        def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] =
          IO.raiseError(new RuntimeException("handler exploded"))
        def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
          handle(message)

      val observedToolNames = TestRuntime.run {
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
          otelJava  <- OtelJava.fromJOpenTelemetry[IO](sdk)
          telemetry <- McpTelemetry.fromOtelJava[IO](otelJava)
          otelSrv    = new OtelServer[IO](throwingHandler, telemetry)
          req = JsonRpcMessage.Request(
            RequestId.Num(1L),
            "tools/call",
            Some(
              Json.obj(
                "name"      -> Json.fromString(toolName),
                "arguments" -> Json.obj(),
                "_meta" -> Json.obj(
                  ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
                  ReservedMeta.ClientCapabilities -> Json.obj()
                )
              )
            )
          )
          _ <- otelSrv.handleRecovering(req)
          metrics = reader.collectAllMetrics().asScala.toList
        yield metrics
          .filter(_.getName == McpSemantics.Metrics.ToolCalls)
          .flatMap(_.getLongSumData.getPoints.asScala)
          .flatMap(pt => Option(pt.getAttributes.get(JAttributeKey.stringKey(McpSemantics.Attributes.ToolName.name))))
      }

      val allUnknown = observedToolNames.nonEmpty && observedToolNames.forall(_ == "unknown") && !observedToolNames.contains(toolName)
      Prop.classify(allUnknown, "sanitized-to-unknown")(
        Prop(allUnknown) :| s"expected only 'unknown' in mcp.tool.calls, got $observedToolNames for tool=$toolName"
      )
    }
  }

  // --- 3. CostHistogram laws ---

  private val genTextBlock: Gen[ContentBlock.Text] =
    Gen.choose(0, 64).flatMap(n => Gen.listOfN(n, Gen.asciiPrintableChar).map(cs => ContentBlock.Text(cs.mkString)))

  private val genNonTextBlock: Gen[ContentBlock] =
    Gen.oneOf(
      Gen.const(ContentBlock.Image("YWJjZA==", "image/png")),
      Gen.const(ContentBlock.Audio("YWJjZA==", "audio/wav")),
      Gen.const(ContentBlock.Embedded(ResourceContents.Text("file:///a.txt", "embedded-text", Some("text/plain")))),
      Gen.const(ContentBlock.Link(Resource("file:///b.txt", "b.txt")))
    )

  private val genMixedBlocks: Gen[List[ContentBlock]] =
    Gen.listOf(Gen.frequency(2 -> genTextBlock, 2 -> genNonTextBlock))

  propertyWithCoverage(
    "CostHistogram.toolResultTokens is non-negative, exact chars/4, monotone on text, and invariant to non-text blocks",
    Coverage.atLeast("has-text", 0.3),
    Coverage.atLeast("has-non-text", 0.3)
  ) {
    forAll(genMixedBlocks, genTextBlock, genNonTextBlock) { (blocks, extraText, extraNonText) =>
      val base    = CallToolResult(blocks)
      val tokens  = CostHistogram.toolResultTokens(base)
      val expectedChars = blocks.collect { case ContentBlock.Text(t, _, _) => (t: String).length.toLong }.sum
      val withText      = CostHistogram.toolResultTokens(CallToolResult(blocks :+ extraText))
      val withNonText   = CostHistogram.toolResultTokens(CallToolResult(blocks :+ extraNonText))
      val hasText       = blocks.exists { case _: ContentBlock.Text => true; case _ => false }
      val hasNonText    = blocks.exists { case _: ContentBlock.Text => false; case _ => true }

      Prop.classify(hasText, "has-text")(
        Prop.classify(hasNonText, "has-non-text")(
          Prop(
            tokens >= 0L &&
              tokens == expectedChars / 4L &&
              withText >= tokens &&
              withNonText == tokens
          ) :| s"tokens=$tokens, expected=${expectedChars / 4L}, withText=$withText, withNonText=$withNonText"
        )
      )
    }
  }

  private val genTool: Gen[Tool] =
    for
      name <- Gen.choose(1, 16).flatMap(n => Gen.listOfN(n, Gen.alphaLowerChar).map(_.mkString.refineUnsafe[ToolNameC]))
      desc <- Gen.option(Gen.choose(1, 40).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString.refineUnsafe[io.github.iltotore.iron.constraint.all.Not[io.github.iltotore.iron.constraint.all.Empty]])))
    yield Tool(name = name, inputSchema = ObjectSchema.empty, description = desc)

  propertyWithCoverage(
    "CostHistogram.toolsListTokens is non-negative and monotone when adding tools",
    Coverage.atLeast("non-empty-list", 0.5)
  ) {
    forAll(Gen.choose(0, 8).flatMap(n => Gen.listOfN(n, genTool)), genTool) { (tools, extra) =>
      val list1 = ListToolsResult(tools, 60000L, CacheScope.`public`, None)
      val list2 = ListToolsResult(tools :+ extra, 60000L, CacheScope.`public`, None)
      val t1    = CostHistogram.toolsListTokens(list1)
      val t2    = CostHistogram.toolsListTokens(list2)
      Prop.classify(tools.nonEmpty, "non-empty-list")(
        Prop(t1 >= 0L && t2 >= t1) :| s"t1=$t1, t2=$t2"
      )
    }
  }

  // --- 4. TraceContext laws ---

  private val hexChars: IndexedSeq[Char] = "0123456789abcdef".toIndexedSeq

  private def genNonZeroHex(len: Int): Gen[String] =
    Gen.listOfN(len, Gen.oneOf(hexChars)).map(_.mkString).suchThat(_.exists(_ != '0'))

  private val genTraceStateEntry: Gen[(String, String)] =
    for
      k <- Gen.choose(1, 8).flatMap(n => Gen.listOfN(n, Gen.alphaLowerChar).map(_.mkString))
      v <- Gen.choose(1, 8).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))
    yield k -> v

  private val genSpanContext: Gen[SpanContext] =
    for
      tidHex  <- genNonZeroHex(32)
      sidHex  <- genNonZeroHex(16)
      sampled <- Gen.oneOf(true, false)
      entries <- Gen.choose(0, 3).flatMap(n => Gen.listOfN(n, genTraceStateEntry))
    yield
      val flags = if sampled then TraceFlags.Sampled else TraceFlags.Default
      val state = entries.foldLeft(TraceState.empty) { case (acc, (k, v)) => acc.updated(k, v) }
      SpanContext(ByteVector.fromValidHex(tidHex), ByteVector.fromValidHex(sidHex), flags, state, remote = true)

  private given Shrink[SpanContext] = Shrink.shrinkAny

  propertyWithCoverage(
    "TraceContext renderTraceParent/parseTraceParent round-trips valid SpanContexts",
    Coverage.atLeast("sampled", 0.25),
    Coverage.atLeast("unsampled", 0.25),
    Coverage.atLeast("with-tracestate", 0.3)
  ) {
    forAll(genSpanContext) { ctx =>
      val parent = TraceContext.renderTraceParent(ctx)
      val state  = TraceContext.renderTraceState(ctx)
      val parsed = TraceContext.parseTraceParent(parent, state)
      Prop.classify(ctx.isSampled, "sampled", "unsampled")(
        Prop.classify(state.isDefined, "with-tracestate")(
          Prop(
            parsed.exists(p =>
              p.traceIdHex == ctx.traceIdHex &&
                p.spanIdHex == ctx.spanIdHex &&
                p.traceFlags == ctx.traceFlags &&
                p.traceState.asMap == ctx.traceState.asMap &&
                p.isRemote
            )
          ) :| s"round-trip failed for parent=$parent state=$state -> $parsed"
        )
      )
    }
  }

  propertyWithCoverage(
    "TraceContext.parseTraceParent rejects all-zero IDs, wrong versions, wrong lengths, and non-hex",
    Coverage.atLeast("zero-trace", 0.04),
    Coverage.atLeast("zero-span", 0.04),
    Coverage.atLeast("bad-version", 0.04),
    Coverage.atLeast("bad-length", 0.04),
    Coverage.atLeast("non-hex", 0.04)
  ) {
    val validT = "4bf92f3577b34da6a3ce929d0e0e4736"
    val validS = "00f067aa0ba902b7"
    val genBad: Gen[(String, String)] = Gen.oneOf(
      Gen.const("zero-trace" -> s"00-${"0" * 32}-$validS-01"),
      Gen.const("zero-span" -> s"00-$validT-${"0" * 16}-01"),
      Gen.oneOf("01", "ff", "0", "000").map(v => "bad-version" -> s"$v-$validT-$validS-01"),
      Gen.oneOf(s"00-abcd-$validS-01", s"00-$validT-abcd-01", s"00-$validT-$validS-1", s"00-$validT-$validS"),
      Gen.oneOf(s"00-${"g" * 32}-$validS-01", s"00-$validT-${"z" * 16}-01", s"00-$validT-$validS-zz")
    ).map {
      case pair @ ("zero-trace" | "zero-span" | "bad-version", _) => pair
      case s: String if s.contains('g') || s.contains('z')        => "non-hex" -> s
      case s: String                                              => "bad-length" -> s
      case other                                                  => "bad-length" -> other.toString
    }
    forAll(genBad) { case (kind, header) =>
      Laws.tag(kind)(
        Prop(TraceContext.parseTraceParent(header).isEmpty) :| s"expected None for $kind: '$header'"
      )
    }
  }

  propertyWithCoverage(
    "TraceContext.injectMeta/fromMeta round-trips SpanContext and preserves all unrelated _meta keys",
    Coverage.atLeast("has-extra-keys", 0.4)
  ) {
    val genExtraMeta: Gen[JsonObject] =
      for
        n <- Gen.choose(0, 5)
        pairs <- Gen.listOfN(
                   n,
                   for
                     k <- Gen.alphaLowerStr.suchThat(s => s.nonEmpty && s != "traceparent" && s != "tracestate")
                     v <- Gen.alphaNumStr
                   yield k -> Json.fromString(v)
                 )
      yield JsonObject.fromIterable(pairs)

    forAll(genSpanContext, genExtraMeta) { (ctx, extra) =>
      val injected  = TraceContext.injectMeta(ctx, extra)
      val params    = Some(Json.obj("_meta" -> Json.fromJsonObject(injected)))
      val extracted = TraceContext.fromMeta(params)
      val preserved = extra.toList.forall { case (k, v) => injected(k).contains(v) }
      Prop.classify(extra.nonEmpty, "has-extra-keys")(
        Prop(
          preserved &&
            extracted.exists(e =>
              e.traceIdHex == ctx.traceIdHex &&
                e.spanIdHex == ctx.spanIdHex &&
                e.traceFlags == ctx.traceFlags &&
                e.traceState.asMap == ctx.traceState.asMap
            )
        ) :| s"injectMeta/fromMeta failed: injected=$injected extracted=$extracted"
      )
    }
  }

  propertyWithCoverage(
    "TraceContext.stitch enforces meta precedence, distinct HTTP link, and same-context idempotency",
    Coverage.atLeast("both-distinct", 0.04),
    Coverage.atLeast("both-equal", 0.04),
    Coverage.atLeast("meta-only", 0.04),
    Coverage.atLeast("http-only", 0.04),
    Coverage.atLeast("neither", 0.04)
  ) {
    val genPair: Gen[(String, Option[SpanContext], Option[SpanContext])] = Gen.oneOf(
      for
        m <- genSpanContext
        h <- genSpanContext.suchThat(_ != m)
      yield ("both-distinct", Some(m), Some(h)),
      genSpanContext.map(m => ("both-equal", Some(m), Some(m))),
      genSpanContext.map(m => ("meta-only", Some(m), None)),
      genSpanContext.map(h => ("http-only", None, Some(h))),
      Gen.const(("neither", None, None))
    )

    forAll(genPair) { case (kind, metaOpt, httpOpt) =>
      val stitched = TraceContext.stitch(metaOpt, httpOpt)
      val ok = (metaOpt, httpOpt) match
        case (Some(m), Some(h)) if m == h => stitched.parent.contains(m) && stitched.links.isEmpty
        case (Some(m), Some(h))           => stitched.parent.contains(m) && stitched.links == List(h)
        case (Some(m), None)              => stitched.parent.contains(m) && stitched.links.isEmpty
        case (None, Some(h))              => stitched.parent.contains(h) && stitched.links.isEmpty
        case (None, None)                 => stitched.parent.isEmpty && stitched.links.isEmpty
      Laws.tag(kind)(
        Prop(ok) :| s"stitch($metaOpt, $httpOpt) = $stitched"
      )
    }
  }

  // --- 5. Finite metric cardinality laws ---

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

  private val genMethodInput: Gen[String] =
    GenUtil.tiered(
      boundary = Gen.frequency(
        1 -> Gen.const("skills/get"),
        3 -> Gen.oneOf((specKnownMethods ++ OtelServer.extensionMethods).toList)
      ),
      nearMiss = Gen.frequency(
        2 -> Gen.const("skills/get"),
        5 -> Gen.oneOf("skills/list", "tools/call ", "TOOLS/CALL", "", "custom/foo", "events/unknown")
      ),
      arbitrary = Gen.oneOf(Gen.alphaNumStr, GenUtil.canarySecret, Gen.asciiPrintableStr)
    )

  private def methodCardinalityProp(sanitize: String => String): Prop =
    forAll(genMethodInput) { m =>
      val out     = sanitize(m)
      val isKnown = specKnownMethods.contains(m) || OtelServer.extensionMethods.contains(m)
      val valid   = allowedMethodLabels.contains(out) && (if isKnown then out == m else out == "_OTHER")
      Prop.classify(m == "skills/get", "skills-get")(
        Prop.classify(isKnown, "known-method", "unknown-to-other")(
          Prop(valid) :| s"sanitize('$m') = '$out' (isKnown=$isKnown)"
        )
      )
    }

  propertyWithCoverage(
    "OtelServer.knownMethod maps all inputs into a strictly finite codomain (including skills/get)",
    Coverage.hit("skills-get"),
    Coverage.atLeast("known-method", 0.2),
    Coverage.atLeast("unknown-to-other", 0.3)
  ) {
    methodCardinalityProp(OtelServer.knownMethod)
  }

  propertyWithCoverage(
    "OtelServer.knownProtocolVersion maps all versions into a 2-element set",
    Coverage.atLeast("supported", 0.1),
    Coverage.atLeast("unsupported", 0.4)
  ) {
    val genVer = Gen.frequency(
      2 -> Gen.const(LatestProtocolVersion: String),
      5 -> Gen.oneOf("2025-11-25", "2024-11-05", "", "evil-version", "9999-99-99")
    )
    forAll(genVer) { v =>
      val out = OtelServer.knownProtocolVersion(v)
      val ok  = out == (LatestProtocolVersion: String) || out == "unsupported"
      Prop.classify(out == (LatestProtocolVersion: String), "supported", "unsupported")(
        Prop(ok) :| s"knownProtocolVersion('$v') = '$out'"
      )
    }
  }

  // --- Negative controls (broken mutants) ---

  assertLawRejects(
    "negative control: DudDetector combinator using && instead of || fails join-semilattice identity",
    forAll(genDudDetector) { d =>
      val broken = DudDetector((t, r) => DudDetector.never.isDud(t, r) && d.isDud(t, r))
      Prop(extEq(broken, d))
    }
  )

  assertLawRejects(
    "negative control: ErrorLadder checking dudDetector before input_required fails priority law",
    errorLadderProp { (outcome, tool, det) =>
      outcome match
        case Right(Some(JsonRpcMessage.Failure(_, _))) => ErrorRung.Protocol
        case Left(_)                                   => ErrorRung.ToolError
        case Right(Some(JsonRpcMessage.Success(_, json))) =>
          if json.hcursor.get[Boolean]("isError").getOrElse(false) then ErrorRung.ToolError
          else
            json.as[CallToolResult].toOption match
              case Some(res) if tool.exists(t => det.isDud(t, res)) => ErrorRung.DudSuspect
              case _                                                => ErrorRung.Ok
        case Right(_) => ErrorRung.Ok
    }
  )

  assertLawRejects(
    "negative control: unsanitized identity method labeler fails finite metric cardinality law",
    methodCardinalityProp(identity)
  )
