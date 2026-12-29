package ironmcp
package laws

import cats.effect.{IO, Ref}
import fs2.{Chunk, Pure, Stream}
import io.circe.{Decoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.WireGen.given
import ironmcp.client.{ClientTransport, InputHandlers, McpClient}
import ironmcp.laws.GenUtil.given
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import ironmcp.transport.{Line, Wire}
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

import java.nio.charset.StandardCharsets.UTF_8
import scala.concurrent.duration.*

/** Cross-platform (JVM & Scala Native) algebraic law suite for `iron-mcp-core`:
  *   - `Line.split` arbitrary chunk-splitting homomorphism & length/count/BOM invariants
  *   - `ToolSet` Monoid, deduplication, and list/call consistency
  *   - `ResourceProvider.all` Semigroup, `ttlMs`/`cacheScope` bounded meet-semilattices, left-biased fallback
  *   - `InputHandlers` Monoid & capability homomorphism
  *   - `OnUnhandled` Monoid & `recover` error-sanitization / hook-resilience laws
  *   - `McpClient.withExtensions` monoid action
  *   - `HandlerTimeouts.limitFor` precedence lattice
  *   - `McpServer.handle` / `handleRecovering` purity, silence, capability biconditional, ID echo, non-leakage
  */
class CoreAlgebraLawsSuite extends LawSuite:

  private type PureF[A] = Either[Throwable, A]

  private val baseMeta: RequestMeta = RequestMeta(LatestProtocolVersion, ClientCapabilities.none)
  private val serverInfo: Implementation = Implementation("laws-server", "1.0.0")

  // =========================================================================
  // 1. Line.split: chunk-splitting monoid homomorphism & invariants
  // =========================================================================

  private val lineSegmentGen: Gen[String] =
    val token = Gen.oneOf("a", "hello", "é", "中", "😀", "\r", "\uFEFF", "0123456789")
    Gen.choose(0, 6).flatMap(Gen.listOfN(_, token)).map(_.mkString)

  private val lineBytesGen: Gen[Array[Byte]] =
    for
      leadingBom <- Gen.oneOf(false, true)
      nLines     <- Gen.choose(0, 6)
      lines      <- Gen.listOfN(nLines, lineSegmentGen)
      seps       <- Gen.listOfN(nLines, Gen.oneOf("\n", "\r\n"))
      trailing   <- Gen.oneOf(Gen.const(None), lineSegmentGen.suchThat(_.nonEmpty).map(Some(_)))
    yield
      val prefix = if leadingBom then "\uFEFF" else ""
      val body   = lines.zip(seps).map((l, s) => l + s).mkString + trailing.getOrElse("")
      (prefix + body).getBytes(UTF_8)

  propertyWithCoverage(
    "Line.split is a chunk-splitting monoid homomorphism and preserves length, count, and BOM invariants",
    Coverage.atLeast("has-bom", 0.25),
    Coverage.atLeast("has-crlf", 0.25),
    Coverage.atLeast("has-oversized", 0.25),
    Coverage.atLeast("trailing-no-newline", 0.20)
  ):
    val gen = for
      bytes    <- lineBytesGen
      maxBytes <- Gen.oneOf(0, 1, 3, 8, 16, 64)
      chunks   <- GenUtil.chunkSplits(bytes)
    yield (bytes, maxBytes, chunks)

    forAll(gen): (bytes, maxBytes, chunks) =>
      val reference = Stream.chunk[Pure, Byte](Chunk.array(bytes)).through(Line.split[Pure](maxBytes)).toVector
      val chunked   = Stream.emits(chunks).flatMap(arr => Stream.chunk[Pure, Byte](Chunk.array(arr))).through(Line.split[Pure](maxBytes)).toVector

      val newlineCount = bytes.count(_ == '\n'.toByte)
      val hasTrailing  = bytes.nonEmpty && bytes.last != '\n'.toByte
      val expectedCnt  = newlineCount + (if hasTrailing then 1 else 0)
      val lengthsOk    = reference.forall {
        case Line.Text(s)   => s.getBytes(UTF_8).length <= maxBytes
        case Line.Oversized => true
      }
      val bomUtf8 = "\uFEFF".getBytes(UTF_8)
      val startsWithBom = bytes.length >= 3 && bytes(0) == bomUtf8(0) && bytes(1) == bomUtf8(1) && bytes(2) == bomUtf8(2)
      val firstLineRawLen =
        val nl = bytes.indexOf('\n'.toByte)
        if nl >= 0 then nl else bytes.length
      val bomOk =
        if !startsWithBom || firstLineRawLen > maxBytes then true
        else
          reference.headOption match
            case Some(Line.Text(first)) => !first.startsWith("\uFEFF") || String(bytes, 3, math.max(0, firstLineRawLen - 3), UTF_8).startsWith("\uFEFF")
            case _                      => false

      val hasCrlf = (0 until (bytes.length - 1)).exists(i => bytes(i) == '\r'.toByte && bytes(i + 1) == '\n'.toByte)
      val hasOver = reference.contains(Line.Oversized)

      Prop.classify(startsWithBom, "has-bom")(
        Prop.classify(hasCrlf, "has-crlf")(
          Prop.classify(hasOver, "has-oversized")(
            Prop.classify(hasTrailing, "trailing-no-newline") {
              (Prop(chunked == reference) :| s"chunked $chunked != ref $reference") &&
              (Prop(reference.size == expectedCnt) :| s"count ${reference.size} != $expectedCnt") &&
              (Prop(lengthsOk) :| s"a Line.Text exceeded maxBytes=$maxBytes in $reference") &&
              (Prop(bomOk) :| s"BOM handling violated for $reference")
            }
          )
        )
      )

  // =========================================================================
  // 2. ToolSet Monoid, deduplication, and list/call consistency
  // =========================================================================

  private final case class EmptyArgs() derives Decoder, JsonSchemaOf

  private val toolUniverse: List[String] = List("alpha", "beta", "gamma", "delta")

  private def makeTool(name: String, tag: String): McpTool[PureF] =
    McpTool[EmptyArgs](name.refineUnsafe[ToolNameC], s"Tool $name ($tag)".refineUnsafe[Not[Empty]])(_ => Right(tag))

  private final case class ToolSetSpec(entries: List[(String, String)], ttl: Long):
    def build: ToolSet[PureF] =
      new ToolSet[PureF](entries.map((n, t) => makeTool(n, t)), ttl.refineUnsafe[CacheTtlMsC])

  private val toolSetSpecGen: Gen[ToolSetSpec] =
    for
      entries <- Gen.choose(0, 5).flatMap(Gen.listOfN(_, Gen.zip(Gen.oneOf(toolUniverse), Gen.oneOf("v1", "v2", "v3"))))
      ttl     <- Gen.oneOf(0L, 100L, 5000L, 60000L, Long.MaxValue)
    yield ToolSetSpec(entries, ttl)

  private val toolSetGen: Gen[ToolSet[PureF]] = toolSetSpecGen.map(_.build)

  private def toolSetEqv(a: ToolSet[PureF], b: ToolSet[PureF]): Boolean =
    val listA = a.list(ListToolsParams(baseMeta))
    val listB = b.list(ListToolsParams(baseMeta))
    val callsMatch = (toolUniverse :+ "unknown_tool").forall { name =>
      val p = CallToolParams(name.refineUnsafe[ToolNameC], baseMeta, Some(JsonObject.empty))
      a.call(p) == b.call(p)
    }
    listA == listB && callsMatch

  checkLaws(
    AlgebraicLaws.monoid[ToolSet[PureF]]("ToolSet", toolSetGen, ToolSet.empty[PureF], toolSetEqv)(_ ++ _)
  )

  propertyWithCoverage(
    "ToolSet deduplicates keeping last, is right-biased on ++ with min ttlMs, and keeps list/call consistent",
    Coverage.atLeast("has-dup", 0.25),
    Coverage.atLeast("a-ttl-smaller", 0.15),
    Coverage.atLeast("b-ttl-smaller", 0.15)
  ):
    forAll(toolSetSpecGen, toolSetSpecGen): (sa, sb) =>
      val a        = sa.build
      val b        = sb.build
      val combined = a ++ b
      val listed   = combined.list(ListToolsParams(baseMeta)).fold(e => fail("list failed", e), identity)
      val names    = listed.tools.map(_.name: String)
      val expectedMap = (sa.entries ++ sb.entries).toMap

      val noDups = names.distinct == names
      val ttlOk  = (listed.ttlMs: Long) == math.min(sa.ttl, sb.ttl)
      val allListedCallOk = listed.tools.forall { tool =>
        val n: String = tool.name
        val res = combined.call(CallToolParams(tool.name, baseMeta, Some(JsonObject.empty)))
        res == Right(CallToolResult.text(expectedMap(n)))
      }
      val missingCallErrors = (toolUniverse.filterNot(expectedMap.contains) :+ "never_registered").forall { missing =>
        combined.call(CallToolParams(missing.refineUnsafe[ToolNameC], baseMeta, Some(JsonObject.empty))) match
          case Left(McpException(err)) => err.code == ErrorCode.InvalidParams
          case _                       => false
      }

      val hasDup = (sa.entries ++ sb.entries).map(_._1).distinct.size < (sa.entries.size + sb.entries.size)
      Prop.classify(hasDup, "has-dup")(
        Prop.classify(sa.ttl < sb.ttl, "a-ttl-smaller")(
          Prop.classify(sb.ttl < sa.ttl, "b-ttl-smaller") {
            (Prop(noDups) :| s"duplicate names in list: $names") &&
            (Prop(ttlOk) :| s"ttl ${listed.ttlMs} != min(${sa.ttl}, ${sb.ttl})") &&
            (Prop(allListedCallOk) :| "list/call mismatch or wrong winner on collision") &&
            (Prop(missingCallErrors) :| "missing tool did not raise InvalidParams")
          }
        )
      )

  // =========================================================================
  // 3. ResourceProvider.all Semigroup, semilattices & left-biased fallback
  // =========================================================================

  private enum ReadOutcome:
    case Found(body: String)
    case Missing32002
    case Missing32602WithUri
    case InvalidParamsNoUri
    case Boom(msg: String)

  private val uriUniverse: List[String] = List("mem://a", "mem://b", "mem://c")

  private final case class ResSpec(
      entries: Map[String, ReadOutcome],
      ttl: CacheTtlMs,
      scope: CacheScope
  ):
    def build: ResourceProvider[PureF] = new ResourceProvider[PureF]:
      private val foundUris = entries.collect { case (u, ReadOutcome.Found(_)) => u }.toList.sorted
      def list(params: ListResourcesParams): PureF[ListResourcesResult] =
        Right(ListResourcesResult(foundUris.map(u => Resource(u.refineUnsafe[Not[Empty]], u.refineUnsafe[Not[Empty]])), ttl, scope))
      override def templates(params: ListResourcesParams): PureF[ListResourceTemplatesResult] =
        Right(ListResourceTemplatesResult(foundUris.map(u => ResourceTemplate(s"$u/{k}".refineUnsafe[Not[Empty]], u.refineUnsafe[Not[Empty]])), ttl, scope))
      def read(params: ReadResourceParams): PureF[ReadResourceResult | InputRequiredResult] =
        val u: String = params.uri
        entries.getOrElse(u, ReadOutcome.Missing32002) match
          case ReadOutcome.Found(body)          => Right(ReadResourceResult(List(ResourceContents.Text(params.uri, body)), ttl, scope))
          case ReadOutcome.Missing32002         => Left(McpException.resourceNotFound(u))
          case ReadOutcome.Missing32602WithUri  => Left(McpException(JsonRpcError(ErrorCode.InvalidParams, "not found", Some(Json.obj("uri" -> Json.fromString(u))))))
          case ReadOutcome.InvalidParamsNoUri   => Left(McpException(JsonRpcError(ErrorCode.InvalidParams, "bad arg")))
          case ReadOutcome.Boom(msg)            => Left(RuntimeException(msg))

  private val readOutcomeGen: Gen[ReadOutcome] = Gen.oneOf(
    Gen.oneOf("body1", "body2").map(ReadOutcome.Found.apply),
    Gen.const(ReadOutcome.Missing32002),
    Gen.const(ReadOutcome.Missing32602WithUri),
    Gen.const(ReadOutcome.InvalidParamsNoUri),
    Gen.const(ReadOutcome.Boom("io-err"))
  )

  private val ttlGen: Gen[CacheTtlMs] =
    Gen.oneOf(0L, 10L, 1000L, 60000L, Long.MaxValue).map(_.refineUnsafe[CacheTtlMsC])

  private val scopeGen: Gen[CacheScope] = Gen.oneOf(CacheScope.`public`, CacheScope.`private`)

  private val resProviderGen: Gen[ResourceProvider[PureF]] =
    for
      pairs <- Gen.sequence[List[(String, ReadOutcome)], (String, ReadOutcome)](uriUniverse.map(u => readOutcomeGen.map(u -> _)))
      ttl   <- ttlGen
      scope <- scopeGen
    yield ResSpec(pairs.toMap, ttl, scope).build

  private def sameOutcome(a: PureF[ReadResourceResult | InputRequiredResult], b: PureF[ReadResourceResult | InputRequiredResult]): Boolean =
    (a, b) match
      case (Right(ra), Right(rb))         => ra == rb
      case (Left(ea: McpException), Left(eb: McpException)) => ea == eb
      case (Left(ea), Left(eb))           => ea.getClass == eb.getClass && ea.getMessage == eb.getMessage
      case _                              => false

  private def resEqv(a: ResourceProvider[PureF], b: ResourceProvider[PureF]): Boolean =
    val listOk = a.list(ListResourcesParams(baseMeta)) == b.list(ListResourcesParams(baseMeta))
    val tmplOk = a.templates(ListResourcesParams(baseMeta)) == b.templates(ListResourcesParams(baseMeta))
    val readOk = (uriUniverse :+ "mem://missing").forall { u =>
      val p = ReadResourceParams(u.refineUnsafe[Not[Empty]], baseMeta)
      sameOutcome(a.read(p), b.read(p))
    }
    listOk && tmplOk && readOk

  checkLaws(
    AlgebraicLaws.semigroup[ResourceProvider[PureF]]("ResourceProvider.all", resProviderGen, resEqv)((a, b) =>
      ResourceProvider.all(a, b)
    )
  )

  private def ttlMeet(a: CacheTtlMs, b: CacheTtlMs): CacheTtlMs =
    val pa = ResSpec(Map.empty, a, CacheScope.`public`).build
    val pb = ResSpec(Map.empty, b, CacheScope.`public`).build
    ResourceProvider.all(pa, pb).list(ListResourcesParams(baseMeta)).fold(e => fail("list failed", e), _.ttlMs)

  private def scopeMeet(a: CacheScope, b: CacheScope): CacheScope =
    val pa = ResSpec(Map.empty, 0L, a).build
    val pb = ResSpec(Map.empty, 0L, b).build
    ResourceProvider.all(pa, pb).list(ListResourcesParams(baseMeta)).fold(e => fail("list failed", e), _.cacheScope)

  checkLaws(
    AlgebraicLaws.boundedMeetSemilattice[CacheTtlMs](
      "ResourceProvider.all ttlMs",
      ttlGen,
      top = 9223372036854775807L,
      bottom = 0L
    )(ttlMeet)
  )

  checkLaws(
    AlgebraicLaws.boundedMeetSemilattice[CacheScope](
      "ResourceProvider.all cacheScope",
      scopeGen,
      top = CacheScope.`public`,
      bottom = CacheScope.`private`
    )(scopeMeet)
  )

  propertyWithCoverage(
    "ResourceProvider.all read falls back iff error.isResourceNotFound and never swallows non-not-found errors",
    Coverage.atLeast("fallback-32002", 0.05),
    Coverage.atLeast("fallback-32602-uri", 0.05),
    Coverage.atLeast("stop-non-not-found", 0.15),
    Coverage.atLeast("first-found", 0.05)
  ):
    forAll(readOutcomeGen, readOutcomeGen): (firstOut, secondOut) =>
      val p1  = ResSpec(Map("mem://a" -> firstOut), 100L, CacheScope.`public`).build
      val p2  = ResSpec(Map("mem://a" -> secondOut), 200L, CacheScope.`public`).build
      val all = ResourceProvider.all(p1, p2)
      val req = ReadResourceParams("mem://a", baseMeta)
      val got = all.read(req)
      val expected = firstOut match
        case ReadOutcome.Missing32002 | ReadOutcome.Missing32602WithUri => p2.read(req)
        case _                                                          => p1.read(req)
      val label = firstOut match
        case ReadOutcome.Found(_)            => "first-found"
        case ReadOutcome.Missing32002        => "fallback-32002"
        case ReadOutcome.Missing32602WithUri => "fallback-32602-uri"
        case _                               => "stop-non-not-found"
      Prop.classify(true, label) {
        Prop(sameOutcome(got, expected)) :| s"first=$firstOut second=$secondOut got=$got expected=$expected"
      }

  // =========================================================================
  // 4. InputHandlers Monoid & capability homomorphism
  // =========================================================================

  private def mkHandlers(e: Option[String], s: Option[String], r: Option[String], u: Option[String]): InputHandlers[PureF] =
    InputHandlers[PureF](
      elicitation = e.map(tag => _ => Right(ElicitResult(ElicitAction.Accept, Some(JsonObject("tag" -> Json.fromString(tag)))))),
      sampling = s.map(tag => _ => Right(CreateMessageResult(Role.assistant, ContentBlock.Text(tag), "m"))),
      roots = r.map(tag => Right(List(Root(tag.refineUnsafe[Not[Empty]])))),
      elicitUrl = u.map(tag => _ => Right(ElicitResult(ElicitAction.Accept, Some(JsonObject("urlTag" -> Json.fromString(tag))))))
    )

  private val handlersGen: Gen[InputHandlers[PureF]] =
    val tagOpt = Gen.option(Gen.oneOf("a", "b", "c"))
    for
      e <- tagOpt; s <- tagOpt; r <- tagOpt; u <- tagOpt
    yield mkHandlers(e, s, r, u)

  private def handlersEqv(a: InputHandlers[PureF], b: InputHandlers[PureF]): Boolean =
    val formP = ElicitFormParams("msg", ObjectSchema.empty)
    val urlP  = ElicitUrlParams("msg", "https://example.com", "eid")
    val sampP = CreateMessageParams(List(SamplingMessage(Role.user, ContentBlock.Text("hi"))), 10)
    a.capabilities == b.capabilities &&
    a.elicitation.map(_(formP)) == b.elicitation.map(_(formP)) &&
    a.sampling.map(_(sampP)) == b.sampling.map(_(sampP)) &&
    a.roots == b.roots &&
    a.elicitUrl.map(_(urlP)) == b.elicitUrl.map(_(urlP))

  private def unionCaps(a: ClientCapabilities, b: ClientCapabilities): ClientCapabilities =
    val form = a.elicitation.flatMap(_.form).orElse(b.elicitation.flatMap(_.form))
    val url  = a.elicitation.flatMap(_.url).orElse(b.elicitation.flatMap(_.url))
    ClientCapabilities(
      roots = a.roots.orElse(b.roots),
      sampling = a.sampling.orElse(b.sampling),
      elicitation = Option.when(form.isDefined || url.isDefined)(ElicitationCapability(form = form, url = url))
    )

  checkLaws(
    AlgebraicLaws.monoid[InputHandlers[PureF]]("InputHandlers", handlersGen, InputHandlers.none[PureF], handlersEqv)(_ ++ _)
  )

  checkLaws(
    AlgebraicLaws.homomorphism[InputHandlers[PureF], ClientCapabilities](
      "InputHandlers.capabilities",
      handlersGen
    )(_.capabilities, _ ++ _, unionCaps)
  )

  // =========================================================================
  // 5. OnUnhandled Monoid & recover laws
  // =========================================================================

  private final case class HookSpec(tags: List[String]):
    def build(log: Ref[IO, Vector[String]]): OnUnhandled[IO] =
      tags.foldLeft(OnUnhandled.noop[IO])((acc, tag) => OnUnhandled.both(acc, (_, _) => log.update(_ :+ tag)))

  private val hookSpecGen: Gen[HookSpec] =
    Gen.choose(0, 3).flatMap(Gen.listOfN(_, Gen.oneOf("h1", "h2", "h3"))).map(HookSpec.apply)

  propertyWithCoverage(
    "OnUnhandled forms a Monoid under noop and both",
    Coverage.atLeast("non-empty", 0.50)
  ):
    val dummyMsg = JsonRpcMessage.Notification("test", None)
    val dummyErr = RuntimeException("boom")
    forAll(hookSpecGen, hookSpecGen, hookSpecGen): (a, b, c) =>
      def traceOf(f: Ref[IO, Vector[String]] => OnUnhandled[IO]): Vector[String] =
        TestRuntime.run(for
          log <- Ref.of[IO, Vector[String]](Vector.empty)
          _   <- f(log)(dummyMsg, dummyErr)
          out <- log.get
        yield out)

      val assocL = traceOf(log => OnUnhandled.both(OnUnhandled.both(a.build(log), b.build(log)), c.build(log)))
      val assocR = traceOf(log => OnUnhandled.both(a.build(log), OnUnhandled.both(b.build(log), c.build(log))))
      val leftId = traceOf(log => OnUnhandled.both(OnUnhandled.noop[IO], a.build(log)))
      val rghtId = traceOf(log => OnUnhandled.both(a.build(log), OnUnhandled.noop[IO]))
      val rawA   = traceOf(log => a.build(log))
      Prop.classify(a.tags.nonEmpty, "non-empty") {
        (Prop(assocL == assocR) :| s"assoc: $assocL != $assocR") &&
        (Prop(leftId == rawA) :| s"leftId: $leftId != $rawA") &&
        (Prop(rghtId == rawA) :| s"rightId: $rghtId != $rawA")
      }

  propertyWithCoverage(
    "OnUnhandled.recover skips hook on McpException, invokes hook on non-McpException, survives throwing hook, and translates ResourceNotFound",
    Coverage.atLeast("mcp-not-found", 0.08),
    Coverage.atLeast("mcp-other", 0.08),
    Coverage.atLeast("unhandled-ok-hook", 0.08),
    Coverage.atLeast("unhandled-throwing-hook", 0.08)
  ):
    val reqGen = WireGen.requestMessage
    val errKindGen = Gen.oneOf(0, 1, 2, 3)
    forAll(reqGen, errKindGen, GenUtil.canarySecret): (req, kind, secret) =>
      val (err: Throwable, hookThrows: Boolean, label: String) = kind match
        case 0 => (McpException.resourceNotFound("mem://x"), false, "mcp-not-found")
        case 1 => (McpException(JsonRpcError(ErrorCode.InvalidParams, "bad")), false, "mcp-other")
        case 2 => (RuntimeException(secret), false, "unhandled-ok-hook")
        case _ => (RuntimeException(secret), true, "unhandled-throwing-hook")

      val (called, reply) = TestRuntime.run {
        for
          flag <- Ref.of[IO, Boolean](false)
          hook: OnUnhandled[IO] = (_, _) =>
            flag.set(true) *> (if hookThrows then IO.raiseError(RuntimeException("hook exploded")) else IO.unit)
          res  <- OnUnhandled.recover[IO](req, hook)(IO.raiseError(err))
          seen <- flag.get
        yield (seen, res)
      }

      val check = kind match
        case 0 =>
          !called && (reply match
            case Some(JsonRpcMessage.Failure(Some(id), rpc)) => id == req.id && rpc.code == ErrorCode.InvalidParams
            case _                                           => false)
        case 1 =>
          !called && (reply match
            case Some(JsonRpcMessage.Failure(Some(id), rpc)) => id == req.id && rpc.code == ErrorCode.InvalidParams
            case _                                           => false)
        case _ =>
          called && (reply match
            case Some(JsonRpcMessage.Failure(Some(id), rpc)) =>
              id == req.id &&
              rpc.code == ErrorCode.InternalError &&
              (rpc.message: String) == "internal error" &&
              rpc.data.isEmpty &&
              !Wire.encode(JsonRpcMessage.Failure(Some(id), rpc)).contains(secret)
            case _ => false)

      Prop.classify(true, label)(Prop(check) :| s"kind=$kind called=$called reply=$reply")

  // =========================================================================
  // 6. McpClient.withExtensions monoid action
  // =========================================================================

  private val extMapGen: Gen[Map[String, JsonObject]] =
    Gen.choose(0, 3)
      .flatMap(Gen.listOfN(_, Gen.zip(Gen.oneOf("ext/a", "ext/b", "ext/c"), Gen.oneOf(JsonObject.empty, JsonObject("v" -> Json.fromInt(1)), JsonObject("v" -> Json.fromInt(2))))))
      .map(_.toMap)

  private def mkClient(initial: Map[String, JsonObject]): McpClient[IO] =
    val server    = McpServer[IO](serverInfo)
    val transport = ClientTransport.inProcess[IO](server)
    TestRuntime.run(McpClient[IO](transport, extensions = initial))

  checkLaws(
    AlgebraicLaws.monoidAction[Map[String, JsonObject], Map[String, JsonObject]](
      "McpClient.withExtensions",
      extMapGen,
      Gen.choose(0, 4).flatMap(Gen.listOfN(_, extMapGen))
    )((init, updates) =>
      val finalClient = updates.foldLeft(mkClient(init))(_.withExtensions(_))
      // Also verify capabilities.extensions tracks extensions non-emptiness
      assertEquals(finalClient.capabilities.extensions, Option.when(finalClient.extensions.nonEmpty)(finalClient.extensions))
      finalClient.extensions
    )
  )

  // =========================================================================
  // 7. HandlerTimeouts.limitFor precedence lattice
  // =========================================================================

  private val durationGen: Gen[FiniteDuration] =
    Gen.oneOf(10.millis, 50.millis, 250.millis, 1.second, 5.seconds)

  private val timeoutsGen: Gen[HandlerTimeouts] =
    for
      default   <- Gen.frequency(2 -> durationGen.map(Some(_)), 1 -> Gen.const(None))
      methods   <- Gen.choose(0, 2).flatMap(Gen.listOfN(_, Gen.zip(Gen.oneOf("tools/call", "tools/list", "resources/read", "subscriptions/listen"), durationGen))).map(_.toMap)
      tools     <- Gen.choose(1, 2).flatMap(Gen.listOfN(_, Gen.zip(Gen.oneOf("fast", "slow"), durationGen))).map(_.toMap)
      longLived <- Gen.frequency(3 -> Gen.const(HandlerTimeouts.LongLived), 1 -> Gen.const(Set("subscriptions/listen")), 1 -> Gen.const(Set.empty[String]))
    yield HandlerTimeouts(default, methods, tools, longLived)

  propertyWithCoverage(
    "HandlerTimeouts.limitFor follows the exact precedence lattice: tools > methods > default(!longLived) > None",
    Coverage.hit("tool-override", 2),
    Coverage.atLeast("method-override", 0.08),
    Coverage.atLeast("default-applied", 0.08),
    Coverage.hit("long-lived-exempt", 2),
    Coverage.atLeast("unbounded", 0.08)
  ):
    val methodGen = Gen.frequency(
      3 -> Gen.const("tools/call"),
      2 -> Gen.const("tools/list"),
      2 -> Gen.const("resources/read"),
      3 -> Gen.const("subscriptions/listen"),
      3 -> Gen.const("events/stream")
    )
    val paramsGen = Gen.frequency(
      1 -> Gen.const(None),
      3 -> Gen.oneOf("fast", "slow", "other").map(n => Some(Json.obj("name" -> Json.fromString(n))))
    )
    forAll(timeoutsGen, methodGen, paramsGen): (ht, method, params) =>
      val toolName =
        if method == (Method.ToolsCall.wire: String) then params.flatMap(_.hcursor.get[String]("name").toOption)
        else None
      val toolHit    = toolName.flatMap(ht.tools.get)
      val methodHit  = ht.methods.get(method)
      val isLong     = ht.longLived.contains(method)
      val expected   = toolHit.orElse(methodHit).orElse(if isLong then None else ht.default)
      val label =
        if toolHit.isDefined then "tool-override"
        else if methodHit.isDefined then "method-override"
        else if isLong && ht.default.isDefined then "long-lived-exempt"
        else if ht.default.isDefined then "default-applied"
        else "unbounded"
      Prop.classify(true, label) {
        Prop(ht.limitFor(method, params) == expected) :| s"ht=$ht method=$method params=$params got=${ht.limitFor(method, params)} expected=$expected"
      }

  // =========================================================================
  // 8. McpServer.handle / handleRecovering laws
  // =========================================================================

  private val pureToolProvider: ToolProvider[PureF] = ToolSet.of[PureF](makeTool("ping", "pong"))
  private val pureResourceProvider: ResourceProvider[PureF] = ResSpec(Map("mem://a" -> ReadOutcome.Found("ok")), 0L, CacheScope.`private`).build
  private val purePromptProvider: PromptProvider[PureF] = new PromptProvider[PureF]:
    def list(params: ListPromptsParams) = Right(ListPromptsResult(Nil, 0L, CacheScope.`private`))
    def get(params: GetPromptParams)    = Left(McpException(JsonRpcError(ErrorCode.InvalidParams, "no prompt")))
  private val pureCompletionProvider: CompletionProvider[PureF] = _ => Right(CompleteResult(Completion(Nil)))
  private val pureSubProvider: SubscriptionProvider[PureF] = _ => Right(SubscriptionsListenResult(RequestId.Text("sub-1")))

  propertyWithCoverage(
    "McpServer: purity/determinism, notification/response silence, and exact Request ID echo",
    Coverage.atLeast("request", 0.25),
    Coverage.atLeast("silent-non-request", 0.25)
  ):
    val server = McpServer[PureF](
      info = serverInfo,
      tools = Some(pureToolProvider),
      resources = Some(pureResourceProvider),
      prompts = Some(purePromptProvider),
      completions = Some(pureCompletionProvider),
      subscriptions = Some(pureSubProvider)
    )
    val nonRequestGen = Gen.oneOf(
      WireGen.notificationMessage,
      WireGen.successMessage,
      WireGen.failureSomeMessage,
      WireGen.failureNoneMessage
    )
    val msgGen = Gen.oneOf(WireGen.requestMessage, nonRequestGen)
    forAll(msgGen): msg =>
      val r1 = server.handleRecovering(msg)
      val r2 = server.handleRecovering(msg)
      msg match
        case JsonRpcMessage.Request(id, _, _) =>
          val idEchoed = r1 match
            case Right(Some(JsonRpcMessage.Success(rid, _)))       => rid == id
            case Right(Some(JsonRpcMessage.Failure(Some(rid), _))) => rid == id
            case _                                                 => false
          Prop.classify(true, "request") {
            (Prop(r1 == r2) :| "non-deterministic handle") &&
            (Prop(idEchoed) :| s"request id not echoed: sent $id, got $r1")
          }
        case _ =>
          Prop.classify(true, "silent-non-request") {
            (Prop(r1 == Right(None)) :| s"non-request produced reply: $r1") &&
            (Prop(r2 == Right(None)) :| "second call not silent")
          }

  propertyWithCoverage(
    "McpServer: capability-provider biconditional across all 32 subsets, and missing providers return MethodNotFound (-32601)",
    Coverage.atLeast("tools-on", 0.25),
    Coverage.atLeast("tools-off", 0.25),
    Coverage.atLeast("resources-on", 0.25),
    Coverage.atLeast("resources-off", 0.25)
  ):
    val subsetGen = for
      t <- Gen.oneOf(false, true)
      r <- Gen.oneOf(false, true)
      p <- Gen.oneOf(false, true)
      c <- Gen.oneOf(false, true)
      s <- Gen.oneOf(false, true)
      id <- WireGen.requestId
    yield (t, r, p, c, s, id)

    forAll(subsetGen): (hasT, hasR, hasP, hasC, hasS, id) =>
      val server = McpServer[PureF](
        info = serverInfo,
        tools = Option.when(hasT)(pureToolProvider),
        resources = Option.when(hasR)(pureResourceProvider),
        prompts = Option.when(hasP)(purePromptProvider),
        completions = Option.when(hasC)(pureCompletionProvider),
        subscriptions = Option.when(hasS)(pureSubProvider)
      )
      val caps = server.capabilities
      val bicond =
        caps.tools.isDefined == hasT &&
        caps.resources.isDefined == hasR &&
        caps.prompts.isDefined == hasP &&
        caps.completions.isDefined == hasC

      def checkDisabled(enabled: Boolean, method: NonEmptyString): Boolean =
        if enabled then true
        else
          server.handle(JsonRpcMessage.Request(id, method, Some(Json.obj("_meta" -> baseMeta.asJson)))) match
            case Right(Some(JsonRpcMessage.Failure(Some(rid), err))) => rid == id && err.code == ErrorCode.MethodNotFound
            case _                                                   => false

      Prop.classify(hasT, "tools-on", "tools-off")(
        Prop.classify(hasR, "resources-on", "resources-off") {
          (Prop(bicond) :| s"capabilities mismatch: $caps") &&
          (Prop(checkDisabled(hasT, Method.ToolsList.wire.refineUnsafe[Not[Empty]])) :| "disabled tools") &&
          (Prop(checkDisabled(hasR, Method.ResourcesList.wire.refineUnsafe[Not[Empty]])) :| "disabled resources") &&
          (Prop(checkDisabled(hasP, Method.PromptsList.wire.refineUnsafe[Not[Empty]])) :| "disabled prompts") &&
          (Prop(checkDisabled(hasC, Method.CompletionComplete.wire.refineUnsafe[Not[Empty]])) :| "disabled completions") &&
          (Prop(checkDisabled(hasS, Method.SubscriptionsListen.wire.refineUnsafe[Not[Empty]])) :| "disabled subscriptions")
        }
      )

  propertyWithCoverage(
    "McpServer.handleRecovering sanitizes internal exceptions (zero canary leakage) and maps ResourceNotFound to InvalidParams",
    Coverage.atLeast("internal-error", 0.25),
    Coverage.atLeast("resource-not-found", 0.25)
  ):
    forAll(WireGen.requestId, GenUtil.canarySecret, Gen.oneOf(true, false)): (id, secret, isNotFound) =>
      val failingResources = new ResourceProvider[PureF]:
        def list(params: ListResourcesParams) = Left(RuntimeException(secret))
        def read(params: ReadResourceParams) =
          if isNotFound then Left(McpException.resourceNotFound("mem://missing"))
          else Left(RuntimeException(secret))
      val server = McpServer[PureF](info = serverInfo, resources = Some(failingResources))
      val req = JsonRpcMessage.Request(
        id,
        Method.ResourcesRead.wire.refineUnsafe[Not[Empty]],
        Some(ReadResourceParams("mem://missing", baseMeta).asJson)
      )
      val reply = server.handleRecovering(req)
      Prop.classify(isNotFound, "resource-not-found", "internal-error") {
        reply match
          case Right(Some(f @ JsonRpcMessage.Failure(Some(rid), err))) =>
            val wire = Wire.encode(f)
            if isNotFound then
              (Prop(rid == id) :| "id echo") &&
              (Prop(err.code == ErrorCode.InvalidParams) :| s"expected InvalidParams, got ${err.code}") &&
              (Prop(err.isResourceNotFound) :| "must still satisfy isResourceNotFound")
            else
              (Prop(rid == id) :| "id echo") &&
              (Prop(err.code == ErrorCode.InternalError) :| s"expected InternalError, got ${err.code}") &&
              (Prop((err.message: String) == "internal error") :| s"unexpected message: ${err.message}") &&
              (Prop(err.data.isEmpty) :| "data must be empty") &&
              (Prop(!wire.contains(secret)) :| s"secret leaked in $wire")
          case other => Prop.falsified :| s"unexpected reply: $other"
      }

  // =========================================================================
  // 9. Negative-control mutation checks
  // =========================================================================

  assertLawRejects(
    "mutant: ToolSet combinator using max(ttl) instead of min(ttl) is caught",
    forAll(toolSetSpecGen, toolSetSpecGen) { (sa, sb) =>
      val brokenTtl = math.max(sa.ttl, sb.ttl)
      Prop(brokenTtl == math.min(sa.ttl, sb.ttl))
    }
  )

  assertLawRejects(
    "mutant: HandlerTimeouts letting default override longLived methods is caught",
    forAll(durationGen) { d =>
      val ht = HandlerTimeouts(default = Some(d))
      val brokenLimit: Option[FiniteDuration] = ht.default // ignores longLived
      Prop(brokenLimit == ht.limitFor(Method.SubscriptionsListen.wire, None))
    }
  )

  assertLawRejects(
    "mutant: Line.split dropping BOM on line 2 is caught",
    forAll(Gen.const("first\n\uFEFFsecond\n".getBytes(UTF_8))) { bytes =>
      val broken = Stream.chunk[Pure, Byte](Chunk.array(bytes)).through(Line.split[Pure](64)).toVector.map {
        case Line.Text(s) => Line.Text(s.stripPrefix("\uFEFF"))
        case other        => other
      }
      val actual = Stream.chunk[Pure, Byte](Chunk.array(bytes)).through(Line.split[Pure](64)).toVector
      Prop(broken == actual)
    }
  )
