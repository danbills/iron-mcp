package ironmcp
package decisions
package http

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import ironmcp.laws.*
import ironmcp.protocol.{Method as _, Uri as _, *}
import ironmcp.server.{McpTool, RequestStateCodec, ToolSet}
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.`Content-Type`
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll
import org.typelevel.ci.CIString

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.TimeoutException
import scala.collection.immutable.ListMap
import scala.concurrent.duration.*

class GeminiHttpClientSuite extends LawSuite:

  private val secretKey: GeminiApiKey =
    GeminiApiKey.either("AIza-test-secret-do-not-leak-999").fold(e => fail(e), identity)

  private val testConfig: GeminiHttpClient.Config =
    GeminiHttpClient.Config(apiKey = secretKey, maxRetries = 2, baseBackoff = 100.millis, maxBackoff = 2.seconds)

  private final case class RecordedRequest(
      method: Method,
      uri: Uri,
      apiKeyHeader: Option[String],
      contentType: Option[MediaType],
      body: String
  )

  private final case class CannedResponse(
      status: Status,
      body: String,
      headers: Headers = Headers.empty
  )

  private def cannedServer(
      responses: List[CannedResponse]
  ): IO[(Client[IO], Ref[IO, Vector[RecordedRequest]])] =
    (Ref.of[IO, List[CannedResponse]](responses), Ref.of[IO, Vector[RecordedRequest]](Vector.empty)).mapN {
      (remaining, seen) =>
        val app = HttpApp[IO] { req =>
          req.bodyText.compile.string.flatMap { body =>
            val rec = RecordedRequest(
              method = req.method,
              uri = req.uri,
              apiKeyHeader = req.headers.get(CIString("x-goog-api-key")).map(_.head.value),
              contentType = req.headers.get[`Content-Type`].map(_.mediaType),
              body = body
            )
            seen.update(_ :+ rec) *>
              remaining.modify(all => (all.drop(1), all.headOption)).map {
                case Some(canned) =>
                  Response[IO](canned.status, headers = canned.headers)
                    .withContentType(`Content-Type`(MediaType.application.json))
                    .withEntity(canned.body)
                case None =>
                  Response[IO](Status.InternalServerError).withEntity("script exhausted")
              }
          }
        }
        (Client.fromHttpApp(app), seen)
    }

  private def okJsonResponse(body: String, withContentLength: Boolean = true): Response[IO] =
    val bytes = body.getBytes(UTF_8)
    val base  = Response[IO](Status.Ok).withContentType(`Content-Type`(MediaType.application.json))
    if withContentLength then base.withEntity(bytes)
    else base.withBodyStream(Stream.chunk(Chunk.array(bytes)))

  private def simpleNoulRequest(id: String = "ok"): DecisionRequest =
    DecisionRequest(
      model = GeminiDecision2.DefaultModelId,
      state = Json.fromString("ctx"),
      questions = ListMap(QuestionId.unsafe(id) -> QuestionSpec.Noul("Is it ok?"))
    )

  private def okNoulReply(key: String = "ok", p: Double = 0.92, pad: String = ""): String =
    val padField = if pad.isEmpty then "" else s""","pad":"$pad""""
    s"""{"answers":{"$key":{"type":"noul","noul":$p,"confidence":0.84}},"usage":{"total_input_tokens":15,"total_output_tokens":0}$padField}"""

  // ---------------------------------------------------------------------------
  // 1. Full Round-Trip: Noul, Choice, Score, and Dot-Prefixed Queries
  // ---------------------------------------------------------------------------

  test("GeminiHttpClient round-trips Noul, Choice, Score, and dot-prefixed ModelQuery via GeminiWireIdCodec"):
    val qNoul = ModelQuery.noul[GeminiDecision2](
      id = "is_oom",
      instructions = "Is this an OOM kill?",
      trueCriteria = Some("Process killed by OOM"),
      falseCriteria = Some("Normal exit")
    )
    val qScore = ModelQuery.ordinal[GeminiDecision2, String](
      id = "severity",
      instructions = "How severe?",
      levels = Seq("Low" -> "low", "Medium" -> "med", "High" -> "high")
    )
    val qChoice = ModelQuery.chooseRaw[GeminiDecision2](
      id = "area",
      instructions = "Owning area?",
      options = Seq("builds" -> Some("CI/sbt"), "infra" -> None)
    )
    // Dot-prefixed namespace -> produces "inc.is_oom", "inc.severity", "inc.area"
    val composite = (qNoul, qScore, qChoice).tupled.prefix("inc")

    val req  = composite.toRequest(GeminiDecision2.DefaultModelId, Json.fromString("OOM during sbt")).fold(e => fail(e.message), identity)
    val wire = GeminiCodec.validateRequest(req).fold(e => fail(e.message), identity)

    val kOom  = wire.codec.encode(QuestionId.unsafe("inc.is_oom")).getOrElse(fail("missing inc.is_oom wire key")).value
    val kSev  = wire.codec.encode(QuestionId.unsafe("inc.severity")).getOrElse(fail("missing inc.severity wire key")).value
    val kArea = wire.codec.encode(QuestionId.unsafe("inc.area")).getOrElse(fail("missing inc.area wire key")).value

    assert(!kOom.contains('.'))
    assert(!kSev.contains('.'))
    assert(!kArea.contains('.'))

    val cannedBody =
      s"""{"answers":{
         |  "$kOom":{"type":"noul","noul":0.98,"confidence":0.96},
         |  "$kSev":{"type":"score","score":1.8,"probabilities":{"0":0.05,"1":0.15,"2":0.80},"confidence":0.80},
         |  "$kArea":{"type":"choice","choice":"builds","probabilities":{"builds":0.88,"infra":0.12},"confidence":0.88}
         |},"usage":{"total_input_tokens":120,"total_output_tokens":0}}""".stripMargin

    val program = for
      (httpClient, seen) <- cannedServer(List(CannedResponse(Status.Ok, cannedBody)))
      gemini              = GeminiHttpClient[IO](httpClient, testConfig)
      out                <- gemini.runDefault(Json.fromString("OOM during sbt"), composite)
      recs               <- seen.get
    yield (out, recs)

    val (out, recs) = TestRuntime.run(program)
    assertEquals(recs.size, 1)
    assertEquals(recs.head.method, Method.POST)
    assertEquals(recs.head.uri.renderString, "https://generativelanguage.googleapis.com/v1beta/decisions")
    assertEquals(recs.head.apiKeyHeader, Some(secretKey.reveal))
    assertEquals(recs.head.contentType, Some(MediaType.application.json))
    assert(!recs.head.body.contains("inc.is_oom"), s"dot key leaked on wire: ${recs.head.body}")
    assert(recs.head.body.contains(s""""$kOom""""), recs.head.body)

    out match
      case Right((oom, sev, area)) =>
        assert(oom.isYes)
        assertEqualsDouble(oom.probability: Double, 0.98, 1e-12)
        assertEquals(sev.modalLevel, "high")
        assertEquals(area.choice, "builds")
        assert(area.gate(GeminiDecision2.balanced).isRight)
      case Left(err) =>
        fail(s"expected decoded tuple, got $err")

  // ---------------------------------------------------------------------------
  // 2. Base URL Normalization & Health
  // ---------------------------------------------------------------------------

  test("endpointUri normalizes root, /v1beta, /decisions, and trailing slashes; health succeeds without HTTP call"):
    val cases = List(
      "https://generativelanguage.googleapis.com"                    -> "https://generativelanguage.googleapis.com/v1beta/decisions",
      "https://generativelanguage.googleapis.com/"                   -> "https://generativelanguage.googleapis.com/v1beta/decisions",
      "https://generativelanguage.googleapis.com/v1beta"             -> "https://generativelanguage.googleapis.com/v1beta/decisions",
      "https://generativelanguage.googleapis.com/v1beta/"            -> "https://generativelanguage.googleapis.com/v1beta/decisions",
      "https://generativelanguage.googleapis.com/v1beta/decisions"   -> "https://generativelanguage.googleapis.com/v1beta/decisions",
      "https://generativelanguage.googleapis.com/v1beta/decisions//" -> "https://generativelanguage.googleapis.com/v1beta/decisions"
    )
    cases.foreach { case (raw, expected) =>
      val url = GeminiBaseUrl.either(raw).fold(e => fail(e), identity)
      assertEquals(GeminiHttpClient.endpointUri(url).map(_.renderString), Right(expected))
    }

    val program = for
      (httpClient, seen) <- cannedServer(Nil)
      gemini              = GeminiHttpClient[IO](httpClient, testConfig)
      h                  <- gemini.health
      recs               <- seen.get
    yield (h, recs)

    val (h, recs) = TestRuntime.run(program)
    assertEquals(recs.size, 0)
    assertEquals(h, Right(DeciderHealth("ok", Some("gemini-decision-2"), Some(true))))

  // ---------------------------------------------------------------------------
  // 3. Control-Plane Integration Proofs: RoutedTools + GuardedTools + ElicitationGate
  // ---------------------------------------------------------------------------

  private final case class EmptyArgs() derives WireCodec
  private final case class QueryArgs(q: NonEmptyString) derives WireCodec

  test("Integration: RoutedTools[IO, GeminiDecision2] routes caller-scoped tools over GeminiHttpClient"):
    val searchTool = McpTool[QueryArgs](name = "search_docs", description = "Search documentation") { args =>
      IO.pure(s"found: ${args.q}")
    }
    val deployTool = McpTool[EmptyArgs](name = "deploy_prod", description = "Deploy to production") { _ =>
      IO.pure("deployed")
    }
    val tools = ToolSet.of(searchTool, deployTool)

    val routeReply =
      """{"answers":{"route_tool":{"type":"choice","choice":"search_docs","probabilities":{"search_docs":0.91,"deploy_prod":0.09},"confidence":0.91}},"usage":{"total_input_tokens":80,"total_output_tokens":0}}"""

    val program = for
      (httpClient, seen) <- cannedServer(List(CannedResponse(Status.Ok, routeReply)))
      gemini              = GeminiHttpClient[IO](httpClient, testConfig)
      router              = RoutedTools[IO, GeminiDecision2](
                              tools,
                              gemini,
                              RoutedTools.Config[GeminiDecision2](threshold = GeminiDecision2.ToolRouting.balanced)
                            )
      res  <- router.route("find the retry policy docs")
      recs <- seen.get
    yield (res, recs)

    val (res, recs) = TestRuntime.run(program)
    assertEquals(recs.size, 1)
    assert(recs.head.body.contains(""""model":"gemini-decision-2""""))
    res match
      case RouteResult.Matched(selected, tool, alts) =>
        assertEquals(selected.value, "search_docs")
        assertEquals(tool.name: String, "search_docs")
        assertEquals(alts.headOption.map(_.id), Some("search_docs"))
      case other =>
        fail(s"expected Matched(search_docs), got $other")

  test("Integration: GuardedTools[IO, GeminiDecision2] + ElicitationGate + OutputPiiShield over GeminiHttpClient"):
    val secretOutput = "user-ssn=123-45-6789"
    val callsRef     = TestRuntime.run(Ref.of[IO, Int](0))
    val sensitiveTool = McpTool[QueryArgs](name = "export_user", description = "Export user record") { _ =>
      callsRef.update(_ + 1).as(secretOutput)
    }
    val tools = ToolSet.of(sensitiveTool)

    val elicitMeta = RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities(elicitation = Some(ElicitationCapability(form = Some(JsonObject.empty))))
    )
    val hmacCodec = RequestStateCodec.hmac("test-hmac-secret-32-bytes-minimum!".getBytes(UTF_8), ttl = 5.minutes)
    val gate      = ElicitationGate.hmac[IO](hmacCodec, principal = Some("alice"))

    // 1) Prompt injection -> hard block (0 underlying calls)
    val injectionReply =
      """{"answers":{
        |  "prompt_injection":{"type":"noul","noul":0.95,"confidence":0.90},
        |  "risk_tier":{"type":"score","score":0.0,"probabilities":{"0":0.95,"1":0.05,"2":0.0,"3":0.0},"confidence":0.95},
        |  "pii_in_args":{"type":"noul","noul":0.02,"confidence":0.96},
        |  "scope_matches":{"type":"noul","noul":0.95,"confidence":0.90}
        |}}""".stripMargin

    // 2) SensitiveWrite -> requires ElicitationGate confirmation
    val sensitiveReply =
      """{"answers":{
        |  "prompt_injection":{"type":"noul","noul":0.02,"confidence":0.96},
        |  "risk_tier":{"type":"score","score":2.0,"probabilities":{"0":0.02,"1":0.05,"2":0.90,"3":0.03},"confidence":0.90},
        |  "pii_in_args":{"type":"noul","noul":0.03,"confidence":0.94},
        |  "scope_matches":{"type":"noul","noul":0.96,"confidence":0.92}
        |}}""".stripMargin

    // 3) Post-call Output PII Shield flags leaked SSN in tool output -> redacts!
    val outputPiiReply =
      """{"answers":{"contains_secret_or_pii":{"type":"noul","noul":0.94,"confidence":0.88}}}"""

    val program = for
      (httpClient, seen) <- cannedServer(
                              List(
                                CannedResponse(Status.Ok, injectionReply),
                                CannedResponse(Status.Ok, sensitiveReply),
                                CannedResponse(Status.Ok, outputPiiReply)
                              )
                            )
      gemini  = GeminiHttpClient[IO](httpClient, testConfig)
      guarded = GuardedTools[IO, GeminiDecision2](
                  underlying = tools,
                  client = gemini,
                  config = GuardedTools.Config.geminiBalanced(
                    outputPiiShield = Some(OutputPiiShieldConfig.geminiDefault())
                  ),
                  elicitationGate = Some(gate)
                )
      argsObj = JsonObject("q" -> Json.fromString("alice"))
      call1  <- guarded.call(CallToolParams(name = "export_user", _meta = elicitMeta, arguments = Some(argsObj)))
      call2  <- guarded.call(CallToolParams(name = "export_user", _meta = elicitMeta, arguments = Some(argsObj)))
      call3 <- call2 match
                 case req: InputRequiredResult =>
                   val accept = ElicitResult(
                     action = ElicitAction.Accept,
                     content = Some(JsonObject("confirmed" -> Json.True))
                   )
                   guarded.call(
                     CallToolParams(
                       name = "export_user",
                       _meta = elicitMeta,
                       arguments = Some(argsObj),
                       requestState = req.requestState,
                       inputResponses = Some(Map(ElicitationGate.DefaultRequestKey -> accept.asJson))
                     )
                   )
                 case other =>
                   IO.raiseError(new AssertionError(s"expected InputRequiredResult, got $other"))
      execs <- callsRef.get
      recs  <- seen.get
    yield (call1, call2, call3, execs, recs)

    val (call1, call2, call3, execs, recs) = TestRuntime.run(program)
    assertEquals(recs.size, 3)
    assertEquals(execs, 1, "underlying tool must run only after confirmed elicitation")

    call1 match
      case res: CallToolResult =>
        assertEquals(res.isError, Some(true))
        assert(res.content.toString.contains("prompt injection"))
      case other => fail(s"expected blocked CallToolResult, got $other")

    assert(call2.isInstanceOf[InputRequiredResult], s"expected elicitation challenge, got $call2")

    call3 match
      case res: CallToolResult =>
        assertEquals(res.isError, Some(true))
        assert(!res.content.toString.contains(secretOutput), "output PII shield failed to redact SSN")
        assert(res.content.toString.contains("REDACTED"))
      case other => fail(s"expected redacted CallToolResult, got $other")

  // ---------------------------------------------------------------------------
  // 4. Pre-HTTP InvalidRequest (Zero HTTP Calls) & Secret Redaction
  // ---------------------------------------------------------------------------

  test("Pre-HTTP invalid request fails with InvalidQuery and makes ZERO HTTP calls"):
    val badReq = DecisionRequest(
      model = GeminiDecision2.DefaultModelId,
      state = Json.fromString("ctx"),
      questions = ListMap(
        QuestionId.unsafe("c") -> QuestionSpec.Choice("Pick", Vector("only_one" -> None))
      )
    )
    val program = for
      (httpClient, seen) <- cannedServer(Nil)
      gemini              = GeminiHttpClient[IO](httpClient, testConfig)
      res                <- gemini.decide(badReq)
      recs               <- seen.get
    yield (res, recs)

    val (res, recs) = TestRuntime.run(program)
    assertEquals(recs.size, 0, "invalid request must never touch HTTP client")
    assert(res.left.exists(_.isInstanceOf[DecisionError.InvalidQuery]), s"expected InvalidQuery, got $res")

  test("GeminiApiKey is redacted from Config.toString, 4xx/5xx error bodies, malformed JSON, and transport errors"):
    assert(!testConfig.toString.contains(secretKey.reveal))
    assert(testConfig.toString.contains("<redacted>"))

    val noRetryCfg = testConfig.copy(maxRetries = 0)
    val program = for
      (c400, _) <- cannedServer(List(CannedResponse(Status.BadRequest, s"invalid key ${secretKey.reveal}")))
      r400      <- GeminiHttpClient[IO](c400, noRetryCfg).decide(simpleNoulRequest())

      (c500, _) <- cannedServer(List(CannedResponse(Status.InternalServerError, s"upstream leak ${secretKey.reveal}")))
      r500      <- GeminiHttpClient[IO](c500, noRetryCfg).decide(simpleNoulRequest())

      (cBadJson, _) <- cannedServer(List(CannedResponse(Status.Ok, s"not json ${secretKey.reveal}")))
      rBadJson      <- GeminiHttpClient[IO](cBadJson, noRetryCfg).decide(simpleNoulRequest())

      failingApp = HttpApp[IO](_ => IO.raiseError(new IOException(s"failed with ${secretKey.reveal}")))
      rIo       <- GeminiHttpClient[IO](Client.fromHttpApp(failingApp), noRetryCfg).decide(simpleNoulRequest())
    yield List(r400, r500, rBadJson, rIo)

    val results = TestRuntime.run(program)
    results.foreach {
      case Left(err) =>
        assert(!err.message.contains(secretKey.reveal), s"API key leaked in error: ${err.message}")
      case Right(ok) =>
        fail(s"expected failure, got $ok")
    }

  // ---------------------------------------------------------------------------
  // 5. Retry Classification & Retry-After Virtual-Time Law (TestRuntime)
  // ---------------------------------------------------------------------------

  private enum RetryScenario:
    case Retry408
    case Retry429Fractional
    case Retry429Clamped
    case Retry500
    case Retry503WithRetryAfter
    case RetryIoException
    case RetryTimeoutException
    case NonRetryable400
    case NonRetryable401
    case NonRetryable403
    case NonRetryable404
    case NonRetryableMalformedJson

  checkLaws(
    Laws.of("GeminiHttpClient retry classification")(
      Law(
        "retries 408/429/5xx (honoring clamped Retry-After) and IO/Timeout exceptions; never retries other 4xx or malformed JSON",
        forAll(
          Gen.oneOf(RetryScenario.values.toSeq),
          Gen.choose(1, 3),
          Gen.oneOf(true, false)
        ) { (scenario, maxRetries, shouldRecover) =>
          val baseBackoff = 200.millis
          val maxBackoff  = 5.seconds
          val failCount   = if shouldRecover then math.max(1, maxRetries) else maxRetries + 2

          val rt = TestRuntime(seed = 77L)
          val program = for
            attemptsRef <- Ref.of[IO, Int](0)
            app = HttpApp[IO] { _ =>
              attemptsRef.modify(n => (n + 1, n + 1)).flatMap { attempt =>
                if attempt > failCount then IO.pure(okJsonResponse(okNoulReply()))
                else
                  scenario match
                    case RetryScenario.Retry408 =>
                      IO.pure(Response[IO](Status.RequestTimeout).withEntity("timeout"))
                    case RetryScenario.Retry429Fractional =>
                      IO.pure(
                        Response[IO](Status.TooManyRequests)
                          .putHeaders(Header.Raw(CIString("Retry-After"), "0.5"))
                          .withEntity("rate limited")
                      )
                    case RetryScenario.Retry429Clamped =>
                      IO.pure(
                        Response[IO](Status.TooManyRequests)
                          .putHeaders(Header.Raw(CIString("Retry-After"), "120"))
                          .withEntity("throttled")
                      )
                    case RetryScenario.Retry500 =>
                      IO.pure(Response[IO](Status.InternalServerError).withEntity("oops"))
                    case RetryScenario.Retry503WithRetryAfter =>
                      IO.pure(
                        Response[IO](Status.ServiceUnavailable)
                          .putHeaders(Header.Raw(CIString("Retry-After"), "1"))
                          .withEntity("unavailable")
                      )
                    case RetryScenario.RetryIoException =>
                      IO.raiseError(new IOException("connection reset"))
                    case RetryScenario.RetryTimeoutException =>
                      IO.raiseError(new TimeoutException("read timed out"))
                    case RetryScenario.NonRetryable400 =>
                      IO.pure(Response[IO](Status.BadRequest).withEntity("bad request"))
                    case RetryScenario.NonRetryable401 =>
                      IO.pure(Response[IO](Status.Unauthorized).withEntity("unauthorized"))
                    case RetryScenario.NonRetryable403 =>
                      IO.pure(Response[IO](Status.Forbidden).withEntity("forbidden"))
                    case RetryScenario.NonRetryable404 =>
                      IO.pure(Response[IO](Status.NotFound).withEntity("not found"))
                    case RetryScenario.NonRetryableMalformedJson =>
                      IO.pure(okJsonResponse("""{"answers": {broken"""))
              }
            }
            cfg = GeminiHttpClient.Config(
              apiKey = secretKey,
              maxRetries = maxRetries,
              baseBackoff = baseBackoff,
              maxBackoff = maxBackoff
            )
            client   = GeminiHttpClient[IO](Client.fromHttpApp(app), cfg)
            res     <- client.decide(simpleNoulRequest())
            attempts <- attemptsRef.get
          yield (res, attempts)

          val (res, attempts) = rt.run(program, tickAllTimers = true)
          val elapsed         = rt.now

          val expected: Prop = scenario match
            case RetryScenario.NonRetryable400 | RetryScenario.NonRetryable401 | RetryScenario.NonRetryable403 |
                RetryScenario.NonRetryable404 =>
              Prop(attempts == 1 && elapsed == Duration.Zero && res.left.exists(_.isInstanceOf[DecisionError.Rejected])) :|
                s"non-retryable 4xx failed: attempts=$attempts elapsed=$elapsed res=$res"
            case RetryScenario.NonRetryableMalformedJson =>
              Prop(attempts == 1 && elapsed == Duration.Zero && res.left.exists(_.isInstanceOf[DecisionError.InvalidResponse])) :|
                s"malformed JSON retried: attempts=$attempts elapsed=$elapsed res=$res"
            case _ =>
              val expectedAttempts = if shouldRecover then failCount + 1 else 1 + maxRetries
              val retriesDone      = expectedAttempts - 1
              val expectedElapsed: FiniteDuration = scenario match
                case RetryScenario.Retry429Fractional => 500.millis * retriesDone.toLong
                case RetryScenario.Retry429Clamped    => maxBackoff * retriesDone.toLong
                case RetryScenario.Retry503WithRetryAfter => 1.second * retriesDone.toLong
                case _ =>
                  (0 until retriesDone).foldLeft(Duration.Zero: FiniteDuration) { (acc, i) =>
                    acc + GeminiHttpClient.backoffForAttempt(i, baseBackoff, maxBackoff)
                  }
              val outcomeOk =
                if shouldRecover then res.isRight
                else
                  scenario match
                    case RetryScenario.RetryIoException | RetryScenario.RetryTimeoutException =>
                      res.left.exists {
                        case DecisionError.TransportError(_, true, _) => true
                        case _                                        => false
                      }
                    case _ =>
                      res.left.exists(_.isInstanceOf[DecisionError.Rejected])
              Prop(attempts == expectedAttempts && elapsed == expectedElapsed && outcomeOk) :|
                s"$scenario: attempts=$attempts (exp $expectedAttempts), elapsed=$elapsed (exp $expectedElapsed), res=$res"

          Prop.collect(scenario.toString)(expected)
        },
        coverage = RetryScenario.values.toList.map(s => Coverage.hit(s.toString, minCount = 2)),
        scale = 3.0
      )
    )
  )

  // ---------------------------------------------------------------------------
  // 6. Bounded Response Byte Cap Law
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "GeminiHttpClient enforces maxResponseBytes (Content-Length fast-path & chunked overflow) with zero retries",
    Coverage.atLeast("within-cap", 0.10),
    Coverage.atLeast("exact-cap", 0.10),
    Coverage.atLeast("over-cap-chunked", 0.10),
    Coverage.atLeast("over-cap-content-length", 0.10)
  ):
    val genCase = for
      mode  <- Gen.oneOf("within-cap", "exact-cap", "over-cap-chunked", "over-cap-content-length")
      extra <- Gen.choose(1, 64)
    yield (mode, extra)

    forAll(genCase) { case (mode, extra) =>
      val baseBody = okNoulReply(pad = "a" * 32)
      val bodyLen  = baseBody.getBytes(UTF_8).length

      val (cap, expectOk) = mode match
        case "within-cap"              => (bodyLen + extra, true)
        case "exact-cap"               => (bodyLen, true)
        case "over-cap-chunked"        => (bodyLen - 1, false)
        case "over-cap-content-length" => (bodyLen - 1, false)

      val program = for
        attemptsRef <- Ref.of[IO, Int](0)
        app = HttpApp[IO] { _ =>
          attemptsRef.update(_ + 1) *> {
            val bytes = baseBody.getBytes(UTF_8)
            val base  = Response[IO](Status.Ok).withContentType(`Content-Type`(MediaType.application.json))
            mode match
              case "over-cap-content-length" =>
                IO.pure(base.putHeaders(Header.Raw(CIString("Content-Length"), (cap + extra).toString)))
              case "within-cap" =>
                IO.pure(base.withEntity(bytes))
              case _ =>
                IO.pure(base.withBodyStream(Stream.chunk(Chunk.array(bytes))))
          }
        }
        cfg = GeminiHttpClient.Config(apiKey = secretKey, maxResponseBytes = cap, maxRetries = 3)
        client   = GeminiHttpClient[IO](Client.fromHttpApp(app), cfg)
        res     <- client.decide(simpleNoulRequest())
        attempts <- attemptsRef.get
      yield (res, attempts)

      val (res, attempts) = TestRuntime.run(program)

      val check =
        if expectOk then Prop(res.isRight && attempts == 1) :| s"expected success, got $res"
        else
          val isOverflow = res match
            case Left(DecisionError.InvalidResponse(detail)) => detail.contains("maxResponseBytes")
            case _                                           => false
          Prop(isOverflow && attempts == 1) :| s"expected overflow with 0 retries, got res=$res attempts=$attempts"

      Prop.collect(mode)(check)
    }

  // ---------------------------------------------------------------------------
  // 7. Negative-Control Mutation Checks
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant: leaking raw API key into Rejected body violates secret redaction law",
    forAll(Gen.alphaNumStr.suchThat(_.nonEmpty)) { suffix =>
      val rawKey = s"AIza-$suffix"
      val body   = s"error for $rawKey"
      // Broken mutant forgets to redact
      Prop(!body.contains(rawKey))
    }
  )

  assertLawRejects(
    "mutant: retrying 400 Bad Request violates non-retryable 4xx law",
    forAll(Gen.oneOf(400, 401, 403, 404, 422)) { code =>
      val brokenRetryable = code >= 400 && code < 500
      Prop(!brokenRetryable)
    }
  )
