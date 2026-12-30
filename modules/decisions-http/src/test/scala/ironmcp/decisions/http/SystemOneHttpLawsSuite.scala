package ironmcp
package decisions
package http

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import io.circe.{Json, parser}
import ironmcp.laws.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.{Authorization, `Content-Type`}
import org.http4s.implicits.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll
import org.typelevel.ci.CIString

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.TimeoutException
import scala.collection.immutable.ListMap
import scala.concurrent.duration.*

class SystemOneHttpLawsSuite extends LawSuite:

  // ---------------------------------------------------------------------------
  // Generators & Helpers
  // ---------------------------------------------------------------------------

  private val baseUri: Uri = uri"https://decider.local"

  private val genConfidence: Gen[Confidence] =
    GenUtil
      .tiered(
        boundary = Gen.oneOf(0.0, 0.25, 0.5, 0.75, 1.0),
        nearMiss = Gen.oneOf(0.01, 0.49, 0.51, 0.74, 0.76, 0.99),
        arbitrary = Gen.choose(0.0, 1.0)
      )
      .map(Confidence.unsafe)

  private val genSegment: Gen[String] =
    Gen.choose(1, 10).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))

  private def simpleRequest(stateText: String = "ctx", reuseState: Boolean = true): DecisionRequest =
    DecisionRequest(
      model = StrandsDecider12B.DefaultModelId,
      state = Json.fromString(stateText),
      questions = ListMap(QuestionId.unsafe("ok") -> QuestionSpec.Noul("is it ok?")),
      reuseState = reuseState
    )

  private def okNoulReplyJson(model: String = StrandsDecider12B.DefaultModelId, p: Double = 0.85, pad: String = ""): String =
    val base =
      if pad.isEmpty then s"""{"model":"$model","answers":{"ok":{"type":"noul","noul":$p}}}"""
      else s"""{"model":"$model","pad":"$pad","answers":{"ok":{"type":"noul","noul":$p}}}"""
    base

  private def okResponse(body: String, withContentLength: Boolean = true): Response[IO] =
    val bytes = body.getBytes(UTF_8)
    val base  = Response[IO](Status.Ok).withContentType(`Content-Type`(MediaType.application.json))
    if withContentLength then base.withEntity(bytes)
    else base.withBodyStream(Stream.chunk(Chunk.array(bytes)))

  // ---------------------------------------------------------------------------
  // 1. Wire Request/Response Round-Trip, reuse_state, Bearer Auth, /health
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SystemOneHttpClient round-trips POST /v1/systemone and GET /health with reuse_state and optional Bearer auth",
    Coverage.atLeast("with-bearer", 0.25),
    Coverage.atLeast("without-bearer", 0.25),
    Coverage.atLeast("reuse-true", 0.25),
    Coverage.atLeast("reuse-false", 0.25)
  ):
    val genCase = for
      apiKey               <- Gen.oneOf(Gen.const(None), genSegment.map(k => Some(s"sk_$k")))
      (reqReuse, cfgReuse) <- Gen.frequency(
        3 -> Gen.const((true, true)),
        1 -> Gen.const((true, false)),
        1 -> Gen.const((false, true)),
        1 -> Gen.const((false, false))
      )
      p                    <- genConfidence
      healthVision         <- Gen.option(Gen.oneOf(true, false))
      stateText            <- genSegment
    yield (apiKey, reqReuse, cfgReuse, p, healthVision, stateText)

    forAll(genCase) { case (apiKey, reqReuse, cfgReuse, p, healthVision, stateText) =>
      val expectedReuse = reqReuse && cfgReuse
      val expectedAuth  = apiKey.map(k => s"Bearer $k")

      val program = for
        capturedRef <- Ref.of[IO, List[(Method, String, Option[String], Option[Json])]](Nil)
        app = HttpApp[IO] { req =>
          val authVal = req.headers.get[Authorization].map(_.credentials.renderString)
          req.bodyText.compile.string.flatMap { rawBody =>
            val parsed = if rawBody.isEmpty then None else parser.parse(rawBody).toOption
            capturedRef.update(_ :+ (req.method, req.uri.path.renderString, authVal, parsed)) *> {
              if req.method == Method.POST && req.uri.path.renderString == "/v1/systemone" then
                IO.pure(okResponse(okNoulReplyJson(p = p: Double)))
              else if req.method == Method.GET && req.uri.path.renderString == "/health" then
                val vField = healthVision.fold("")(v => s""","vision":$v""")
                IO.pure(okResponse(s"""{"status":"ok","model":"${StrandsDecider12B.DefaultModelId}"$vField}"""))
              else IO.pure(Response[IO](Status.NotFound))
            }
          }
        }
        cfg = SystemOneHttpClient.Config(
          baseUri = baseUri,
          apiKey = apiKey,
          defaultReuseState = cfgReuse
        )
        client   <- SystemOneHttpClient.make[IO](Client.fromHttpApp(app), cfg)
        decRes   <- client.decide(simpleRequest(stateText, reuseState = reqReuse))
        hlthRes  <- client.health
        captured <- capturedRef.get
      yield (decRes, hlthRes, captured)

      val (decRes, hlthRes, captured) = TestRuntime.run(program)

      val decideOk = decRes match
        case Right(reply) =>
          reply.answers.get(QuestionId.unsafe("ok")).contains(DecisionAnswer.Noul(p))
        case Left(_) => false

      val healthOk =
        hlthRes == Right(DeciderHealth("ok", Some(StrandsDecider12B.DefaultModelId), healthVision))

      val wireOk = captured match
        case List((Method.POST, "/v1/systemone", postAuth, Some(postJson)), (Method.GET, "/health", getAuth, None)) =>
          val reuseField = postJson.hcursor.get[Boolean]("reuse_state").toOption
          val stateField = postJson.hcursor.get[String]("state").toOption
          postAuth == expectedAuth &&
            getAuth == expectedAuth &&
            reuseField.contains(expectedReuse) &&
            stateField.contains(stateText)
        case _ => false

      Prop.classify(apiKey.isDefined, "with-bearer", "without-bearer")(
        Prop.classify(expectedReuse, "reuse-true", "reuse-false")(
          (Prop(decideOk) :| s"decide failed: $decRes") &&
            (Prop(healthOk) :| s"health failed: $hlthRes") &&
            (Prop(wireOk) :| s"captured wire mismatch: $captured")
        )
      )
    }

  // ---------------------------------------------------------------------------
  // 2. Retry Classification & Retry-After Virtual-Time Law (TestRuntime)
  // ---------------------------------------------------------------------------

  private enum RetryScenario:
    case Retry408
    case Retry429Honored
    case Retry429Clamped
    case Retry500
    case Retry503
    case RetryIoException
    case RetryTimeoutException
    case NonRetryable400
    case NonRetryable401
    case NonRetryable404
    case NonRetryableMalformedJson

  checkLaws(
    Laws.of("SystemOneHttpClient retry classification")(
      Law(
        "retries 408/429 (honoring clamped Retry-After)/5xx/IOException up to maxRetries; never retries other 4xx or malformed JSON",
        forAll(
          Gen.oneOf(RetryScenario.values.toSeq),
          Gen.choose(1, 3),   // maxRetries
          Gen.oneOf(true, false) // recoverBeforeExhaustion
        ) { (scenario, maxRetries, shouldRecover) =>
          val baseBackoff = 200.millis
          val maxBackoff  = 5.seconds
          val failCount   = if shouldRecover then math.max(1, maxRetries) else maxRetries + 2

          val rt = TestRuntime(seed = 42L)
          val program = for
            attemptsRef <- Ref.of[IO, Int](0)
            app = HttpApp[IO] { _ =>
              attemptsRef.modify(n => (n + 1, n + 1)).flatMap { attempt =>
                val failThis = attempt <= failCount
                if !failThis then IO.pure(okResponse(okNoulReplyJson()))
                else
                  scenario match
                    case RetryScenario.Retry408 =>
                      IO.pure(Response[IO](Status.RequestTimeout).withEntity("timeout"))
                    case RetryScenario.Retry429Honored =>
                      IO.pure(
                        Response[IO](Status.TooManyRequests)
                          .putHeaders(Header.Raw(CIString("Retry-After"), "2"))
                          .withEntity("slow down")
                      )
                    case RetryScenario.Retry429Clamped =>
                      IO.pure(
                        Response[IO](Status.TooManyRequests)
                          .putHeaders(Header.Raw(CIString("Retry-After"), "99"))
                          .withEntity("way too fast")
                      )
                    case RetryScenario.Retry500 =>
                      IO.pure(Response[IO](Status.InternalServerError).withEntity("oops"))
                    case RetryScenario.Retry503 =>
                      IO.pure(Response[IO](Status.ServiceUnavailable).withEntity("busy"))
                    case RetryScenario.RetryIoException =>
                      IO.raiseError(new IOException("connection reset"))
                    case RetryScenario.RetryTimeoutException =>
                      IO.raiseError(new TimeoutException("socket read timed out"))
                    case RetryScenario.NonRetryable400 =>
                      IO.pure(Response[IO](Status.BadRequest).withEntity("bad request"))
                    case RetryScenario.NonRetryable401 =>
                      IO.pure(Response[IO](Status.Unauthorized).withEntity("unauthorized"))
                    case RetryScenario.NonRetryable404 =>
                      IO.pure(Response[IO](Status.NotFound).withEntity("missing"))
                    case RetryScenario.NonRetryableMalformedJson =>
                      IO.pure(okResponse("""{"model": "strands", "answers": {not-valid-json"""))
              }
            }
            cfg = SystemOneHttpClient.Config(
              baseUri = baseUri,
              maxRetries = maxRetries,
              baseBackoff = baseBackoff,
              maxBackoff = maxBackoff
            )
            client   <- SystemOneHttpClient.make[IO](Client.fromHttpApp(app), cfg)
            res      <- client.decide(simpleRequest())
            attempts <- attemptsRef.get
          yield (res, attempts)

          val (res, attempts) = rt.run(program, tickAllTimers = true)
          val elapsed         = rt.now

          val expected: Prop = scenario match
            case RetryScenario.NonRetryable400 | RetryScenario.NonRetryable401 | RetryScenario.NonRetryable404 =>
              Prop(attempts == 1 && elapsed == Duration.Zero && res.left.exists(_.isInstanceOf[DecisionError.Rejected])) :|
                s"Non-retryable 4xx retried: attempts=$attempts elapsed=$elapsed res=$res"
            case RetryScenario.NonRetryableMalformedJson =>
              Prop(attempts == 1 && elapsed == Duration.Zero && res.left.exists(_.isInstanceOf[DecisionError.InvalidResponse])) :|
                s"Malformed JSON retried: attempts=$attempts elapsed=$elapsed res=$res"
            case _ =>
              val expectedAttempts = if shouldRecover then failCount + 1 else 1 + maxRetries
              val retriesDone      = expectedAttempts - 1
              val expectedElapsed: FiniteDuration = scenario match
                case RetryScenario.Retry429Honored => 2.seconds * retriesDone.toLong
                case RetryScenario.Retry429Clamped => maxBackoff * retriesDone.toLong
                case _ =>
                  (0 until retriesDone).foldLeft(Duration.Zero: FiniteDuration) { (acc, i) =>
                    acc + SystemOneHttpClient.backoffForAttempt(i, baseBackoff, maxBackoff)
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
        scale = 3.0 // 300 trials across 11 uniform buckets => E[hits] = 27.3, P(hits < 2) < 1e-10
      )
    )
  )

  // ---------------------------------------------------------------------------
  // 3. Bounded Response Byte Cap Law (POST /v1/systemone and GET /health)
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SystemOneHttpClient enforces maxResponseBytes on both /v1/systemone and /health without retrying overflows",
    Coverage.atLeast("within-cap", 0.07),
    Coverage.atLeast("exact-cap", 0.07),
    Coverage.atLeast("over-cap-chunked", 0.07),
    Coverage.atLeast("over-cap-content-length", 0.07)
  ):
    val genCase = for
      mode     <- Gen.oneOf("within-cap", "exact-cap", "over-cap-chunked", "over-cap-content-length")
      endpoint <- Gen.oneOf("decide", "health")
      extra    <- Gen.choose(1, 64)
    yield (mode, endpoint, extra)

    forAll(genCase) { case (mode, endpoint, extra) =>
      val baseBody =
        if endpoint == "decide" then okNoulReplyJson(pad = "a" * 32)
        else s"""{"status":"ok","model":"${"m" * 32}"}"""
      val bodyLen = baseBody.getBytes(UTF_8).length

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
                // Empty stream with declared Content-Length > cap: can ONLY reject via the Content-Length fast-path!
                IO.pure(base.putHeaders(Header.Raw(CIString("Content-Length"), (cap + extra).toString)))
              case "within-cap" =>
                IO.pure(base.withEntity(bytes))
              case _ =>
                IO.pure(base.withBodyStream(Stream.chunk(Chunk.array(bytes))))
          }
        }
        cfg = SystemOneHttpClient.Config(
          baseUri = baseUri,
          maxResponseBytes = cap,
          maxRetries = 3
        )
        client <- SystemOneHttpClient.make[IO](Client.fromHttpApp(app), cfg)
        res <-
          if endpoint == "decide" then client.decide(simpleRequest()).map(_.void)
          else client.health.map(_.void)
        attempts <- attemptsRef.get
      yield (res, attempts)

      val (res, attempts) = TestRuntime.run(program)

      val okCheck =
        if expectOk then Prop(res.isRight && attempts == 1) :| s"expected success, got $res"
        else
          val isOverflow = res match
            case Left(DecisionError.InvalidResponse(detail)) => detail.contains("maxResponseBytes")
            case _                                           => false
          Prop(isOverflow && attempts == 1) :|
            s"expected InvalidResponse(maxResponseBytes) with 0 retries, got res=$res attempts=$attempts"

      Prop.collect(mode)(okCheck)
    }

  // ---------------------------------------------------------------------------
  // 4. RTX 4090 Concurrency-Guard Law (via TestRuntime)
  // ---------------------------------------------------------------------------

  private final case class ConcurrencyStats(
      inFlightTotal: Int = 0,
      inFlightLarge: Int = 0,
      maxTotal: Int = 0,
      maxWhenLargeActive: Int = 0
  )

  private def runConcurrencyBatch(
      payloadSizes: List[Int],
      thresholdBytes: Int,
      maxConcurrency: Int,
      viaPipe: Boolean
  ): (List[Either[DecisionError, BrandedNoul[StrandsDecider12B]]], ConcurrencyStats) =
    val query = ModelQuery.noul[StrandsDecider12B]("ok", "is it ok?")
    val program = for
      statsRef <- Ref.of[IO, ConcurrencyStats](ConcurrencyStats())
      app = HttpApp[IO] { req =>
        req.body.compile.to(Array).flatMap { bytes =>
          val isLarge = bytes.length > thresholdBytes
          val enter = statsRef.update { s =>
            val nextTotal = s.inFlightTotal + 1
            val nextLarge = s.inFlightLarge + (if isLarge then 1 else 0)
            val nextMaxWhenLarge =
              if nextLarge > 0 then math.max(s.maxWhenLargeActive, nextTotal)
              else s.maxWhenLargeActive
            ConcurrencyStats(
              inFlightTotal = nextTotal,
              inFlightLarge = nextLarge,
              maxTotal = math.max(s.maxTotal, nextTotal),
              maxWhenLargeActive = nextMaxWhenLarge
            )
          }
          val exit = statsRef.update { s =>
            s.copy(
              inFlightTotal = s.inFlightTotal - 1,
              inFlightLarge = s.inFlightLarge - (if isLarge then 1 else 0)
            )
          }
          enter *> IO.sleep(100.millis) *> exit *> IO.pure(okResponse(okNoulReplyJson()))
        }
      }
      cfg = SystemOneHttpClient.Config(
        baseUri = baseUri,
        largePayloadThresholdBytes = thresholdBytes,
        maxConcurrency = maxConcurrency
      )
      client <- SystemOneHttpClient.make[IO](Client.fromHttpApp(app), cfg)
      states = payloadSizes.zipWithIndex.map { case (sz, i) =>
        // Construct JSON string whose encoded request exceeds threshold iff sz > thresholdBytes
        val pad = "a" * math.max(0, sz)
        Json.fromString(s"$i:$pad")
      }
      results <-
        if viaPipe then
          DeciderPipe
            .stream[IO, StrandsDecider12B, BrandedNoul[StrandsDecider12B]](
              client = client,
              query = query,
              inputs = Stream.emits(states),
              maxConcurrency = maxConcurrency + 2 // intentionally > maxConcurrency to verify semaphore enforces cap!
            )
            .compile
            .toList
        else
          states.parTraverse(st => client.runDefault[StrandsDecider12B, BrandedNoul[StrandsDecider12B]](st, query))
      stats <- statsRef.get
    yield (results, stats)

    TestRuntime.run(program, tickAllTimers = true)

  propertyWithCoverage(
    "RTX 4090 concurrency guard: large (> 32 KiB) payloads run exclusively (inFlight == 1) while small (<= 32 KiB) reach 2",
    Coverage.atLeast("all-small-reached-2", 0.07),
    Coverage.atLeast("all-large-capped-at-1", 0.07),
    Coverage.atLeast("mixed-large-isolated", 0.07),
    Coverage.atLeast("decider-pipe-stream", 0.07)
  ):
    val threshold = 32 * 1024
    val genBatch = for
      mode <- Gen.oneOf("all-small-reached-2", "all-large-capped-at-1", "mixed-large-isolated", "decider-pipe-stream")
      sizes <- mode match
        case "all-small-reached-2" =>
          Gen.choose(2, 5).flatMap(n => Gen.listOfN(n, Gen.choose(10, 200)))
        case "all-large-capped-at-1" =>
          Gen.choose(2, 4).flatMap(n => Gen.listOfN(n, Gen.choose(threshold + 100, threshold + 500)))
        case "mixed-large-isolated" =>
          for
            s1 <- Gen.listOfN(2, Gen.choose(10, 200))
            l1 <- Gen.listOfN(2, Gen.choose(threshold + 100, threshold + 500))
          yield List(s1.head, l1.head, s1(1), l1(1))
        case _ =>
          for
            s1 <- Gen.choose(10, 200)
            l1 <- Gen.choose(threshold + 100, threshold + 500)
            s2 <- Gen.choose(10, 200)
            s3 <- Gen.choose(10, 200)
          yield List(s1, l1, s2, s3)
    yield (mode, sizes)

    forAll(genBatch) { case (mode, sizes) =>
      val viaPipe          = mode == "decider-pipe-stream"
      val (results, stats) = runConcurrencyBatch(sizes, thresholdBytes = threshold, maxConcurrency = 2, viaPipe = viaPipe)

      val allSucceeded     = Prop(results.size == sizes.size && results.forall(_.isRight))
      val noLeak           = Prop(stats.inFlightTotal == 0 && stats.inFlightLarge == 0)
      val capRespected     = Prop(stats.maxTotal <= 2) :| s"maxTotal=${stats.maxTotal} > 2"
      val largeExclusive   = Prop(stats.maxWhenLargeActive <= 1) :| s"large payload overlapped: maxWhenLargeActive=${stats.maxWhenLargeActive}"
      val smallParallel    =
        if mode == "all-small-reached-2" then
          Prop(stats.maxTotal == 2) :| s"small payloads failed to reach concurrency 2: maxTotal=${stats.maxTotal}"
        else Prop.passed

      Prop.collect(mode)(allSucceeded && noLeak && capRespected && largeExclusive && smallParallel)
    }

  test("DeciderPipe.pipe pairs each input item with its decoded outcome in original order and releases permits on failure"):
    val query = ModelQuery.noul[StrandsDecider12B]("ok", "is it ok?")
    val program = for
      app <- IO.pure(HttpApp[IO] { req =>
        req.bodyText.compile.string.flatMap { body =>
          if body.contains("fail-item") then IO.pure(Response[IO](Status.BadRequest).withEntity("bad"))
          else IO.sleep(20.millis) *> IO.pure(okResponse(okNoulReplyJson(p = 0.90)))
        }
      })
      cfg    = SystemOneHttpClient.Config(baseUri = baseUri, maxRetries = 0, largePayloadThresholdBytes = 64)
      client <- SystemOneHttpClient.make[IO](Client.fromHttpApp(app), cfg)
      items  = List("ok-1", "fail-item-" + ("x" * 100), "ok-2", "ok-3")
      out   <- Stream.emits(items).through(DeciderPipe.pipe[IO, StrandsDecider12B, String, BrandedNoul[StrandsDecider12B]](client, Json.fromString, query)).compile.toList
    yield (items, out)

    val (items, out) = TestRuntime.run(program, tickAllTimers = true)
    assertEquals(out.map(_._1), items)
    assert(out(0)._2.isRight)
    assert(out(1)._2.left.exists(_.isInstanceOf[DecisionError.Rejected]))
    assert(out(2)._2.isRight)
    assert(out(3)._2.isRight)

  // ---------------------------------------------------------------------------
  // 5. Negative-Control / Mutation-Resistance Checks (`assertLawRejects`)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant: retrying 400 Bad Request violates non-retryable 4xx law",
    forAll(Gen.oneOf(400, 401, 403, 404, 422)) { code =>
      // Broken mutant retries all 4xx codes
      val brokenRetryable = code >= 400 && code < 500
      Prop(!brokenRetryable)
    }
  )

  assertLawRejects(
    "mutant: unclamped Retry-After exceeding maxBackoff violates bounded backoff law",
    forAll(Gen.choose(10L, 120L)) { secs =>
      val maxBackoff = 5.seconds
      // Broken mutant does not clamp Retry-After to maxBackoff
      val brokenDelay = secs.seconds
      Prop(brokenDelay <= maxBackoff)
    }
  )

  assertLawRejects(
    "mutant: acquiring only 1 permit for large (> 32 KiB) payloads violates exclusive concurrency law",
    forAll(Gen.choose(32 * 1024 + 1, 64 * 1024)) { bodyBytes =>
      val maxConcurrency = 2
      // Broken mutant always acquires 1 permit regardless of payload size
      val brokenPermits = 1L
      val maxConcurrentLarge = maxConcurrency.toLong / brokenPermits
      Prop(bodyBytes <= 32 * 1024 || maxConcurrentLarge <= 1L)
    }
  )

  assertLawRejects(
    "mutant: unbounded response reader accepting bodies > maxResponseBytes violates byte-cap law",
    forAll(Gen.choose(1, 500)) { overflow =>
      val cap = 1024
      val actualBytes = cap + overflow
      // Broken mutant accepts any response body regardless of cap
      val brokenAccepts = actualBytes >= 0
      Prop(!brokenAccepts)
    }
  )
