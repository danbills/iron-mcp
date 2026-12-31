package ironmcp
package decisions

import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import io.github.iltotore.iron.*
import ironmcp.laws.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

import scala.collection.immutable.ListMap

/** Cross-platform (JVM + Scala Native) property laws and compile-time rejection proofs for
  * `GeminiDecision2`, Iron-refined `GeminiTypes`, `GeminiWireIdCodec`, and `GeminiCodec`.
  */
class GeminiCodecLawsSuite extends LawSuite:

  private val WireIdPattern = "^[A-Za-z0-9_-]{1,64}$".r

  private val genValidWireChar: Gen[Char] =
    Gen.oneOf((('A' to 'Z') ++ ('a' to 'z') ++ ('0' to '9') ++ Seq('_', '-')).toSeq)

  private val genValidGeminiId: Gen[QuestionId] =
    for
      len   <- Gen.choose(1, 64)
      chars <- Gen.listOfN(len, genValidWireChar)
    yield QuestionId.unsafe(chars.mkString)

  private val genWildChar: Gen[Char] =
    Gen.frequency(
      4 -> genValidWireChar,
      2 -> Gen.oneOf('.', ' ', '/', ':', '@', '#', '$', '%', '+', '=', '[', ']', '{', '}', '!', '?'),
      1 -> Gen.oneOf('é', 'ü', '中', 'λ', '✓')
    )

  private val genArbitraryQuestionId: Gen[QuestionId] =
    Gen.frequency(
      3 -> (for
        len   <- Gen.choose(1, 128)
        chars <- Gen.listOfN(len, genWildChar)
      yield QuestionId.unsafe(chars.mkString)),
      2 -> (for
        len   <- Gen.choose(65, 128)
        chars <- Gen.listOfN(len, genValidWireChar)
      yield QuestionId.unsafe(chars.mkString)),
      2 -> (for
        pfx <- Gen.choose(1, 20).flatMap(n => Gen.listOfN(n, genValidWireChar).map(_.mkString))
        sfx <- Gen.choose(1, 20).flatMap(n => Gen.listOfN(n, genValidWireChar).map(_.mkString))
        sep <- Gen.oneOf(".", "_", "-", " ", "::")
      yield QuestionId.unsafe(s"$pfx$sep$sfx"))
    )

  private val genCollidingBatch: Gen[List[QuestionId]] =
    for
      base  <- Gen.choose(1, 12).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))
      tail  <- Gen.choose(1, 12).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))
      extra <- Gen.listOfN(4, genArbitraryQuestionId)
    yield (List(
      QuestionId.unsafe(s"$base.$tail"),
      QuestionId.unsafe(s"${base}_$tail"),
      QuestionId.unsafe(s"$base $tail"),
      QuestionId.unsafe(s"$base/$tail")
    ) ++ extra).distinctBy(id => id: String)

  private val genDistinctArbitraryBatch: Gen[List[QuestionId]] =
    Gen.frequency(
      3 -> Gen
        .choose(1, 40)
        .flatMap(n => Gen.listOfN(n, genArbitraryQuestionId))
        .map(_.distinctBy(id => id: String))
        .suchThat(_.nonEmpty),
      2 -> genCollidingBatch
    )

  private val genDistinctValidBatch: Gen[List[QuestionId]] =
    Gen
      .choose(1, 40)
      .flatMap(n => Gen.listOfN(n, genValidGeminiId))
      .map(_.distinctBy(id => id: String))
      .suchThat(_.nonEmpty)

  // ---------------------------------------------------------------------------
  // Law 1: Wire-ID Regex Conformance
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "Law 1 (Wire-ID Regex Conformance): every encoded wire key matches ^[A-Za-z0-9_-]{1,64}$",
    Coverage.atLeast("has-nonconforming", 0.50),
    Coverage.atLeast("has-over-64", 0.15)
  ):
    forAll(genDistinctArbitraryBatch) { batch =>
      val hasNonConforming = batch.exists(q => GeminiQuestionId.fromQuestionId(q).isLeft)
      val hasOver64        = batch.exists(q => (q: String).length > 64)
      val prop = GeminiWireIdCodec.build(batch) match
        case Left(err) => Prop(false) :| s"build failed: $err"
        case Right(codec) =>
          Prop(batch.forall { qid =>
            codec.encode(qid) match
              case None => false
              case Some(wireId) =>
                WireIdPattern.matches(wireId.value) &&
                GeminiQuestionId.either(wireId.value).isRight
          }) :| s"non-conforming wire key in ${codec.toWire}"

      Prop.classify(hasNonConforming, "has-nonconforming", "all-conforming")(
        Prop.classify(hasOver64, "has-over-64", "all-le-64")(prop)
      )
    }

  // ---------------------------------------------------------------------------
  // Law 2: Bijectivity / Injectivity / Round-Trip Decode
  // ---------------------------------------------------------------------------

  property("Law 2 (Bijectivity / Round-Trip): distinct QuestionIds map bijectively and decodeResponse restores exact originals"):
    forAll(genDistinctArbitraryBatch) { batch =>
      val entries = batch.zipWithIndex.map { case (qid, i) =>
        val spec: QuestionSpec = (i % 3) match
          case 0 => QuestionSpec.Noul(s"Is item $i valid?", Some("valid"), Some("invalid"))
          case 1 =>
            QuestionSpec.Choice(
              s"Classify item $i",
              Vector("alpha" -> Some("first"), "beta" -> None)
            )
          case _ =>
            QuestionSpec.Score(
              s"Rate item $i",
              Vector("low", "medium", "high")
            )
        qid -> spec
      }
      val req = DecisionRequest(
        model = GeminiDecision2.DefaultModelId,
        state = Json.obj("batch_size" -> Json.fromInt(batch.size)),
        questions = ListMap.from(entries)
      )

      GeminiCodec.validateRequest(req) match
        case Left(err) => Prop(false) :| s"validateRequest failed: ${err.message}"
        case Right(wire) =>
          val wireKeys     = wire.questions.toList.map(_._1)
          val distinctWire = wireKeys.map(_.value).distinct.size == batch.size
          val bijective =
            wire.codec.toWire.size == batch.size &&
              wire.codec.fromWire.size == batch.size &&
              batch.forall(q => wire.codec.encode(q).flatMap(wire.codec.decode).contains(q))

          val encodedQuestionsObj =
            wire.toJson.hcursor.get[JsonObject]("questions").getOrElse(JsonObject.empty)
          val wireJsonKeys       = encodedQuestionsObj.keys.toList
          val allJsonKeysConform = wireJsonKeys.size == batch.size && wireJsonKeys.forall(WireIdPattern.matches)

          val responseAnswers = JsonObject.fromIterable(
            wire.questions.toList.zipWithIndex.map { case ((wireId, wireQ), i) =>
              val p = ((i % 9) + 1).toDouble / 10.0
              val ansJson = wireQ match
                case _: GeminiWireQuestion.Noul =>
                  Json.obj(
                    "type"       -> Json.fromString("noul"),
                    "noul"       -> Json.fromDoubleOrNull(p),
                    "confidence" -> Json.fromDoubleOrNull(math.abs(2.0 * p - 1.0))
                  )
                case _: GeminiWireQuestion.Choice =>
                  Json.obj(
                    "type"          -> Json.fromString("choice"),
                    "choice"        -> Json.fromString("alpha"),
                    "probabilities" -> Json.obj("alpha" -> Json.fromDoubleOrNull(p), "beta" -> Json.fromDoubleOrNull(1.0 - p)),
                    "confidence"    -> Json.fromDoubleOrNull(p)
                  )
                case _: GeminiWireQuestion.Score =>
                  Json.obj(
                    "type"          -> Json.fromString("score"),
                    "score"         -> Json.fromDoubleOrNull(1.0),
                    "probabilities" -> Json.obj("0" -> Json.fromDoubleOrNull(0.1), "1" -> Json.fromDoubleOrNull(0.7), "2" -> Json.fromDoubleOrNull(0.2)),
                    "confidence"    -> Json.fromDoubleOrNull(0.7)
                  )
              wireId.value -> ansJson
            }
          )
          val responseJson = Json.obj(
            "answers" -> Json.fromJsonObject(responseAnswers),
            "usage"   -> Json.obj("total_input_tokens" -> Json.fromLong(42L), "total_output_tokens" -> Json.fromLong(0L))
          )

          val decodedWire   = GeminiCodec.decodeResponse(wire, responseJson)
          val decodedDirect = GeminiCodec.decodeResponse(req, responseJson)

          val expectedKeys = batch.toSet
          (Prop(distinctWire) :| "wire keys not distinct") &&
            (Prop(bijective) :| "codec not bijective") &&
            (Prop(allJsonKeysConform) :| "encoded JSON keys did not conform") &&
            (Prop(decodedWire.exists(r => r.answers.keySet == expectedKeys && r.model == GeminiDecision2.DefaultModelId)) :| s"decodeResponse(wire) failed: $decodedWire") &&
            (Prop(decodedDirect.exists(_.answers.keySet == expectedKeys)) :| s"decodeResponse(req) failed: $decodedDirect")
    }

  // ---------------------------------------------------------------------------
  // Law 3: Identity Fast-Path
  // ---------------------------------------------------------------------------

  property("Law 3 (Identity Fast-Path): batches where every QuestionId already satisfies GeminiQuestionId pass through unchanged"):
    forAll(genDistinctValidBatch) { batch =>
      GeminiWireIdCodec.build(batch) match
        case Left(err) => Prop(false) :| s"build failed: $err"
        case Right(codec) =>
          Prop(codec.isIdentity && batch.forall(qid => codec.encode(qid).exists(_.value == (qid: String)))) :|
            s"identity fast-path broken: ${codec.toWire}"
    }

  // ---------------------------------------------------------------------------
  // Law 4: Bounds Rejection
  // ---------------------------------------------------------------------------

  property("Law 4 (Bounds Enforcement): 0 or >1000 questions, <2 or >255 criteria, duplicate keys/levels, blank instructions, bad MIME rejected"):
    val genOverMaxQ = Gen.choose(1001, 1020)
    val genBadCrit  = Gen.oneOf(Gen.const(1), Gen.choose(256, 265))

    forAll(genOverMaxQ, genBadCrit) { (tooManyQCount, badCritCount) =>
      val zeroRes = GeminiWireRequest.validate(GeminiDecision2.DefaultModelId, Json.fromString("ctx"), Nil)

      val overQs = (1 to tooManyQCount).map(i => QuestionId.unsafe(s"q_$i") -> QuestionSpec.Noul(s"Q $i?"))
      val overRes = GeminiWireRequest.validate(GeminiDecision2.DefaultModelId, Json.fromString("ctx"), overQs)

      val badChoiceOpts = (1 to badCritCount).map(i => s"opt_$i" -> None).toVector
      val badChoiceReq = DecisionRequest(
        model = GeminiDecision2.DefaultModelId,
        state = Json.fromString("ctx"),
        questions = ListMap(QuestionId.unsafe("c") -> QuestionSpec.Choice("Pick?", badChoiceOpts))
      )
      val badChoiceRes = GeminiCodec.validateRequest(badChoiceReq)

      val badScoreLevels = (1 to badCritCount).map(i => s"lvl_$i").toVector
      val badScoreReq = DecisionRequest(
        model = GeminiDecision2.DefaultModelId,
        state = Json.fromString("ctx"),
        questions = ListMap(QuestionId.unsafe("s") -> QuestionSpec.Score("Rate?", badScoreLevels))
      )
      val badScoreRes = GeminiCodec.validateRequest(badScoreReq)

      val dupChoiceReq = DecisionRequest(
        model = GeminiDecision2.DefaultModelId,
        state = Json.fromString("ctx"),
        questions = ListMap(
          QuestionId.unsafe("dup") -> QuestionSpec.Choice("Pick?", Vector("same" -> None, "same" -> Some("dup")))
        )
      )
      val dupChoiceRes = GeminiCodec.validateRequest(dupChoiceReq)

      val dupScoreReq = DecisionRequest(
        model = GeminiDecision2.DefaultModelId,
        state = Json.fromString("ctx"),
        questions = ListMap(
          QuestionId.unsafe("dup_s") -> QuestionSpec.Score("Rate?", Vector("low", "low"))
        )
      )
      val dupScoreRes = GeminiCodec.validateRequest(dupScoreReq)

      val dupQidRes = GeminiWireRequest.validate(
        GeminiDecision2.DefaultModelId,
        Json.fromString("ctx"),
        Seq(QuestionId.unsafe("same_q") -> QuestionSpec.Noul("Q1?"), QuestionId.unsafe("same_q") -> QuestionSpec.Noul("Q2?"))
      )

      val blankInstrReq = DecisionRequest(
        model = GeminiDecision2.DefaultModelId,
        state = Json.fromString("ctx"),
        questions = ListMap(QuestionId.unsafe("blank") -> QuestionSpec.Noul("   \t\n  "))
      )
      val blankInstrRes = GeminiCodec.validateRequest(blankInstrReq)

      val badMimeReq = DecisionRequest(
        model = GeminiDecision2.DefaultModelId,
        state = Json.fromString("ctx"),
        questions = ListMap(QuestionId.unsafe("img") -> QuestionSpec.Noul("Check image?")),
        images = List("data:not_a_mime;base64,AAAA")
      )
      val badMimeRes = GeminiCodec.validateRequest(badMimeReq)

      val badDataUrlReq = DecisionRequest(
        model = GeminiDecision2.DefaultModelId,
        state = Json.fromString("ctx"),
        questions = ListMap(QuestionId.unsafe("img2") -> QuestionSpec.Noul("Check image?")),
        images = List("data:image/png,not-base64")
      )
      val badDataUrlRes = GeminiCodec.validateRequest(badDataUrlReq)

      Prop(
        zeroRes.isLeft &&
          overRes.isLeft &&
          badChoiceRes.isLeft &&
          badScoreRes.isLeft &&
          dupChoiceRes.isLeft &&
          dupScoreRes.isLeft &&
          dupQidRes.isLeft &&
          blankInstrRes.isLeft &&
          badMimeRes.isLeft &&
          badDataUrlRes.isLeft
      )
    }

  // ---------------------------------------------------------------------------
  // Law 5: Compile-Time Negative Checks
  // ---------------------------------------------------------------------------

  test("Law 5 (Compile-time negative checks): Iron refined types and brand seals reject invalid literals at compile time"):
    assert(compileErrors("""GeminiQuestionId("bad.id")""").nonEmpty, "dot in GeminiQuestionId must fail")
    assert(compileErrors("""GeminiQuestionId("")""").nonEmpty, "empty GeminiQuestionId must fail")
    assert(compileErrors("""GeminiQuestionId("has space")""").nonEmpty, "space in GeminiQuestionId must fail")
    assert(
      compileErrors("""GeminiQuestionId("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")""").nonEmpty,
      "65-char GeminiQuestionId must fail"
    )
    assert(compileErrors("""GeminiModelId("")""").nonEmpty, "empty GeminiModelId must fail")
    assert(compileErrors("""GeminiModelId("bad model")""").nonEmpty, "space in GeminiModelId must fail")
    assert(compileErrors("""GeminiQuestionCount(0)""").nonEmpty, "0 questions must fail")
    assert(compileErrors("""GeminiQuestionCount(1001)""").nonEmpty, "1001 questions must fail")
    assert(compileErrors("""GeminiCriteriaCount(1)""").nonEmpty, "1 criterion must fail")
    assert(compileErrors("""GeminiCriteriaCount(256)""").nonEmpty, "256 criteria must fail")
    assert(compileErrors("""GeminiChoiceKey(" leading")""").nonEmpty, "leading space in GeminiChoiceKey must fail")
    assert(compileErrors("""GeminiChoiceKey("")""").nonEmpty, "empty GeminiChoiceKey must fail")
    assert(compileErrors("""GeminiMimeType("image_png")""").nonEmpty, "MIME without slash must fail")
    assert(compileErrors("""GeminiTokenCount(-1L)""").nonEmpty, "negative token count must fail")
    assert(compileErrors("""GeminiBaseUrl("ftp://bad")""").nonEmpty, "non-http URL must fail")
    assert(compileErrors("""GeminiBaseUrl("https://example.com/has space")""").nonEmpty, "whitespace in URL must fail")

    // Cross-brand threshold rejection
    assert(
      compileErrors("""
        val noul: GeminiDecision2.Noul = BrandedNoul[GeminiDecision2](Confidence.One)
        noul.gate(StrandsDecider12B.high)
      """).nonEmpty,
      "StrandsDecider12B threshold must not gate GeminiDecision2 result"
    )

  // ---------------------------------------------------------------------------
  // Brand Limits, Presets, Query Helpers, Wire Format & API Key Redaction
  // ---------------------------------------------------------------------------

  test("GeminiDecision2 declares (255, 255, 1000) brand limits and calibrated threshold presets"):
    val b = summon[DecisionBrand.Aux[GeminiDecision2, 255, 255, 1000]]
    assertEquals(b.maxChoices: Int, 255)
    assertEquals(b.maxScoreLevels: Int, 255)
    assertEquals(b.maxQuestions: Int, 1000)
    assertEquals(b.defaultModelId, "gemini-decision-2")
    assertEqualsDouble(GeminiDecision2.high.raw, 0.90, 1e-12)
    assertEqualsDouble(GeminiDecision2.balanced.raw, 0.75, 1e-12)
    assertEqualsDouble(GeminiDecision2.permissive.raw, 0.60, 1e-12)

  test("GeminiDecision2.Query.prefix uses underscore, enforces <= 64 chars, and preserves identity fast-path"):
    val baseQ         = GeminiDecision2.Query.noul(GeminiQuestionId("is_oom"), "OOM?")
    val underPrefixed = GeminiDecision2.Query.prefix(GeminiQuestionId("c1"))(baseQ)
    assertEquals(underPrefixed.questionIds, Vector("c1_is_oom"))

    val req  = underPrefixed.toRequest(GeminiDecision2.DefaultModelId, Json.fromString("ctx")).fold(e => fail(e.message), identity)
    val wire = GeminiCodec.validateRequest(req).fold(e => fail(e.message), identity)
    assert(wire.codec.isIdentity)

    // > 64 chars rejected by GeminiDecision2.Query.prefix
    val longNs   = GeminiQuestionId.either("a" * 60).fold(e => fail(e), identity)
    val tooLongQ = GeminiDecision2.Query.prefix(longNs, GeminiDecision2.Query.noul(GeminiQuestionId("12345"), "Q?"))
    assert(tooLongQ.toRequest(GeminiDecision2.DefaultModelId, Json.fromString("ctx")).isLeft)

    // boundedInt allows up to 255 levels for GeminiDecision2 and rejects > 255
    val q255 = GeminiDecision2.Query.boundedInt(GeminiQuestionId("pct"), "Score 1..255", 1, 255)
    assert(q255.validate.isRight)
    val q256 = GeminiDecision2.Query.boundedInt(GeminiQuestionId("too_many"), "Score 1..256", 1, 256)
    assert(q256.validate.isLeft)

  test("GeminiApiKey masks secrets in toString, redacts text, validates non-blank, and compares safely"):
    val key  = GeminiApiKey.either("  AIza-secret-key-98765  ").fold(e => fail(e), identity)
    val same = GeminiApiKey.either("AIza-secret-key-98765").fold(e => fail(e), identity)
    val diff = GeminiApiKey.either("AIza-other-key-00000").fold(e => fail(e), identity)

    assertEquals(key.reveal, "AIza-secret-key-98765")
    assertEquals(key, same)
    assertNotEquals(key, diff)
    assert(!key.toString.contains("AIza-secret-key-98765"))
    assertEquals(key.redact("error using AIza-secret-key-98765 here"), "error using <redacted> here")
    assert(GeminiApiKey.either("").isLeft)
    assert(GeminiApiKey.either("   \t\n").isLeft)
    assert(GeminiApiKey.either(null).isLeft)
    assertEquals(GeminiApiKey.fromEnv(Map("GEMINI_API_KEY" -> "k123")).map(_.reveal), Right("k123"))
    assert(GeminiApiKey.fromEnv(Map.empty).isLeft)

  test("GeminiCodec encodes live-verified wire JSON and decodes live-verified response fixture"):
    val req = DecisionRequest(
      model = GeminiDecision2.DefaultModelId,
      state = Json.fromString("Process killed by cgroup oom-killer during sbt compile."),
      questions = ListMap(
        QuestionId.unsafe("is_oom") -> QuestionSpec.Noul(
          "Is this an OOM kill?",
          Some("Process killed by OOM killer"),
          Some("Not an OOM event")
        ),
        QuestionId.unsafe("severity") -> QuestionSpec.Score(
          "How severe is this incident?",
          Vector("Low", "Medium", "High")
        ),
        QuestionId.unsafe("area") -> QuestionSpec.Choice(
          "Which engineering area owns this?",
          Vector(
            "builds" -> Some("Sbt, compilers, and CI builds"),
            "infra"  -> None,
            "models" -> Some("Model weights and serving")
          )
        )
      ),
      images = List("data:image/png;base64,AAAA")
    )

    val (wire, encoded) = GeminiCodec.encodeValidatedRequest(req).fold(e => fail(e.message), identity)
    val c               = encoded.hcursor

    assertEquals(c.get[String]("model"), Right("gemini-decision-2"))
    val inputArr = c.get[List[Json]]("input").fold(e => fail(e.message), identity)
    assertEquals(inputArr.size, 2)
    assertEquals(inputArr.head.hcursor.get[String]("type"), Right("text"))
    assertEquals(inputArr(1).hcursor.get[String]("mime_type"), Right("image/png"))
    assertEquals(inputArr(1).hcursor.get[String]("data"), Right("AAAA"))

    val qNoul = c.downField("questions").downField("is_oom")
    assertEquals(qNoul.get[String]("type"), Right("noul"))
    assert(!qNoul.downField("if_true").succeeded)
    assert(!qNoul.downField("if_false").succeeded)
    val folded = qNoul.get[String]("instructions").fold(e => fail(e.message), identity)
    assert(folded.contains("True when: Process killed by OOM killer"))
    assert(folded.contains("False when: Not an OOM event"))

    val qChoiceCrit = c.downField("questions").downField("area").get[JsonObject]("criteria").fold(e => fail(e.message), identity)
    assertEquals(qChoiceCrit("infra"), Some(Json.fromString("infra")))

    val liveResponseJson =
      """{"answers":{"is_oom":{"confidence":0.99,"noul":0.99,"type":"noul"},"severity":{"confidence":0.42,"score":1.32,"probabilities":{"0":0.09,"1":0.47,"2":0.42},"legend":{"0":"Low","1":"Medium","2":"High"},"type":"score"},"area":{"confidence":0.77,"choice":"builds","probabilities":{"builds":0.77,"infra":0.21,"models":0.01},"type":"choice"}},"usage":{"total_tokens":206,"total_input_tokens":206,"input_tokens_by_modality":[{"modality":"text","tokens":206}],"total_output_tokens":0}}"""

    val reply = GeminiCodec.decodeResponseString(wire, liveResponseJson).fold(e => fail(e.message), identity)
    assertEquals(reply.model, "gemini-decision-2")
    assertEquals(reply.usage, Some(DecisionUsage(206L, 0L, None)))
    assertEquals(reply.answers.get(QuestionId.unsafe("is_oom")), Some(DecisionAnswer.Noul(Confidence.unsafe(0.99))))
    reply.answers.get(QuestionId.unsafe("severity")) match
      case Some(DecisionAnswer.Score(sc, probs, legend, conf)) =>
        assertEqualsDouble(sc, 1.32, 1e-12)
        assertEquals(legend, Vector("Low", "Medium", "High"))
        assertEqualsDouble(conf: Double, 0.42, 1e-12)
        assertEquals(probs.get(1), Some(Confidence.unsafe(0.47)))
      case other => fail(s"unexpected severity: $other")
    reply.answers.get(QuestionId.unsafe("area")) match
      case Some(DecisionAnswer.Choice(ch, probs, conf)) =>
        assertEquals(ch, "builds")
        assertEqualsDouble(conf: Double, 0.77, 1e-12)
        assertEquals(probs.get("infra"), Some(Confidence.unsafe(0.21)))
      case other => fail(s"unexpected area: $other")

  test("GeminiCodec rejects out-of-bounds probabilities, missing answers, unknown keys, and type mismatches"):
    val req = DecisionRequest(
      model = GeminiDecision2.DefaultModelId,
      state = Json.fromString("ctx"),
      questions = ListMap(QuestionId.unsafe("ok") -> QuestionSpec.Noul("Is it ok?"))
    )
    val wire = GeminiCodec.validateRequest(req).fold(e => fail(e.message), identity)

    // Out-of-range probability > 1 + 1e-6
    assert(GeminiCodec.decodeResponseString(wire, """{"answers":{"ok":{"type":"noul","noul":1.05}}}""").isLeft)
    assert(GeminiCodec.decodeResponseString(wire, """{"answers":{"ok":{"type":"noul","noul":-0.05}}}""").isLeft)
    // Within epsilon clamps cleanly to [0, 1]
    val clamped = GeminiCodec
      .decodeResponseString(wire, """{"answers":{"ok":{"type":"noul","noul":1.0000005}}}""")
      .fold(e => fail(e.message), identity)
    assertEquals(clamped.answers.get(QuestionId.unsafe("ok")), Some(DecisionAnswer.Noul(Confidence.One)))
    // Missing answer
    assert(GeminiCodec.decodeResponseString(wire, """{"answers":{}}""").isLeft)
    // Unknown wire key
    assert(GeminiCodec.decodeResponseString(wire, """{"answers":{"ok":{"type":"noul","noul":0.5},"extra":{"type":"noul","noul":0.5}}}""").isLeft)
    // Type mismatch
    assert(GeminiCodec.decodeResponseString(wire, """{"answers":{"ok":{"type":"choice","choice":"a","probabilities":{"a":1.0},"confidence":1.0}}}""").isLeft)
    // Negative usage tokens
    val badUsage = parse("""{"answers":{"ok":{"type":"noul","noul":0.5}},"usage":{"total_input_tokens":-1,"total_output_tokens":0}}""")
      .fold(e => fail(e.message), identity)
    assert(GeminiCodec.decodeResponse(wire, badUsage).isLeft)

  // ---------------------------------------------------------------------------
  // Negative-Control / Mutation-Resistance Checks
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant: naive dot-to-underscore sanitizer violates bijectivity on a.b vs a_b",
    forAll(Gen.alphaNumStr.suchThat(_.nonEmpty), Gen.alphaNumStr.suchThat(_.nonEmpty)) { (a, b) =>
      val orig    = List(s"$a.$b", s"${a}_$b")
      val broken  = orig.map(_.replace('.', '_'))
      Prop(broken.distinct.size == orig.distinct.size)
    }
  )

  assertLawRejects(
    "mutant: truncating >64 char IDs without hash suffix violates bijectivity",
    forAll(Gen.alphaNumChar, Gen.alphaNumChar.suchThat(_ != 'a')) { (c1, c2) =>
      val id1 = ("x" * 64) + c1
      val id2 = ("x" * 64) + (if c1 == c2 then (if c1 == 'z' then 'a' else 'z') else c2)
      val broken = List(id1.take(64), id2.take(64))
      Prop(broken.distinct.size == 2)
    }
  )
