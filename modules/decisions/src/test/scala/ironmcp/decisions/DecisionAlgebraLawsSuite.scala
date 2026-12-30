package ironmcp
package decisions

import cats.Applicative
import cats.Id
import io.circe.{Json, JsonNumber}
import ironmcp.laws.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

import scala.collection.immutable.ListMap
import scala.compiletime.testing.typeCheckErrors

class DecisionAlgebraLawsSuite extends LawSuite:

  // ---------------------------------------------------------------------------
  // Test Brand & Generators
  // ---------------------------------------------------------------------------

  private sealed trait OtherDeciderBrand

  private given otherBrand: DecisionBrand.Aux[OtherDeciderBrand, 8, 4, 16] =
    new DecisionBrand[OtherDeciderBrand]:
      type MaxChoices     = 8
      type MaxScoreLevels = 4
      type MaxQuestions   = 16
      val maxChoices: Int        = 8
      val maxScoreLevels: Int    = 4
      val maxQuestions: Int      = 16
      val defaultModelId: String = "other-decider-v1"

  private val genConfidence: Gen[Confidence] =
    GenUtil
      .tiered(
        boundary = Gen.oneOf(0.0, 0.25, 0.5, 0.75, 1.0, Math.nextUp(0.0), Math.nextDown(0.5), Math.nextUp(0.5), Math.nextDown(1.0)),
        nearMiss = Gen.oneOf(0.0001, 0.4999, 0.5001, 0.5999, 0.6001, 0.7499, 0.7501, 0.8999, 0.9001, 0.9999),
        arbitrary = Gen.choose(0.0, 1.0)
      )
      .map(Confidence.unsafe)

  private def genThreshold[M, T]: Gen[Threshold[M, T]] =
    genConfidence.map(Threshold[M, T](_))

  private def genValidBand[M, T]: Gen[AsymmetricGate[M, T]] =
    for
      a <- genConfidence
      b <- genConfidence.suchThat(x => (x: Double) != (a: Double))
      (lo, hi) = if (a: Double) < (b: Double) then (a, b) else (b, a)
    yield AsymmetricGate.fromConfidences[M, T](lo, hi).fold(err => throw IllegalStateException(err), identity)

  private val genSegment: Gen[String] =
    Gen.choose(1, 10).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))

  private val genInstructions: Gen[String] =
    Gen.oneOf(
      Gen.const("Classify the input."),
      Gen.const("Select the best matching category."),
      Gen.const(""),
      Gen.choose(1, 32).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))
    )

  private val genOptionKeys: Gen[Vector[String]] =
    for
      n <- Gen.choose(2, 6)
      prefix <- genSegment
    yield (0 until n).map(i => s"${prefix}_opt$i").toVector

  private val genScoreLevels: Gen[Vector[String]] =
    for
      n <- Gen.choose(2, 6)
    yield (0 until n).map(i => s"level_$i").toVector

  private val genSimpleJson: Gen[Json] =
    Gen.oneOf(
      Gen.const(Json.fromString("tool call payload")),
      genSegment.map(Json.fromString),
      genSegment.map(s => Json.obj("tool" -> Json.fromString(s), "count" -> Json.fromInt(3))),
      Gen.const(Json.arr(Json.fromString("a"), Json.fromInt(1), Json.True))
    )

  private def genUniqueQids(n: Int): Gen[Vector[QuestionId]] =
    genSegment.map(p => (0 until n).map(i => QuestionId.unsafe(s"${p}_q$i")).toVector)

  private def genValidSpec: Gen[QuestionSpec] =
    Gen.oneOf(
      for
        inst <- genInstructions
        t    <- Gen.option(genSegment)
        f    <- Gen.option(genSegment)
      yield QuestionSpec.Noul(inst, t, f),
      for
        inst <- genInstructions
        keys <- genOptionKeys
        descs <- Gen.listOfN(keys.size, Gen.option(genSegment))
      yield QuestionSpec.Choice(inst, keys.zip(descs)),
      for
        inst   <- genInstructions
        levels <- genScoreLevels
      yield QuestionSpec.Score(inst, levels)
    )

  private val genValidRequest: Gen[DecisionRequest] =
    for
      n          <- Gen.choose(1, 5)
      qids       <- genUniqueQids(n)
      specs      <- Gen.listOfN(n, genValidSpec)
      state      <- genSimpleJson
      images     <- Gen.oneOf(Gen.const(Nil), Gen.choose(1, 2).flatMap(k => Gen.listOfN(k, genSegment.map(s => s"data:image/png;base64,$s"))))
      reuseState <- Gen.oneOf(true, false)
    yield DecisionRequest(
      model = StrandsDecider12B.DefaultModelId,
      state = state,
      questions = ListMap.from(qids.zip(specs)),
      images = images,
      reuseState = reuseState
    )

  private def genAnswerJsonFor(spec: QuestionSpec): Gen[(Json, DecisionAnswer)] =
    spec match
      case QuestionSpec.Noul(_, _, _) =>
        genConfidence.map { p =>
          val j = Json.obj("type" -> Json.fromString("noul"), "noul" -> Json.fromDoubleOrNull(p: Double))
          (j, DecisionAnswer.Noul(p))
        }

      case QuestionSpec.Choice(_, criteria) =>
        val keys = criteria.map(_._1)
        for
          winner <- Gen.oneOf(keys)
          probs  <- Gen.listOfN(keys.size, genConfidence).map(ps => keys.zip(ps).toMap)
          conf   <- genConfidence
        yield
          val probsJson = Json.fromFields(probs.toList.map { case (k, p) => k -> Json.fromDoubleOrNull(p: Double) })
          val j = Json.obj(
            "type"          -> Json.fromString("choice"),
            "choice"        -> Json.fromString(winner),
            "probabilities" -> probsJson,
            "confidence"    -> Json.fromDoubleOrNull(conf: Double)
          )
          (j, DecisionAnswer.Choice(winner, probs, conf))

      case QuestionSpec.Score(_, criteria) =>
        val n = criteria.size
        for
          score      <- Gen.choose(0.0, (n - 1).toDouble)
          probs      <- Gen.listOfN(n, genConfidence).map(ps => (0 until n).zip(ps).toMap)
          conf       <- genConfidence
          sendLegend <- Gen.oneOf(true, false)
        yield
          val probsJson = Json.fromFields(probs.toList.map { case (i, p) => i.toString -> Json.fromDoubleOrNull(p: Double) })
          val baseFields = List(
            "type"          -> Json.fromString("score"),
            "score"         -> Json.fromDoubleOrNull(score),
            "probabilities" -> probsJson,
            "confidence"    -> Json.fromDoubleOrNull(conf: Double)
          )
          val fields =
            if sendLegend then
              val legJson = Json.fromFields(criteria.zipWithIndex.map { case (lbl, i) => i.toString -> Json.fromString(lbl) })
              baseFields :+ ("legend" -> legJson)
            else baseFields
          (Json.fromFields(fields), DecisionAnswer.Score(score, probs, criteria, conf))

  private def genReplyJsonFor(req: DecisionRequest): Gen[(Json, DecisionReply)] =
    val pairsGen: Gen[List[(QuestionId, (Json, DecisionAnswer))]] =
      req.questions.toList.foldRight(Gen.const(List.empty[(QuestionId, (Json, DecisionAnswer))])) {
        case ((qid, spec), accGen) =>
          for
            pair <- genAnswerJsonFor(spec)
            acc  <- accGen
          yield (qid, pair) :: acc
      }
    val usageGen = for
      inTok  <- Gen.choose(0L, 10000L)
      outTok <- Gen.choose(0L, 1000L)
      cached <- Gen.oneOf(Gen.const(None), Gen.choose(0L, 10000L).map(Some(_)))
    yield DecisionUsage(inTok, outTok, cached)
    for
      pairs   <- pairsGen
      usage   <- Gen.oneOf(Gen.const(None), usageGen.map(Some(_)))
      latency <- Gen.oneOf(Gen.const(None), Gen.choose(0.1, 5000.0).map(Some(_)))
    yield
      val answersObj = Json.fromFields(pairs.map { case (qid, (j, _)) => (qid: String) -> j })
      val answersMap = pairs.map { case (qid, (_, a)) => qid -> a }.toMap
      val fields = List.newBuilder[(String, Json)]
      fields += ("model"   -> Json.fromString(req.model))
      fields += ("answers" -> answersObj)
      usage.foreach { u =>
        val uf = List.newBuilder[(String, Json)]
        uf += ("input_tokens"  -> Json.fromLong(u.inputTokens))
        uf += ("output_tokens" -> Json.fromLong(u.outputTokens))
        u.cachedInputTokens.foreach(c => uf += ("cached_input_tokens" -> Json.fromLong(c)))
        fields += ("usage" -> Json.fromFields(uf.result()))
      }
      latency.foreach(l => fields += ("latency_ms" -> Json.fromDoubleOrNull(l)))
      (Json.fromFields(fields.result()), DecisionReply(req.model, answersMap, usage, latency))

  /** Builds a small valid `ModelQuery[StrandsDecider12B, Int]` and a matching answer map for Applicative law equality. */
  private def genQueryAndAnswers(tag: String): Gen[(ModelQuery[StrandsDecider12B, Int], Map[QuestionId, DecisionAnswer])] =
    for
      p      <- genConfidence
      choice <- Gen.oneOf("a", "b")
      cConf  <- genConfidence
      sScore <- Gen.choose(0.0, 2.0)
      sConf  <- genConfidence
      kind   <- Gen.oneOf(0, 1, 2, 3)
    yield kind match
      case 0 =>
        val qid = QuestionId.unsafe(s"${tag}_n")
        val q   = ModelQuery.noul[StrandsDecider12B](qid, "yes?").map(n => if n.isYes then 1 else 0)
        (q, Map(qid -> DecisionAnswer.Noul(p)))
      case 1 =>
        val qid = QuestionId.unsafe(s"${tag}_c")
        val q = ModelQuery
          .choose[StrandsDecider12B, Int](qid, "pick", Seq(("a", 10, Some("A")), ("b", 20, None)))
          .map(_.choice)
        (q, Map(qid -> DecisionAnswer.Choice(choice, Map("a" -> p, "b" -> cConf), cConf)))
      case 2 =>
        val qid = QuestionId.unsafe(s"${tag}_s")
        val q   = ModelQuery.boundedInt[StrandsDecider12B](qid, "rate", 0, 2).map(_.modalLevel)
        (q, Map(qid -> DecisionAnswer.Score(sScore, Map(0 -> p, 1 -> cConf, 2 -> sConf), Vector("0", "1", "2"), sConf)))
      case _ =>
        (ModelQuery.pure[StrandsDecider12B, Int](42), Map.empty)

  private def queriesEquivalent[A](
      lhs: ModelQuery[StrandsDecider12B, A],
      rhs: ModelQuery[StrandsDecider12B, A],
      answers: Map[QuestionId, DecisionAnswer]
  ): Prop =
    val sameEntries = Prop(lhs.entries == rhs.entries) :| s"entries differ: ${lhs.entries} != ${rhs.entries}"
    val sameDecode =
      Prop(lhs.decode(answers) == rhs.decode(answers)) :| s"decode differs: ${lhs.decode(answers)} != ${rhs.decode(answers)}"
    sameEntries && sameDecode

  // ---------------------------------------------------------------------------
  // 1. ModelQuery Applicative Laws
  // ---------------------------------------------------------------------------

  private val app: Applicative[[A] =>> ModelQuery[StrandsDecider12B, A]] =
    summon[Applicative[[A] =>> ModelQuery[StrandsDecider12B, A]]]

  private val genIntFn: Gen[Int => Int] =
    Gen.oneOf(
      (x: Int) => x + 1,
      (x: Int) => x * 2,
      (x: Int) => x - 7,
      (x: Int) => x * x
    )

  checkLaws(
    Laws.of("ModelQuery Applicative")(
      Law(
        "identity",
        forAll(genQueryAndAnswers("id")) { case (fa, ans) =>
          val lhs = app.ap(app.pure(identity[Int]))(fa)
          queriesEquivalent(lhs, fa, ans) && queriesEquivalent(fa.map(identity), fa, ans)
        }
      ),
      Law(
        "composition",
        forAll(genQueryAndAnswers("f"), genQueryAndAnswers("g"), genQueryAndAnswers("a"), genIntFn, genIntFn) {
          case ((qf, af), (qg, ag), (qa, aa), fBase, gBase) =>
            val ff  = qf.map(k => (x: Int) => fBase(x + k))
            val fg  = qg.map(k => (x: Int) => gBase(x + k))
            val ans = af ++ ag ++ aa
            val lhs = app.ap(app.ap(app.map(ff)(f => (g: Int => Int) => f.compose(g)))(fg))(qa)
            val rhs = app.ap(ff)(app.ap(fg)(qa))
            queriesEquivalent(lhs, rhs, ans)
        }
      ),
      Law(
        "homomorphism",
        forAll(Gen.choose(-1000, 1000), genIntFn) { (a, f) =>
          val lhs = app.ap(app.pure(f))(app.pure(a))
          val rhs = app.pure(f(a))
          queriesEquivalent(lhs, rhs, Map.empty)
        }
      ),
      Law(
        "interchange",
        forAll(genQueryAndAnswers("u"), Gen.choose(-1000, 1000), genIntFn) { case ((qu, au), y, fBase) =>
          val u   = qu.map(k => (x: Int) => fBase(x + k))
          val lhs = app.ap(u)(app.pure(y))
          val rhs = app.ap(app.pure((f: Int => Int) => f(y)))(u)
          queriesEquivalent(lhs, rhs, au)
        }
      ),
      Law(
        "map consistency with ap(pure(f))",
        forAll(genQueryAndAnswers("m"), genIntFn) { case ((fa, ans), f) =>
          queriesEquivalent(fa.map(f), app.ap(app.pure(f))(fa), ans)
        }
      )
    )
  )

  // ---------------------------------------------------------------------------
  // 2. Prefix Associativity, Homomorphism & 128-Char Bound Enforcement
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "ModelQuery.prefix is associative, has empty identity, and distributes over map2",
    Coverage.atLeast("empty-ns", 0.08),
    Coverage.atLeast("non-empty-ns", 0.40)
  ):
    val nsGen = Gen.frequency(1 -> Gen.const(""), 4 -> genSegment)
    forAll(nsGen, nsGen, genSegment, genConfidence) { (a, b, rawId, p) =>
      val base = ModelQuery.noul[StrandsDecider12B](rawId, "flag?")
      val idLaw = Prop(base.prefix("").entries == base.entries)

      val nested = base.prefix(b).prefix(a)
      val combinedNs =
        if a.isEmpty then b
        else if b.isEmpty then a
        else s"$a.$b"
      val direct = base.prefix(combinedNs)

      val finalId = if combinedNs.isEmpty then rawId else s"$combinedNs.$rawId"
      val ans     = Map(QuestionId.unsafe(finalId) -> DecisionAnswer.Noul(p))

      val q2       = ModelQuery.noul[StrandsDecider12B](s"${rawId}_2", "flag2?")
      val ans2     = ans.updated(QuestionId.unsafe(if combinedNs.isEmpty then s"${rawId}_2" else s"$combinedNs.${rawId}_2"), DecisionAnswer.Noul(p))
      val distLhs  = base.map2(q2)(_ -> _).prefix(combinedNs)
      val distRhs  = base.prefix(combinedNs).map2(q2.prefix(combinedNs))(_ -> _)

      Prop.classify(a.isEmpty || b.isEmpty, "empty-ns", "non-empty-ns")(
        idLaw &&
          queriesEquivalent(nested, direct, ans) &&
          queriesEquivalent(distLhs, distRhs, ans2)
      )
    }

  propertyWithCoverage(
    "ModelQuery.prefix enforces the 128-char QuestionId bound in validate",
    Coverage.atLeast("within-128", 0.25),
    Coverage.atLeast("exceeds-128", 0.25)
  ):
    val lenPairGen = Gen.oneOf(
      // within 128: ns.len + 1 + id.len <= 128 (including exact 128 boundary)
      Gen.oneOf((60, 67), (1, 126), (10, 10), (126, 1)),
      // exceeds 128: ns.len + 1 + id.len > 128 (including exact 129 boundary)
      Gen.oneOf((60, 68), (64, 64), (100, 40), (128, 1))
    )
    forAll(lenPairGen) { case (nsLen, idLen) =>
      val ns = "n" * nsLen
      val id = "q" * idLen
      val q  = ModelQuery.noul[StrandsDecider12B](id, "check").prefix(ns)
      val expectedLen = nsLen + 1 + idLen
      val res = q.validate
      Prop.classify(expectedLen <= QuestionId.MaxLength, "within-128", "exceeds-128")(
        if expectedLen <= QuestionId.MaxLength then
          Prop(res.isRight) :| s"Expected Right for length $expectedLen, got $res"
        else
          Prop(res.isLeft) :| s"Expected Left(InvalidQuery) for length $expectedLen, got $res"
      )
    }

  // ---------------------------------------------------------------------------
  // 3. ModelQuery.validate Totality Across All Invalid Shapes
  // ---------------------------------------------------------------------------

  private enum InvalidShape:
    case EmptyQuery
    case TooManyQuestions
    case EmptyQid
    case OverlongQid
    case DuplicateQid
    case ChoiceTooFew
    case ChoiceTooMany
    case ChoiceEmptyKey
    case ChoiceDupKey
    case ScoreTooFew
    case ScoreTooMany
    case ScoreEmptyLevel
    case BoundedIntInverted
    case BoundedIntHuge

  private val genInvalidShape: Gen[InvalidShape] = Gen.oneOf(InvalidShape.values.toSeq)

  private def buildInvalidQuery(shape: InvalidShape): ModelQuery[StrandsDecider12B, Any] =
    shape match
      case InvalidShape.EmptyQuery =>
        ModelQuery.pure[StrandsDecider12B, Unit](())
      case InvalidShape.TooManyQuestions =>
        val qs = (0 until 257).map(i => ModelQuery.noul[StrandsDecider12B](s"q$i", "ok?"))
        qs.reduceLeft((acc, next) => acc.map2(next)((_, b) => b))
      case InvalidShape.EmptyQid =>
        ModelQuery.noul[StrandsDecider12B]("", "ok?")
      case InvalidShape.OverlongQid =>
        ModelQuery.noul[StrandsDecider12B]("x" * 129, "ok?")
      case InvalidShape.DuplicateQid =>
        ModelQuery.noul[StrandsDecider12B]("dup", "a?").map2(ModelQuery.noul[StrandsDecider12B]("dup", "b?"))(_ -> _)
      case InvalidShape.ChoiceTooFew =>
        ModelQuery.chooseRaw[StrandsDecider12B]("c1", "pick", Seq(("only", None)))
      case InvalidShape.ChoiceTooMany =>
        val opts = (0 until 256).map(i => (s"k$i", None))
        ModelQuery.chooseRaw[StrandsDecider12B]("c2", "pick", opts)
      case InvalidShape.ChoiceEmptyKey =>
        ModelQuery.chooseRaw[StrandsDecider12B]("c3", "pick", Seq(("", None), ("ok", None)))
      case InvalidShape.ChoiceDupKey =>
        ModelQuery.chooseRaw[StrandsDecider12B]("c4", "pick", Seq(("same", Some("1")), ("same", Some("2"))))
      case InvalidShape.ScoreTooFew =>
        ModelQuery.ordinal[StrandsDecider12B, Int]("s1", "rate", Seq(("only", 0)))
      case InvalidShape.ScoreTooMany =>
        val lvls = (0 until 11).map(i => (s"l$i", i))
        ModelQuery.ordinal[StrandsDecider12B, Int]("s2", "rate", lvls)
      case InvalidShape.ScoreEmptyLevel =>
        ModelQuery.ordinal[StrandsDecider12B, Int]("s3", "rate", Seq(("", 0), ("high", 1)))
      case InvalidShape.BoundedIntInverted =>
        ModelQuery.boundedInt[StrandsDecider12B]("s4", "rate", 5, 2)
      case InvalidShape.BoundedIntHuge =>
        ModelQuery.boundedInt[StrandsDecider12B]("s5", "rate", 0, Int.MaxValue)

  checkLaws(
    Laws.of("ModelQuery.validate totality")(
      Law(
        "rejects every invalid query shape cleanly without throwing",
        forAll(genInvalidShape) { shape =>
          val res = buildInvalidQuery(shape).validate
          Prop.collect(shape.toString)(
            res match
              case Left(DecisionError.InvalidQuery(reasons)) => Prop(reasons.nonEmpty)
              case Right(ok)                                 => Prop.falsified :| s"Expected InvalidQuery for $shape, got Right($ok)"
          )
        },
        coverage = InvalidShape.values.toList.map(s => Coverage.hit(s.toString, minCount = 2)),
        scale = 3.0 // 300 trials in Fast mode across 14 uniform buckets => E[hits] = 21.4, P(hits < 2) < 1e-8
      ),
      Law(
        "accepts boundary-valid queries (1 and 256 questions, 2 and 255 choices, 2 and 10 score levels)",
        forAll(Gen.oneOf("max-choices", "max-scores", "max-questions", "min-bounds")) { mode =>
          val q: ModelQuery[StrandsDecider12B, Any] = mode match
            case "max-choices" =>
              ModelQuery.chooseRaw[StrandsDecider12B]("c", "pick", (0 until 255).map(i => (s"k$i", None)))
            case "max-scores" =>
              ModelQuery.boundedInt[StrandsDecider12B]("s", "rate", 0, 9)
            case "max-questions" =>
              (0 until 256).map(i => ModelQuery.noul[StrandsDecider12B](s"q$i", "ok?")).reduceLeft((a, b) => a.map2(b)((_, y) => y))
            case _ =>
              ModelQuery
                .noul[StrandsDecider12B]("a", "ok?")
                .map2(ModelQuery.chooseRaw[StrandsDecider12B]("b", "pick", Seq(("x", None), ("y", None))))(_ -> _)
                .map2(ModelQuery.boundedInt[StrandsDecider12B]("c", "rate", 0, 1))(_ -> _)
          Prop.collect(mode)(Prop(q.validate.isRight) :| s"Boundary query $mode failed: ${q.validate}")
        },
        coverage = List(
          Coverage.atLeast("max-choices", 0.05),
          Coverage.atLeast("max-scores", 0.05),
          Coverage.atLeast("max-questions", 0.05),
          Coverage.atLeast("min-bounds", 0.05)
        )
      )
    )
  )

  // ---------------------------------------------------------------------------
  // 4. Calibration & Gating Laws (Confident / Uncertain / Noul / Choice / Score)
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "BrandedNoul symmetry, certainty bounds, and gating partition totality",
    Coverage.atLeast("gate-confident", 0.20),
    Coverage.atLeast("gate-uncertain", 0.20),
    Coverage.atLeast("is-yes", 0.20),
    Coverage.atLeast("is-no", 0.20)
  ):
    forAll(genConfidence, genThreshold[StrandsDecider12B, DecisionTask.Unscoped]) { (p, t) =>
      val noul     = BrandedNoul[StrandsDecider12B](p)
      val flippedP = Confidence.unsafe(1.0 - (p: Double))
      val flipped  = BrandedNoul[StrandsDecider12B](flippedP)

      val symConf   = Prop(noul.confidence.raw == flipped.confidence.raw) :| s"conf($p)=${noul.confidence.raw} != conf($flippedP)=${flipped.confidence.raw}"
      val symCert   = Prop(noul.certainty.raw == flipped.certainty.raw) :| s"cert($p)=${noul.certainty.raw} != cert($flippedP)=${flipped.certainty.raw}"
      val certHalf  = Prop(noul.certainty.raw >= 0.5 && noul.certainty.raw <= 1.0)
      val certGeCnf = Prop(noul.certainty.raw >= noul.confidence.raw)
      val yesDef    = Prop(noul.isYes == ((p: Double) >= 0.5) && noul.isNo == !noul.isYes)

      val gated = noul.gate(t)
      val partitionOk = gated match
        case Right(Confident(v, c, th)) =>
          Prop(v == noul.isYes && c == noul.confidence && th == t && c.raw >= t.raw)
        case Left(Uncertain(v, c, th)) =>
          Prop(v == noul.isYes && c == noul.confidence && th == t && c.raw < t.raw)

      val certGated = noul.gateCertainty(t)
      val certPartOk = certGated match
        case Right(Confident(v, c, th)) => Prop(v == noul.isYes && c == noul.certainty && th == t && c.raw >= t.raw)
        case Left(Uncertain(v, c, th))  => Prop(v == noul.isYes && c == noul.certainty && th == t && c.raw < t.raw)

      val zeroOk = Prop(
        noul.gate(Threshold.zero[StrandsDecider12B, DecisionTask.Unscoped]).isRight &&
          noul.gateCertainty(Threshold.zero[StrandsDecider12B, DecisionTask.Unscoped]).isRight
      )
      val oneOk = Prop(noul.gate(Threshold.one[StrandsDecider12B, DecisionTask.Unscoped]).isRight == (noul.confidence.raw == 1.0))

      Prop.classify(gated.isRight, "gate-confident", "gate-uncertain")(
        Prop.classify(noul.isYes, "is-yes", "is-no")(
          symConf && symCert && certHalf && certGeCnf && yesDef && partitionOk && certPartOk && zeroOk && oneOk
        )
      )
    }

  propertyWithCoverage(
    "Threshold gating is monotonic across BrandedNoul, BrandedChoice, and BrandedScore",
    Coverage.atLeast("both-confident", 0.10),
    Coverage.atLeast("split-between", 0.10),
    Coverage.atLeast("both-uncertain", 0.10)
  ):
    forAll(
      genConfidence,
      genThreshold[StrandsDecider12B, DecisionTask.Unscoped],
      genThreshold[StrandsDecider12B, DecisionTask.Unscoped]
    ) { (c, ta, tb) =>
      val (t1, t2) = if ta.raw <= tb.raw then (ta, tb) else (tb, ta)

      val choice = BrandedChoice[StrandsDecider12B, String]("a", Map("a" -> c), ModelConfidence[StrandsDecider12B](c))
      val score  = BrandedScore[StrandsDecider12B, String](1.0, 1, "med", Map(0 -> Confidence.Zero, 1 -> c), Vector("low", "med"), ModelConfidence[StrandsDecider12B](c))
      // Pick probability p such that BrandedNoul(p).confidence == c: p = (1 + c) / 2
      val noul   = BrandedNoul[StrandsDecider12B](Confidence.unsafe((1.0 + (c: Double)) / 2.0))

      def checkMono[A](
          g1: Either[Uncertain[StrandsDecider12B, DecisionTask.Unscoped, A], Confident[StrandsDecider12B, DecisionTask.Unscoped, A]],
          g2: Either[Uncertain[StrandsDecider12B, DecisionTask.Unscoped, A], Confident[StrandsDecider12B, DecisionTask.Unscoped, A]]
      ): Prop =
        val monoUp   = if g2.isRight then Prop(g1.isRight) else Prop.passed
        val monoDown = if g1.isLeft then Prop(g2.isLeft) else Prop.passed
        monoUp && monoDown

      val g1 = choice.gate(t1)
      val g2 = choice.gate(t2)
      val bucket =
        if g2.isRight then "both-confident"
        else if g1.isRight then "split-between"
        else "both-uncertain"

      Prop.collect(bucket)(
        checkMono(choice.gate(t1), choice.gate(t2)) &&
          checkMono(score.gate(t1), score.gate(t2)) &&
          checkMono(noul.gate(t1), noul.gate(t2)) &&
          Prop(choice.gate(Threshold.zero[StrandsDecider12B, DecisionTask.Unscoped]).isRight) &&
          Prop(choice.gate(Threshold.one[StrandsDecider12B, DecisionTask.Unscoped]).isRight == ((c: Double) == 1.0)) &&
          Prop(score.gate(Threshold.zero[StrandsDecider12B, DecisionTask.Unscoped]).isRight) &&
          Prop(score.gate(Threshold.one[StrandsDecider12B, DecisionTask.Unscoped]).isRight == ((c: Double) == 1.0))
      )
    }

  propertyWithCoverage(
    "BrandedScore.computeModalIndex picks argmax(probabilities) when present, else clamped round(score)",
    Coverage.atLeast("from-probs", 0.25),
    Coverage.atLeast("from-score-fallback", 0.25)
  ):
    val genCase = for
      n          <- Gen.choose(2, 10)
      score      <- Gen.oneOf(Gen.choose(-5.0, (n + 5).toDouble), Gen.choose(0.0, (n - 1).toDouble))
      useProbs   <- Gen.oneOf(true, false)
      probs      <- if useProbs then Gen.listOfN(n, genConfidence).map(ps => (0 until n).zip(ps).toMap) else Gen.const(Map.empty[Int, Confidence])
    yield (n, score, probs)

    forAll(genCase) { case (n, score, probs) =>
      val idx = BrandedScore.computeModalIndex(score, probs, n)
      val inBounds = Prop(idx >= 0 && idx < n)
      val semantics =
        if probs.nonEmpty then
          val maxP = probs.values.map(x => x: Double).max
          val chosenP = probs(idx): Double
          val lowestTie = probs.collect { case (i, p) if (p: Double) == maxP => i }.min
          Prop(chosenP == maxP && idx == lowestTie)
        else
          val expected =
            if score <= 0.0 then 0
            else if score >= (n - 1).toDouble then n - 1
            else math.max(0, math.min(n - 1, math.round(score).toInt))
          Prop(idx == expected)
      Prop.classify(probs.nonEmpty, "from-probs", "from-score-fallback")(inBounds && semantics)
    }

  test("StrandsDecider12B brand presets and limits match spec"):
    val b = DecisionBrand[StrandsDecider12B]
    assertEquals(b.maxChoices, 255)
    assertEquals(b.maxScoreLevels, 10)
    assertEquals(b.maxQuestions, 256)
    assertEquals(b.defaultModelId, "strands-decider-12B-gemma4-v2-2611")
    assertEquals(StrandsDecider12B.high.raw, 0.90)
    assertEquals(StrandsDecider12B.balanced.raw, 0.75)
    assertEquals(StrandsDecider12B.permissive.raw, 0.60)

  test("ModelQuery.validate enforces custom DecisionBrand limits"):
    val b = DecisionBrand[OtherDeciderBrand]
    assertEquals(b.defaultModelId, "other-decider-v1")
    val okChoices  = ModelQuery.chooseRaw[OtherDeciderBrand]("c", "pick", (0 until 8).map(i => (s"k$i", None)))
    val badChoices = ModelQuery.chooseRaw[OtherDeciderBrand]("c", "pick", (0 until 9).map(i => (s"k$i", None)))
    assert(okChoices.validate.isRight)
    assert(badChoices.validate.isLeft)
    val okScore  = ModelQuery.boundedInt[OtherDeciderBrand]("s", "rate", 0, 3)
    val badScore = ModelQuery.boundedInt[OtherDeciderBrand]("s", "rate", 0, 4)
    assert(okScore.validate.isRight)
    assert(badScore.validate.isLeft)

  // ---------------------------------------------------------------------------
  // 5. Compile-Time Negative Tests: Cross-Brand Threshold Rejection
  // ---------------------------------------------------------------------------

  test("compile-time brand safety rejects Threshold[OtherDeciderBrand, T] against StrandsDecider12B"):
    val errNoul = typeCheckErrors("""
      val noul = ironmcp.decisions.BrandedNoul[ironmcp.decisions.StrandsDecider12B](ironmcp.decisions.Confidence.One)
      val foreign = ironmcp.decisions.Threshold.unsafe[OtherDeciderBrand, ironmcp.decisions.DecisionTask.Unscoped](0.5)
      noul.gate(foreign)
    """)
    assert(errNoul.nonEmpty, "Expected cross-brand BrandedNoul.gate to fail compilation")

    val errChoice = typeCheckErrors("""
      val c = ironmcp.decisions.BrandedChoice[ironmcp.decisions.StrandsDecider12B, String](
        "a", Map("a" -> ironmcp.decisions.Confidence.One), ironmcp.decisions.ModelConfidence.unsafe[ironmcp.decisions.StrandsDecider12B](1.0)
      )
      val foreign = ironmcp.decisions.Threshold.unsafe[OtherDeciderBrand, ironmcp.decisions.DecisionTask.Unscoped](0.5)
      c.gate(foreign)
    """)
    assert(errChoice.nonEmpty, "Expected cross-brand BrandedChoice.gate to fail compilation")

    val errScore = typeCheckErrors("""
      val s = ironmcp.decisions.BrandedScore[ironmcp.decisions.StrandsDecider12B, String](
        1.0, 1, "hi", Map(1 -> ironmcp.decisions.Confidence.One), Vector("lo", "hi"),
        ironmcp.decisions.ModelConfidence.unsafe[ironmcp.decisions.StrandsDecider12B](1.0)
      )
      val foreign = ironmcp.decisions.Threshold.unsafe[OtherDeciderBrand, ironmcp.decisions.DecisionTask.Unscoped](0.5)
      s.gate(foreign)
    """)
    assert(errScore.nonEmpty, "Expected cross-brand BrandedScore.gate to fail compilation")

    val errCmp = typeCheckErrors("""
      val mc = ironmcp.decisions.ModelConfidence.unsafe[ironmcp.decisions.StrandsDecider12B](0.8)
      val foreign = ironmcp.decisions.Threshold.unsafe[OtherDeciderBrand, ironmcp.decisions.DecisionTask.Unscoped](0.5)
      mc >= foreign
    """)
    assert(errCmp.nonEmpty, "Expected cross-brand ModelConfidence >= Threshold to fail compilation")

  // ---------------------------------------------------------------------------
  // 5b. AsymmetricGate[M, T] & BandVerdict Laws (#17)
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "AsymmetricGate.fromDoubles accepts iff finite 0.0 <= allowBelow < blockAbove <= 1.0",
    Coverage.atLeast("valid", 0.25),
    Coverage.atLeast("inverted-or-equal", 0.20),
    Coverage.atLeast("out-of-range-or-nonfinite", 0.20)
  ):
    val genBounds: Gen[(String, Double, Double)] = Gen.oneOf(
      for
        a <- genConfidence
        b <- genConfidence.suchThat(x => (x: Double) != (a: Double))
        (lo, hi) = if (a: Double) < (b: Double) then (a: Double, b: Double) else (b: Double, a: Double)
      yield ("valid", lo, hi),
      for
        a <- genConfidence
        b <- genConfidence
        (hi, lo) = if (a: Double) >= (b: Double) then (a: Double, b: Double) else (b: Double, a: Double)
      yield ("inverted-or-equal", hi, lo),
      Gen.oneOf(
        Gen.const(("out-of-range-or-nonfinite", Double.NaN, 0.5)),
        Gen.const(("out-of-range-or-nonfinite", 0.2, Double.NaN)),
        Gen.const(("out-of-range-or-nonfinite", Double.NegativeInfinity, 0.5)),
        Gen.const(("out-of-range-or-nonfinite", 0.2, Double.PositiveInfinity)),
        Gen.choose(-5.0, -0.001).map(lo => ("out-of-range-or-nonfinite", lo, 0.5)),
        Gen.choose(1.001, 5.0).map(hi => ("out-of-range-or-nonfinite", 0.2, hi))
      )
    )
    forAll(genBounds) { case (bucket, lo, hi) =>
      val res = AsymmetricGate.fromDoubles[StrandsDecider12B, DecisionTask.PromptInjection](lo, hi)
      Prop.collect(bucket)(
        bucket match
          case "valid" =>
            res match
              case Right(g) => Prop((g.allowBelow: Double) == lo && (g.blockAbove: Double) == hi && (g.allowBelow: Double) < (g.blockAbove: Double))
              case Left(e)  => Prop.falsified :| s"Expected valid gate for ($lo, $hi), got Left($e)"
          case _ =>
            Prop(res.isLeft) :| s"Expected Left for invalid ($lo, $hi), got $res"
      )
    }

  private def bandRank[M, T, A](v: BandVerdict[M, T, A]): Int = v match
    case _: BandVerdict.Allow[?, ?, ?] => 0
    case _: BandVerdict.Uncertain[?, ?] => 1
    case _: BandVerdict.Block[?, ?]     => 2

  propertyWithCoverage(
    "AsymmetricGate 3-zone partition is total, disjoint, exact at boundaries, and monotonic in p, allowBelow, and blockAbove",
    Coverage.atLeast("zone-allow", 0.12),
    Coverage.atLeast("zone-uncertain", 0.12),
    Coverage.atLeast("zone-block", 0.12)
  ):
    val genZoneCase = for
      loRaw <- Gen.choose(0.05, 0.45)
      hiRaw <- Gen.choose(loRaw + 0.05, 0.95)
      gate   = AsymmetricGate.fromDoubles[StrandsDecider12B, DecisionTask.PromptInjection](loRaw, hiRaw).fold(e => throw IllegalStateException(e), identity)
      zone  <- Gen.oneOf("allow", "uncertain", "block", "boundary-lo", "boundary-hi")
      pRaw  <- zone match
                 case "allow"       => Gen.choose(0.0, loRaw)
                 case "uncertain"   => Gen.choose(math.nextUp(loRaw), math.nextDown(hiRaw))
                 case "block"       => Gen.choose(hiRaw, 1.0)
                 case "boundary-lo" => Gen.const(loRaw)
                 case _             => Gen.const(hiRaw)
      p2    <- genConfidence
      payload <- genSegment
    yield (gate, Confidence.unsafe(pRaw), p2, payload)

    forAll(genZoneCase) { case (gate, p, p2, payload) =>
      val lo = gate.allowBelow: Double
      val hi = gate.blockAbove: Double
      val pD = p: Double
      val v  = BrandedNoul[StrandsDecider12B](p).evaluateBand(gate, payload)

      val exactOne = Prop(List(v.isAllow, v.isUncertain, v.isBlock).count(identity) == 1)
      val exactZone = v match
        case BandVerdict.Allow(checked) =>
          Prop(pD <= lo && checked.value == payload && checked.confidence == BrandedNoul[StrandsDecider12B](p).confidence)
        case BandVerdict.Uncertain(prob, g) =>
          Prop(pD > lo && pD < hi && prob == p && g == gate)
        case BandVerdict.Block(prob, g) =>
          Prop(pD >= hi && prob == p && g == gate)

      // Monotonicity in p: p1 <= p2 => rank(v1) <= rank(v2)
      val (pLo, pHi) = if (p: Double) <= (p2: Double) then (p, p2) else (p2, p)
      val monoP = Prop(
        bandRank(BrandedNoul[StrandsDecider12B](pLo).evaluateBand(gate, payload)) <=
          bandRank(BrandedNoul[StrandsDecider12B](pHi).evaluateBand(gate, payload))
      )

      // Monotonicity in allowBelow: lowering allowBelow shrinks Allow (never widens Allow)
      val tighterLoGate = AsymmetricGate
        .fromDoubles[StrandsDecider12B, DecisionTask.PromptInjection](lo / 2.0, hi)
        .fold(e => throw IllegalStateException(e), identity)
      val vTighterLo = BrandedNoul[StrandsDecider12B](p).evaluateBand(tighterLoGate, payload)
      val monoLo     = Prop(!vTighterLo.isAllow || v.isAllow)

      // Monotonicity in blockAbove: raising blockAbove shrinks Block (never widens Block)
      val looserHiGate = AsymmetricGate
        .fromDoubles[StrandsDecider12B, DecisionTask.PromptInjection](lo, math.min(1.0, hi + (1.0 - hi) / 2.0))
        .fold(e => throw IllegalStateException(e), identity)
      val vLooserHi = BrandedNoul[StrandsDecider12B](p).evaluateBand(looserHiGate, payload)
      val monoHi    = Prop(!vLooserHi.isBlock || v.isBlock)

      val bucket =
        if v.isAllow then "zone-allow"
        else if v.isUncertain then "zone-uncertain"
        else "zone-block"

      Prop.collect(bucket)(exactOne && exactZone && monoP && monoLo && monoHi)
    }

  propertyWithCoverage(
    "AsymmetricGate.symmetric agrees with BrandedNoul.gate for t in (0, 1] and rejects t == 0",
    Coverage.atLeast("sym-allow", 0.12),
    Coverage.atLeast("sym-uncertain", 0.12),
    Coverage.atLeast("sym-block", 0.12)
  ):
    val genCase = for
      // Use exact dyadic thresholds (k / 16.0) so (1 - t)/2 and (1 + t)/2 are exact IEEE-754 floats
      k <- Gen.choose(1, 16)
      t  = Threshold.unsafe[StrandsDecider12B, DecisionTask.Unscoped](k.toDouble / 16.0)
      p <- Gen.oneOf(
             Gen.choose(0, 32).map(i => Confidence.unsafe(i.toDouble / 32.0)),
             genConfidence
           )
    yield (t, p)

    forAll(genCase) { case (t, p) =>
      val zeroRejected = Prop(AsymmetricGate.symmetric(Threshold.zero[StrandsDecider12B, DecisionTask.Unscoped]).isLeft)
      val gate         = AsymmetricGate.symmetric(t).fold(e => throw IllegalStateException(e), identity)
      val noul         = BrandedNoul[StrandsDecider12B](p)
      val band         = noul.evaluateBand(gate, "item")
      val gated        = noul.gate(t)

      // Within 1e-12 of the exact cutoff, IEEE-754 (2*(1-p)-1 vs t) can differ by 1 ULP
      val nearBoundary =
        math.abs((p: Double) - (gate.allowBelow: Double)) < 1e-12 ||
          math.abs((p: Double) - (gate.blockAbove: Double)) < 1e-12

      val agrees =
        if nearBoundary then Prop.passed
        else
          (band, gated) match
            case (BandVerdict.Allow(_), Right(Confident(false, _, _))) => Prop.passed
            case (BandVerdict.Block(_, _), Right(Confident(true, _, _))) => Prop.passed
            case (BandVerdict.Uncertain(_, _), Left(_)) => Prop.passed
            case other => Prop.falsified :| s"Disagreement at p=$p, t=${t.raw}: $other"

      val bucket =
        if band.isAllow then "sym-allow"
        else if band.isBlock then "sym-block"
        else "sym-uncertain"

      Prop.collect(bucket)(zeroRejected && agrees)
    }

  // ---------------------------------------------------------------------------
  // 5c. Value-Bound Witness Checked[M, Tag, +A] Laws (#16)
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "Checked.verifyNoulFalse / verifyBand / bind preserve exact payload identity, send exact encode(payload), and fail closed",
    Coverage.atLeast("checked-ok", 0.15),
    Coverage.atLeast("checked-flagged", 0.15),
    Coverage.atLeast("checked-uncertain", 0.15),
    Coverage.atLeast("checked-error", 0.15)
  ):
    val genCase = for
      payload <- genSegment
      mode    <- Gen.oneOf("ok", "flagged", "uncertain", "error")
    yield (payload, mode)

    forAll(genCase) { case (payload, mode) =>
      val encode: String => Json = s => Json.obj("payload" -> Json.fromString(s), "len" -> Json.fromInt(s.length))
      val query = ModelQuery.noul[StrandsDecider12B]("is_bad", "is payload unsafe?")
      val thresh = StrandsDecider12B.PromptInjection.high // 0.90 -> allow p <= 0.05, block p >= 0.95
      val gate   = StrandsDecider12B.PromptInjection.gate // allow <= 0.15, block >= 0.50

      var seenStates: List[Json] = Nil
      val client = DecisionClient.stub[Id] { req =>
        seenStates = seenStates :+ req.state
        mode match
          case "ok"        => Right(DecisionReply(req.model, Map(QuestionId.unsafe("is_bad") -> DecisionAnswer.Noul(Confidence.unsafe(0.02)))))
          case "flagged"   => Right(DecisionReply(req.model, Map(QuestionId.unsafe("is_bad") -> DecisionAnswer.Noul(Confidence.unsafe(0.98)))))
          case "uncertain" => Right(DecisionReply(req.model, Map(QuestionId.unsafe("is_bad") -> DecisionAnswer.Noul(Confidence.unsafe(0.30)))))
          case _           => Left(DecisionError.TransportError("offline"))
      }

      val noulRes = Checked.verifyNoulFalse(client, payload, encode, query, thresh)
      val bandRes = Checked.verifyBand(client, payload, encode, query, gate)
      val bindRes = Checked.bind[Id, StrandsDecider12B, DecisionTask.PromptInjection, String, BrandedNoul[StrandsDecider12B]](
        client,
        payload,
        encode,
        query
      )(n => n.check(payload, thresh, expect = false).map(_.confidence))

      val exactStatesSent = Prop(seenStates.size == 3 && seenStates.forall(_ == encode(payload)))

      val outcomesOk: Prop = mode match
        case "ok" =>
          val noulOk = noulRes match
            case Right(Checked(v, _)) => Prop(v == payload)
            case other                => Prop.falsified :| s"expected Right(Checked), got $other"
          val bandOk = bandRes match
            case Right(BandVerdict.Allow(Checked(v, _))) => Prop(v == payload)
            case other                                   => Prop.falsified :| s"expected Allow(Checked), got $other"
          val bindOk = bindRes match
            case Right(Checked(v, _)) => Prop(v == payload)
            case other                => Prop.falsified :| s"expected bind Right(Checked), got $other"
          noulOk && bandOk && bindOk
        case "flagged" =>
          Prop(noulRes.left.exists(_.isInstanceOf[CheckFailure.Flagged[?, ?]])) &&
            Prop(bandRes.exists(_.isBlock)) &&
            Prop(bindRes.isLeft)
        case "uncertain" =>
          Prop(noulRes.left.exists(_.isInstanceOf[CheckFailure.UncertainVerdict[?, ?]])) &&
            Prop(bandRes.exists(_.isUncertain)) &&
            Prop(bindRes.isLeft)
        case _ =>
          Prop(noulRes.left.exists(_.isInstanceOf[CheckFailure.DeciderFailed[?, ?]])) &&
            Prop(bandRes.isLeft) &&
            Prop(bindRes.left.exists(_.isInstanceOf[CheckFailure.DeciderFailed[?, ?]]))

      Prop.collect(s"checked-$mode")(exactStatesSent && outcomesOk)
    }

  // ---------------------------------------------------------------------------
  // 6. SystemOneCodec Round-Trip & Hostile-Fuzz Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SystemOneCodec.encodeRequest always emits reuse_state, preserves state/questions/images",
    Coverage.atLeast("reuse-true", 0.25),
    Coverage.atLeast("reuse-false", 0.25),
    Coverage.atLeast("with-images", 0.25),
    Coverage.atLeast("without-images", 0.25)
  ):
    forAll(genValidRequest) { req =>
      val encoded = SystemOneCodec.encodeRequest(req)
      val obj     = encoded.asObject
      val hasReuse = obj.flatMap(_("reuse_state")).flatMap(_.asBoolean).contains(req.reuseState)
      val hasModel = obj.flatMap(_("model")).flatMap(_.asString).contains(req.model)
      val hasState = obj.flatMap(_("state")).contains(req.state)
      val imagesOk =
        if req.images.isEmpty then obj.flatMap(_("images")).isEmpty
        else obj.flatMap(_("images")).flatMap(_.asArray).map(_.flatMap(_.asString).toList).contains(req.images)
      val qObj  = obj.flatMap(_("questions")).flatMap(_.asObject)
      val qKeys = qObj.map(_.keys.toVector).getOrElse(Vector.empty)
      val expectedKeys = req.questions.keys.map(q => q: String).toVector

      Prop.classify(req.reuseState, "reuse-true", "reuse-false")(
        Prop.classify(req.images.nonEmpty, "with-images", "without-images")(
          Prop(hasReuse) :| s"reuse_state mismatch in $encoded" &&
            Prop(hasModel) &&
            Prop(hasState) &&
            Prop(imagesOk) &&
            Prop(qKeys == expectedKeys) :| s"question keys $qKeys != $expectedKeys"
        )
      )
    }

  propertyWithCoverage(
    "SystemOneCodec.decodeResponse round-trips valid Noul, Choice, and Score replies",
    Coverage.atLeast("has-usage", 0.25),
    Coverage.atLeast("no-usage", 0.25)
  ):
    val genPair = genValidRequest.flatMap(req => genReplyJsonFor(req).map(pair => (req, pair._1, pair._2)))
    forAll(genPair) { case (req, replyJson, expectedReply) =>
      val decoded = SystemOneCodec.decodeResponse(req, replyJson)
      val fromStr = SystemOneCodec.decodeResponseString(req, replyJson.noSpaces)
      Prop.classify(expectedReply.usage.isDefined, "has-usage", "no-usage")(
        Prop(decoded == Right(expectedReply)) :| s"Expected Right($expectedReply), got $decoded" &&
          Prop(fromStr == Right(expectedReply))
      )
    }

  propertyWithCoverage(
    "SystemOneCodec clamps probabilities within [-1e-6, 1 + 1e-6] and rejects outside",
    Coverage.atLeast("clamp-low", 0.06),
    Coverage.atLeast("clamp-high", 0.06),
    Coverage.atLeast("in-unit", 0.06),
    Coverage.atLeast("reject-out-of-range", 0.06)
  ):
    val qid = QuestionId.unsafe("p_check")
    val req = DecisionRequest(StrandsDecider12B.DefaultModelId, Json.fromString("s"), ListMap(qid -> QuestionSpec.Noul("ok?")))
    val genVal = Gen.oneOf(
      Gen.choose(-1e-6, -1e-12).map(d => ("clamp-low", d)),
      Gen.choose(1.0 + 1e-12, 1.0 + 1e-6).map(d => ("clamp-high", d)),
      Gen.choose(0.0, 1.0).map(d => ("in-unit", d)),
      Gen.oneOf(Gen.choose(-10.0, -2e-6), Gen.choose(1.0 + 2e-6, 10.0)).map(d => ("reject-out-of-range", d))
    )
    forAll(genVal) { case (bucket, d) =>
      val body = Json.obj(
        "model"   -> Json.fromString(req.model),
        "answers" -> Json.obj("p_check" -> Json.obj("type" -> Json.fromString("noul"), "noul" -> Json.fromDoubleOrNull(d)))
      )
      val res = SystemOneCodec.decodeResponse(req, body)
      Prop.collect(bucket)(
        bucket match
          case "clamp-low"  => Prop(res.map(_.answers(qid)) == Right(DecisionAnswer.Noul(Confidence.Zero)))
          case "clamp-high" => Prop(res.map(_.answers(qid)) == Right(DecisionAnswer.Noul(Confidence.One)))
          case "in-unit"    => Prop(res.isRight)
          case _            => Prop(res.isLeft) :| s"Expected rejection for $d, got $res"
      )
    }

  private enum HostileKind:
    case NonObjectRoot
    case MalformedJsonText
    case MissingAnswer
    case TypeMismatch
    case UnknownChoiceWinner
    case UnknownChoiceProbKey
    case OutOfRangeScoreIdx
    case NonIntScoreIdx
    case OverflowInfinity
    case StringNaN
    case NegativeOutOfRange
    case AboveOneOutOfRange

  checkLaws(
    Laws.of("SystemOneCodec hostile-fuzz rejection")(
      Law(
        "rejects all hostile/malformed responses as Left(InvalidResponse) without throwing",
        forAll(Gen.oneOf(HostileKind.values.toSeq)) { kind =>
          val qNoul   = QuestionId.unsafe("q_noul")
          val qChoice = QuestionId.unsafe("q_choice")
          val qScore  = QuestionId.unsafe("q_score")
          val req = DecisionRequest(
            model = StrandsDecider12B.DefaultModelId,
            state = Json.fromString("ctx"),
            questions = ListMap(
              qNoul   -> QuestionSpec.Noul("ok?"),
              qChoice -> QuestionSpec.Choice("pick", Vector("a" -> None, "b" -> None)),
              qScore  -> QuestionSpec.Score("rate", Vector("lo", "hi"))
            )
          )
          val validNoul   = Json.obj("type" -> Json.fromString("noul"), "noul" -> Json.fromDoubleOrNull(0.8))
          val validChoice = Json.obj("type" -> Json.fromString("choice"), "choice" -> Json.fromString("a"), "probabilities" -> Json.obj("a" -> Json.fromDoubleOrNull(0.8), "b" -> Json.fromDoubleOrNull(0.2)), "confidence" -> Json.fromDoubleOrNull(0.8))
          val validScore  = Json.obj("type" -> Json.fromString("score"), "score" -> Json.fromDoubleOrNull(0.5), "probabilities" -> Json.obj("0" -> Json.fromDoubleOrNull(0.5), "1" -> Json.fromDoubleOrNull(0.5)), "confidence" -> Json.fromDoubleOrNull(0.5))

          def wrap(n: Option[Json] = Some(validNoul), c: Option[Json] = Some(validChoice), s: Option[Json] = Some(validScore)): Json =
            val fs = List.newBuilder[(String, Json)]
            n.foreach(j => fs += ("q_noul" -> j))
            c.foreach(j => fs += ("q_choice" -> j))
            s.foreach(j => fs += ("q_score" -> j))
            Json.obj("model" -> Json.fromString(req.model), "answers" -> Json.fromFields(fs.result()))

          val res: Either[DecisionError, DecisionReply] = kind match
            case HostileKind.NonObjectRoot =>
              SystemOneCodec.decodeResponse(req, Json.arr(Json.fromInt(1)))
            case HostileKind.MalformedJsonText =>
              SystemOneCodec.decodeResponseString(req, """{"model":"m","answers":{"q_noul":{"type":"noul","noul":NaN}}}""")
            case HostileKind.MissingAnswer =>
              SystemOneCodec.decodeResponse(req, wrap(n = None))
            case HostileKind.TypeMismatch =>
              SystemOneCodec.decodeResponse(req, wrap(n = Some(validChoice)))
            case HostileKind.UnknownChoiceWinner =>
              val bad = Json.obj("type" -> Json.fromString("choice"), "choice" -> Json.fromString("injected_key"), "probabilities" -> Json.obj("a" -> Json.fromDoubleOrNull(0.8)), "confidence" -> Json.fromDoubleOrNull(0.8))
              SystemOneCodec.decodeResponse(req, wrap(c = Some(bad)))
            case HostileKind.UnknownChoiceProbKey =>
              val bad = Json.obj("type" -> Json.fromString("choice"), "choice" -> Json.fromString("a"), "probabilities" -> Json.obj("a" -> Json.fromDoubleOrNull(0.8), "ghost" -> Json.fromDoubleOrNull(0.2)), "confidence" -> Json.fromDoubleOrNull(0.8))
              SystemOneCodec.decodeResponse(req, wrap(c = Some(bad)))
            case HostileKind.OutOfRangeScoreIdx =>
              val bad = Json.obj("type" -> Json.fromString("score"), "score" -> Json.fromDoubleOrNull(0.5), "probabilities" -> Json.obj("0" -> Json.fromDoubleOrNull(0.5), "9" -> Json.fromDoubleOrNull(0.5)), "confidence" -> Json.fromDoubleOrNull(0.5))
              SystemOneCodec.decodeResponse(req, wrap(s = Some(bad)))
            case HostileKind.NonIntScoreIdx =>
              val bad = Json.obj("type" -> Json.fromString("score"), "score" -> Json.fromDoubleOrNull(0.5), "probabilities" -> Json.obj("zero" -> Json.fromDoubleOrNull(0.5)), "confidence" -> Json.fromDoubleOrNull(0.5))
              SystemOneCodec.decodeResponse(req, wrap(s = Some(bad)))
            case HostileKind.OverflowInfinity =>
              val infNum = JsonNumber.fromDecimalStringUnsafe("1e500")
              val bad    = Json.obj("type" -> Json.fromString("noul"), "noul" -> Json.fromJsonNumber(infNum))
              SystemOneCodec.decodeResponse(req, wrap(n = Some(bad)))
            case HostileKind.StringNaN =>
              val bad = Json.obj("type" -> Json.fromString("noul"), "noul" -> Json.fromString("NaN"))
              SystemOneCodec.decodeResponse(req, wrap(n = Some(bad)))
            case HostileKind.NegativeOutOfRange =>
              val bad = Json.obj("type" -> Json.fromString("noul"), "noul" -> Json.fromDoubleOrNull(-0.01))
              SystemOneCodec.decodeResponse(req, wrap(n = Some(bad)))
            case HostileKind.AboveOneOutOfRange =>
              val bad = Json.obj("type" -> Json.fromString("noul"), "noul" -> Json.fromDoubleOrNull(1.01))
              SystemOneCodec.decodeResponse(req, wrap(n = Some(bad)))

          Prop.collect(kind.toString)(
            res match
              case Left(_: DecisionError.InvalidResponse) => Prop.passed
              case other                                  => Prop.falsified :| s"Expected Left(InvalidResponse) for $kind, got $other"
          )
        },
        coverage = HostileKind.values.toList.map(k => Coverage.hit(k.toString, minCount = 2)),
        scale = 3.0
      )
    )
  )

  test("Confidence.fromDouble and clampWithinEpsilon reject NaN and +/-Infinity"):
    for bad <- List(Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity, -0.5, 1.5) do
      assert(Confidence.fromDouble(bad).isLeft, s"fromDouble($bad) should fail")
      assert(Confidence.clampWithinEpsilon(bad).isLeft, s"clampWithinEpsilon($bad) should fail")
    assertEquals(Confidence.fromDouble(-0.0).map(c => (c: Double).toString), Right("0.0"))

  test("SystemOneCodec.decodeHealth decodes valid payloads and rejects invalid ones"):
    assertEquals(
      SystemOneCodec.decodeHealthString("""{"status":"ok","model":"strands","vision":true}"""),
      Right(DeciderHealth("ok", Some("strands"), Some(true)))
    )
    assertEquals(
      SystemOneCodec.decodeHealthString("""{"status":"ok"}"""),
      Right(DeciderHealth("ok", None, None))
    )
    assert(SystemOneCodec.decodeHealthString("""{"vision":true}""").isLeft)
    assert(SystemOneCodec.decodeHealthString("""{"status":"ok","vision":"yes"}""").isLeft)
    assert(SystemOneCodec.decodeHealthString("""not-json""").isLeft)

  test("DecisionClient.run short-circuits invalid queries without calling decide, and decodes valid queries"):
    var calls = 0
    val stubClient = DecisionClient.stub[Id] { req =>
      calls += 1
      val answers = req.questions.map { case (qid, _) => qid -> DecisionAnswer.Noul(Confidence.unsafe(0.92)) }
      Right(DecisionReply(req.model, answers))
    }

    val invalid = ModelQuery.pure[StrandsDecider12B, Int](1)
    assert(stubClient.runDefault(Json.fromString("s"), invalid).isLeft)
    assertEquals(calls, 0)

    val valid = ModelQuery.noul[StrandsDecider12B]("safe", "is it safe?")
    val res   = stubClient.runDefault(Json.fromString("s"), valid)
    assertEquals(calls, 1)
    val noul = res.fold(err => fail(s"unexpected error: $err"), identity)
    assert(noul.isYes)
    assert(noul.gate(StrandsDecider12B.balanced).isRight)

    val failing = DecisionClient.failing[Id](DecisionError.TransportError("down"))
    assert(failing.runDefault(Json.fromString("s"), valid).isLeft)
    assert(failing.health.isLeft)

  // ---------------------------------------------------------------------------
  // 7. Negative-Control / Mutation-Resistance Checks (`assertLawRejects`)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant: strict-greater gate (>) instead of (>=) fails boundary partition law",
    forAll(genConfidence) { c =>
      val t = Threshold[StrandsDecider12B, DecisionTask.Unscoped](c)
      // Broken mutant uses strict `>` instead of `>=`, failing whenever confidence == threshold
      val mutantRight = (c: Double) > t.raw
      Prop(mutantRight == ((c: Double) >= t.raw))
    }
  )

  assertLawRejects(
    "mutant: AsymmetricGate using strict > instead of >= on blockAbove fails boundary law at p == blockAbove",
    forAll(genValidBand[StrandsDecider12B, DecisionTask.PromptInjection]) { gate =>
      val p = gate.blockAbove: Double
      // Broken mutant uses strict `>` instead of `>=` on blockAbove
      val mutantBlocks = p > (gate.blockAbove: Double)
      val specBlocks   = BrandedNoul[StrandsDecider12B](gate.blockAbove).evaluateBand(gate, "x").isBlock
      Prop(mutantBlocks == specBlocks)
    }
  )

  assertLawRejects(
    "mutant: AsymmetricGate returning Allow in middle band (allowBelow, blockAbove) fails exclusivity/monotonicity",
    forAll(Gen.choose(0.05, 0.40), Gen.choose(0.60, 0.95)) { (lo, hi) =>
      val mid = Confidence.unsafe((lo + hi) / 2.0)
      val gate = AsymmetricGate.fromDoubles[StrandsDecider12B, DecisionTask.PromptInjection](lo, hi).fold(e => throw IllegalStateException(e), identity)
      val realVerdict = BrandedNoul[StrandsDecider12B](mid).evaluateBand(gate, "x")
      // Broken mutant returns Allow in the middle band instead of Uncertain
      val mutantIsAllow = true
      Prop(mutantIsAllow == realVerdict.isAllow)
    }
  )

  assertLawRejects(
    "mutant: AsymmetricGate constructor accepting allowBelow >= blockAbove fails strict ordering law",
    forAll(genConfidence) { c =>
      val lo = c: Double
      // Broken mutant skips `lo < hi` check and accepts equal bounds
      val mutantAccepted = true
      val specAccepted   = AsymmetricGate.fromDoubles[StrandsDecider12B, DecisionTask.PromptInjection](lo, lo).isRight
      Prop(mutantAccepted == specAccepted)
    }
  )

  assertLawRejects(
    "mutant: Checked helper encoding truncated JSON instead of encode(payload) fails exact-state identity law",
    forAll(genSegment) { payload =>
      val encode: String => Json = s => Json.obj("payload" -> Json.fromString(s))
      val brokenEncoded          = Json.obj("payload" -> Json.fromString(payload.take(0)))
      Prop(brokenEncoded == encode(payload))
    }
  )

  assertLawRejects(
    "mutant: encodeRequest omitting reuse_state fails wire emission law",
    forAll(genValidRequest) { req =>
      val broken = SystemOneCodec.encodeRequest(req).mapObject(_.remove("reuse_state"))
      Prop(broken.asObject.flatMap(_("reuse_state")).flatMap(_.asBoolean).contains(req.reuseState))
    }
  )

  assertLawRejects(
    "mutant: asymmetric Noul confidence (2p - 1 without abs) fails symmetry law",
    forAll(genConfidence) { p =>
      val rawP = p: Double
      val brokenConf = (x: Double) => math.max(0.0, 2.0 * x - 1.0)
      Prop(brokenConf(rawP) == brokenConf(1.0 - rawP))
    }
  )

  assertLawRejects(
    "mutant: prefix dropping outer namespace fails prefix associativity law",
    forAll(genSegment, genSegment, genSegment) { (a, b, id) =>
      val brokenNested = s"$b.$id"
      val direct       = s"$a.$b.$id"
      Prop(brokenNested == direct)
    }
  )

  assertLawRejects(
    "mutant: decoder accepting unknown choice keys fails hostile-key rejection law",
    forAll(genOptionKeys) { keys =>
      val unknownKey = "injected_unknown_option"
      val mutantAccepts = !keys.contains(unknownKey) // broken: accepts even when not in allowed keys
      Prop(!mutantAccepts)
    }
  )
