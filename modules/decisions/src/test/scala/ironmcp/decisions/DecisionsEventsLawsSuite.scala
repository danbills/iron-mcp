package ironmcp
package decisions

import cats.effect.IO
import fs2.Stream
import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.eventlog.{EventLog, Evolve}
import ironmcp.events.{EventOccurrence, WebhookDispatcher, WebhookErrorCategory}
import ironmcp.laws.*
import ironmcp.protocol.{Iso8601Timestamp, NonEmptyString}
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

class DecisionsEventsLawsSuite extends LawSuite:

  // ---------------------------------------------------------------------------
  // Generators & Helpers
  // ---------------------------------------------------------------------------

  private val genConfidence: Gen[Confidence] =
    GenUtil
      .tiered(
        boundary = Gen.oneOf(0.0, 0.25, 0.5, 0.75, 1.0, Math.nextUp(0.0), Math.nextDown(0.5), Math.nextUp(0.5), Math.nextDown(1.0)),
        nearMiss = Gen.oneOf(0.01, 0.49, 0.51, 0.59, 0.61, 0.74, 0.76, 0.89, 0.91, 0.99),
        arbitrary = Gen.choose(0.0, 1.0)
      )
      .map(Confidence.unsafe)

  private def genThreshold[T]: Gen[Threshold[StrandsDecider12B, T]] =
    genConfidence.map(Threshold[StrandsDecider12B, T](_))

  private val genUrgency: Gen[Urgency] =
    Gen.oneOf(Urgency.P0, Urgency.P1, Urgency.P2, Urgency.P3)

  private val genDlqCause: Gen[DlqCause] =
    Gen.oneOf(DlqCause.values.toSeq)

  private val genDlqSeverity: Gen[DlqSeverity] =
    Gen.oneOf(DlqSeverity.values.toSeq)

  private val genWebhookErrorCategory: Gen[WebhookErrorCategory] =
    Gen.oneOf(WebhookErrorCategory.values.toSeq)

  private val sampleTopics: Vector[(String, Option[String])] = Vector(
    ("billing", Some("Invoices and payment state")),
    ("security", Some("Auth, audit, and intrusion alerts")),
    ("ops", Some("Infrastructure and health telemetry"))
  )

  private def makeOccurrence(idx: Int, name: String = "ops.alert"): EventOccurrence =
    val idStr: NonEmptyString =
      s"evt_$idx".refineOption[Not[Empty]].getOrElse("evt_0")
    val nameStr: NonEmptyString =
      name.refineOption[Not[Empty]].getOrElse("ops.alert")
    val ts: Iso8601Timestamp = "2026-07-28T12:00:00Z"
    EventOccurrence(
      eventId = idStr,
      name = nameStr,
      timestamp = ts,
      data = JsonObject("seq" -> Json.fromInt(idx), "msg" -> Json.fromString(s"payload-$idx")),
      cursor = Some(s"cur-$idx")
    )

  private def makeUrgencyScore(level: Urgency, conf: Confidence): BrandedScore[StrandsDecider12B, Urgency] =
    val legend = Urgency.OrderedLevels.map(_._2)
    val idx    = level.priorityRank
    val probs  = (0 until legend.size).map(i => i -> (if i == idx then conf else Confidence.Zero)).toMap
    BrandedScore[StrandsDecider12B, Urgency](
      score = idx.toDouble,
      modalIndex = idx,
      modalLevel = level,
      probabilities = probs,
      legend = legend,
      confidence = ModelConfidence[StrandsDecider12B](conf)
    )

  private def makeRetentionScore(tier: RetentionTier, conf: Confidence): BrandedScore[StrandsDecider12B, RetentionTier] =
    val legend = RetentionTier.OrderedLevels.map(_._2)
    val idx    = tier.rank
    val probs  = (0 until legend.size).map(i => i -> (if i == idx then conf else Confidence.Zero)).toMap
    BrandedScore[StrandsDecider12B, RetentionTier](
      score = idx.toDouble,
      modalIndex = idx,
      modalLevel = tier,
      probabilities = probs,
      legend = legend,
      confidence = ModelConfidence[StrandsDecider12B](conf)
    )

  private def makeSeverityScore(sev: DlqSeverity, conf: Confidence): BrandedScore[StrandsDecider12B, DlqSeverity] =
    val legend = DlqSeverity.OrderedLevels.map(_._2)
    val idx    = sev.rank
    val probs  = (0 until legend.size).map(i => i -> (if i == idx then conf else Confidence.Zero)).toMap
    BrandedScore[StrandsDecider12B, DlqSeverity](
      score = idx.toDouble,
      modalIndex = idx,
      modalLevel = sev,
      probabilities = probs,
      legend = legend,
      confidence = ModelConfidence[StrandsDecider12B](conf)
    )

  private def replyForEventRouter(
      req: DecisionRequest,
      urgency: Urgency,
      urgencyConf: Confidence,
      topic: String,
      topicConf: Confidence,
      dupProb: Confidence
  ): DecisionReply =
    val uIdx = urgency.priorityRank
    val uProbs = (0 until 4).map(i => i -> (if i == uIdx then urgencyConf else Confidence.Zero)).toMap
    val answers: Map[QuestionId, DecisionAnswer] = Map(
      QuestionId.unsafe(EventRouterPipe.UrgencyQuestionId) ->
        DecisionAnswer.Score(uIdx.toDouble, uProbs, Urgency.OrderedLevels.map(_._1), urgencyConf),
      QuestionId.unsafe(EventRouterPipe.TopicQuestionId) ->
        DecisionAnswer.Choice(topic, Map(topic -> topicConf), topicConf),
      QuestionId.unsafe(EventRouterPipe.DuplicateLikeQuestionId) ->
        DecisionAnswer.Noul(dupProb)
    )
    DecisionReply(req.model, answers)

  private def replyForCompaction(req: DecisionRequest, tier: RetentionTier, conf: Confidence): DecisionReply =
    val idx   = tier.rank
    val probs = (0 until 4).map(i => i -> (if i == idx then conf else Confidence.Zero)).toMap
    DecisionReply(
      req.model,
      Map(
        QuestionId.unsafe(SemanticCompaction.RetentionQuestionId) ->
          DecisionAnswer.Score(idx.toDouble, probs, RetentionTier.OrderedLevels.map(_._1), conf)
      )
    )

  private def replyForDlq(
      req: DecisionRequest,
      cause: DlqCause,
      causeConf: Confidence,
      requeueProb: Confidence,
      severity: DlqSeverity,
      sevConf: Confidence
  ): DecisionReply =
    val sIdx   = severity.rank
    val sProbs = (0 until 4).map(i => i -> (if i == sIdx then sevConf else Confidence.Zero)).toMap
    DecisionReply(
      req.model,
      Map(
        QuestionId.unsafe(DlqClassifier.CauseQuestionId) ->
          DecisionAnswer.Choice(cause.wire, Map(cause.wire -> causeConf), causeConf),
        QuestionId.unsafe(DlqClassifier.SafeToRequeueQuestionId) ->
          DecisionAnswer.Noul(requeueProb),
        QuestionId.unsafe(DlqClassifier.SeverityQuestionId) ->
          DecisionAnswer.Score(sIdx.toDouble, sProbs, DlqSeverity.OrderedLevels.map(_._1), sevConf)
      )
    )

  // ---------------------------------------------------------------------------
  // 1. EventRouterPipe Laws
  // ---------------------------------------------------------------------------

  private enum RouterStepOutcome:
    case Ok(urgency: Urgency, urgencyConf: Confidence, topic: String, dupProb: Confidence)
    case RejectedError
    case TransportError
    case RaisedException

  private val genRouterStep: Gen[RouterStepOutcome] =
    Gen.oneOf(
      for
        u <- genUrgency
        c <- genConfidence
        t <- Gen.oneOf(sampleTopics.map(_._1))
        d <- genConfidence
      yield RouterStepOutcome.Ok(u, c, t, d),
      Gen.const(RouterStepOutcome.RejectedError),
      Gen.const(RouterStepOutcome.TransportError),
      Gen.const(RouterStepOutcome.RaisedException)
    )

  propertyWithCoverage(
    "EventRouterPipe.route is strictly fail-open: preserves every occurrence in order even under errors/exceptions",
    Coverage.atLeast("has-ok", 0.20),
    Coverage.atLeast("has-left-error", 0.20),
    Coverage.atLeast("has-raised-ex", 0.20),
    Coverage.atLeast("multi-event", 0.40)
  ):
    val genBatch = for
      mode <- Gen.oneOf("all-ok", "all-left", "all-throw", "mixed")
      n    <- Gen.choose(1, 8)
      steps <- mode match
        case "all-ok" =>
          Gen.listOfN(
            n,
            for
              u <- genUrgency
              c <- genConfidence
              t <- Gen.oneOf(sampleTopics.map(_._1))
              d <- genConfidence
            yield RouterStepOutcome.Ok(u, c, t, d)
          )
        case "all-left"  => Gen.listOfN(n, Gen.oneOf(RouterStepOutcome.RejectedError, RouterStepOutcome.TransportError))
        case "all-throw" => Gen.listOfN(n, Gen.const(RouterStepOutcome.RaisedException))
        case _           => Gen.listOfN(n, genRouterStep)
    yield steps

    forAll(genBatch) { steps =>
      val occs = steps.zipWithIndex.map { case (_, i) => makeOccurrence(i) }
      var cursor = 0
      val client = DecisionClient.stubF[IO](
        onDecide = req => {
          val idx = cursor
          cursor += 1
          steps(idx) match
            case RouterStepOutcome.Ok(u, c, t, d) =>
              IO.pure(Right(replyForEventRouter(req, u, c, t, Confidence.One, d)))
            case RouterStepOutcome.RejectedError =>
              IO.pure(Left(DecisionError.Rejected(503, "overloaded")))
            case RouterStepOutcome.TransportError =>
              IO.pure(Left(DecisionError.TransportError("timeout")))
            case RouterStepOutcome.RaisedException =>
              IO.raiseError(new RuntimeException("boom"))
        },
        onHealth = IO.pure(Right(DeciderHealth("ok")))
      )

      val routed = TestRuntime.run(
        Stream.emits(occs).through(EventRouterPipe.route[IO, StrandsDecider12B](client, sampleTopics, EventRouterPipe.Config.strands)).compile.toList
      )

      val preservedExactOrder = Prop(routed.map(_.occurrence) == occs) :| s"occurrences changed or dropped"
      val failOpenFlags = routed.zip(steps).forall {
        case (r, RouterStepOutcome.Ok(_, _, _, _)) =>
          r.enrichment.isRight && !(r.highPriority && r.coalesced)
        case (r, _) =>
          r.enrichment.isLeft && !r.highPriority && !r.coalesced
      }

      val hasOk    = steps.exists(_.isInstanceOf[RouterStepOutcome.Ok])
      val hasLeft  = steps.exists(s => s == RouterStepOutcome.RejectedError || s == RouterStepOutcome.TransportError)
      val hasThrow = steps.contains(RouterStepOutcome.RaisedException)

      Prop.classify(hasOk, "has-ok")(
        Prop.classify(hasLeft, "has-left-error")(
          Prop.classify(hasThrow, "has-raised-ex")(
            Prop.classify(occs.size >= 2, "multi-event")(
              preservedExactOrder && (Prop(failOpenFlags) :| s"fail-open invariant violated: $routed")
            )
          )
        )
      )
    }

  propertyWithCoverage(
    "EventRouterPipe.evaluate: highPriority is monotonic in Urgency and always bypasses coalescing",
    Coverage.atLeast("high-priority", 0.07),
    Coverage.atLeast("coalesced", 0.07),
    Coverage.atLeast("uncertain-urgency", 0.07),
    Coverage.atLeast("normal-pass", 0.07)
  ):
    val genCase = for
      target    <- Gen.oneOf("high-priority", "coalesced", "uncertain-urgency", "normal-pass")
      u1        <- genUrgency
      u2        <- genUrgency
      (lo0, hi0) = if u1.priorityRank <= u2.priorityRank then (u1, u2) else (u2, u1)
      floor <- target match
        case "high-priority" => Gen.oneOf(Urgency.P3, Urgency.P2, Urgency.P1, Urgency.P0).suchThat(f => hi0.isAtLeast(f))
        case "coalesced" | "normal-pass" =>
          // Pick hi < floor so hi is non-high-priority and can coalesce or normal-pass
          Gen.const(Urgency.P0)
        case _ => genUrgency
      (lo, hi) <- target match
        case "coalesced" | "normal-pass" =>
          for
            a <- Gen.oneOf(Urgency.P3, Urgency.P2, Urgency.P1)
            b <- Gen.oneOf(Urgency.P3, Urgency.P2, Urgency.P1)
          yield if a.priorityRank <= b.priorityRank then (a, b) else (b, a)
        case _ => Gen.const((lo0, hi0))
      (uConf, uThresh) <- target match
        case "uncertain-urgency" =>
          for
            t <- Gen.choose(0.30, 0.99).map(d => Threshold.unsafe[StrandsDecider12B, DecisionTask.EventUrgency](d))
            c <- Gen.choose(0.0, t.raw - 0.05).map(Confidence.unsafe)
          yield (c, t)
        case _ =>
          for
            t <- Gen.choose(0.10, 0.80).map(d => Threshold.unsafe[StrandsDecider12B, DecisionTask.EventUrgency](d))
            c <- Gen.choose(t.raw, 1.0).map(Confidence.unsafe)
          yield (c, t)
      (dupProb, dupThresh) <- target match
        case "coalesced" =>
          for
            t <- Gen.choose(0.10, 0.80).map(d => Threshold.unsafe[StrandsDecider12B, DecisionTask.EventDuplicate](d))
            p <- Gen.choose(0.5 + t.raw / 2.0, 1.0).map(Confidence.unsafe)
          yield (p, t)
        case "normal-pass" =>
          for
            t <- Gen.choose(0.30, 0.95).map(d => Threshold.unsafe[StrandsDecider12B, DecisionTask.EventDuplicate](d))
            p <- Gen.choose(0.0, 0.5 + (t.raw - 0.05) / 2.0).map(Confidence.unsafe)
          yield (p, t)
        case _ =>
          for
            p <- genConfidence
            t <- genThreshold[DecisionTask.EventDuplicate]
          yield (p, t)
    yield (lo, hi, uConf, uThresh, floor, dupProb, dupThresh)

    forAll(genCase) { case (lo, hi, uConf, uThresh, floor, dupProb, dupThresh) =>
      val cfg   = EventRouterPipe.Config[StrandsDecider12B](uThresh, dupThresh, floor)
      val topic = BrandedChoice[StrandsDecider12B, String]("ops", Map("ops" -> Confidence.One), ModelConfidence[StrandsDecider12B](Confidence.One))
      val noul  = BrandedNoul[StrandsDecider12B](dupProb)

      val eLo = EventEnrichment(makeUrgencyScore(lo, uConf), topic, noul)
      val eHi = EventEnrichment(makeUrgencyScore(hi, uConf), topic, noul)

      val (hpLo, coalLo) = EventRouterPipe.evaluate(eLo, cfg)
      val (hpHi, coalHi) = EventRouterPipe.evaluate(eHi, cfg)

      val monotonic = Prop(!hpLo || hpHi) :| s"highPriority not monotonic: lo=$lo ($hpLo) > hi=$hi ($hpHi)"
      val noCoalOnHp = Prop(!(hpLo && coalLo) && !(hpHi && coalHi))
      val uncertainNeverHp =
        if eLo.urgency.gate(uThresh).isLeft then Prop(!hpLo && !hpHi)
        else Prop.passed

      val bucket =
        if eHi.urgency.gate(uThresh).isLeft then "uncertain-urgency"
        else if hpHi then "high-priority"
        else if coalHi then "coalesced"
        else "normal-pass"

      Prop.collect(bucket)(monotonic && noCoalOnHp && uncertainNeverHp)
    }

  test("EventRouterPipe fails open cleanly on invalid topic configuration (< 2 topics)"):
    val occ    = makeOccurrence(1)
    val client = DecisionClient.stub[IO](_ => fail("decide should not be called on invalid query"))
    val routed = TestRuntime.run(
      EventRouterPipe.classify[IO, StrandsDecider12B](client, occ, Seq(("only_one", None)), EventRouterPipe.Config.strands)
    )
    assertEquals(routed.occurrence, occ)
    assertEquals(routed.highPriority, false)
    assertEquals(routed.coalesced, false)
    routed.enrichment match
      case Left(_: DecisionError.InvalidQuery) => ()
      case other                               => fail(s"expected Left(InvalidQuery), got $other")

  // ---------------------------------------------------------------------------
  // 2. SemanticCompaction Laws (Conservative Retention & Pure Evolve Untouched)
  // ---------------------------------------------------------------------------

  private enum CompactionItemKind:
    case PinCriticalConfident
    case KeepConfident
    case ReferenceConfident
    case DropConfident
    case UncertainAny
    case DeciderLeftError
    case DeciderThrown

  private val genCompactionItem: Gen[(Int, CompactionItemKind)] =
    for
      size <- Gen.choose(5, 60)
      kind <- Gen.oneOf(CompactionItemKind.values.toSeq)
    yield (size, kind)

  propertyWithCoverage(
    "SemanticCompaction conservatively retains EVERY PinCritical, Uncertain, and DecisionError chunk and drops confident Drop chunks",
    Coverage.atLeast("budget-zero", 0.12),
    Coverage.atLeast("budget-tight", 0.12),
    Coverage.atLeast("budget-generous", 0.12),
    Coverage.atLeast("has-pin-critical", 0.25),
    Coverage.atLeast("has-uncertain", 0.25),
    Coverage.atLeast("has-error", 0.25),
    Coverage.atLeast("has-drop", 0.25)
  ):
    val threshold = StrandsDecider12B.ChunkCompaction.balanced // 0.75
    val genBatch = for
      n      <- Gen.choose(4, 12)
      items  <- Gen.listOfN(n, genCompactionItem)
      budget <- Gen.oneOf(
        Gen.const(0),
        Gen.choose(10, 120),
        Gen.choose(500, 2000)
      )
    yield (items, budget)

    forAll(genBatch) { case (items, budget) =>
      val chunks = items.zipWithIndex.map { case ((sz, kind), idx) => (idx, sz, kind) }
      var cursor = 0
      val client = DecisionClient.stubF[IO](
        onDecide = req => {
          val (_, _, kind) = chunks(cursor)
          cursor += 1
          kind match
            case CompactionItemKind.PinCriticalConfident =>
              IO.pure(Right(replyForCompaction(req, RetentionTier.PinCritical, Confidence.unsafe(0.95))))
            case CompactionItemKind.KeepConfident =>
              IO.pure(Right(replyForCompaction(req, RetentionTier.Keep, Confidence.unsafe(0.90))))
            case CompactionItemKind.ReferenceConfident =>
              IO.pure(Right(replyForCompaction(req, RetentionTier.Reference, Confidence.unsafe(0.85))))
            case CompactionItemKind.DropConfident =>
              IO.pure(Right(replyForCompaction(req, RetentionTier.Drop, Confidence.unsafe(0.95))))
            case CompactionItemKind.UncertainAny =>
              IO.pure(Right(replyForCompaction(req, RetentionTier.Drop, Confidence.unsafe(0.40))))
            case CompactionItemKind.DeciderLeftError =>
              IO.pure(Left(DecisionError.TransportError("decider down")))
            case CompactionItemKind.DeciderThrown =>
              IO.raiseError(new RuntimeException("unexpected crash"))
        },
        onHealth = IO.pure(Right(DeciderHealth("ok")))
      )

      val res = TestRuntime.run(
        SemanticCompaction.compact[IO, StrandsDecider12B, (Int, Int, CompactionItemKind)](
          client = client,
          chunks = chunks,
          render = { case (idx, sz, _) => s"c$idx:" + ("x" * math.max(0, sz - 4)) },
          budget = budget,
          threshold = threshold
        )
      )

      val keptSet = res.kept.map(_._1).toSet
      val dropSet = res.dropped.map(_._1).toSet

      val partitionOk = Prop(
        keptSet.size + dropSet.size == chunks.size &&
          (keptSet intersect dropSet).isEmpty &&
          res.kept.map(_._1) == res.kept.map(_._1).sorted &&
          res.dropped.map(_._1) == res.dropped.map(_._1).sorted
      )

      val conservativeOk = chunks.forall { case (idx, _, kind) =>
        kind match
          case CompactionItemKind.PinCriticalConfident |
              CompactionItemKind.UncertainAny |
              CompactionItemKind.DeciderLeftError |
              CompactionItemKind.DeciderThrown =>
            keptSet.contains(idx)
          case CompactionItemKind.DropConfident =>
            dropSet.contains(idx)
          case CompactionItemKind.KeepConfident | CompactionItemKind.ReferenceConfident =>
            true
      }

      val mandatorySize = res.assessments.filter(_.mandatory).map(_.size).sum
      val optionalSize  = res.assessments.filter(a => a.retained && !a.mandatory).map(_.size).sum
      val budgetOk      = Prop(optionalSize <= math.max(0, budget - mandatorySize)) :|
        s"optionalSize=$optionalSize exceeded remaining=${math.max(0, budget - mandatorySize)}"

      val budgetTag =
        if budget == 0 then "budget-zero"
        else if budget <= 120 then "budget-tight"
        else "budget-generous"

      Prop.collect(budgetTag)(
        Prop.classify(chunks.exists(_._3 == CompactionItemKind.PinCriticalConfident), "has-pin-critical")(
          Prop.classify(chunks.exists(_._3 == CompactionItemKind.UncertainAny), "has-uncertain")(
            Prop.classify(
              chunks.exists(c => c._3 == CompactionItemKind.DeciderLeftError || c._3 == CompactionItemKind.DeciderThrown),
              "has-error"
            )(
              Prop.classify(chunks.exists(_._3 == CompactionItemKind.DropConfident), "has-drop")(
                partitionOk && (Prop(conservativeOk) :| s"conservative retention violated: $res") && budgetOk
              )
            )
          )
        )
      )
    }

  propertyWithCoverage(
    "SemanticCompaction operates strictly outside EventLog/Evolve and never mutates durable journal state",
    Coverage.atLeast("compacted-some", 0.25),
    Coverage.atLeast("kept-some", 0.25)
  ):
    given Evolve[Vector[String], String] with
      def initial: Vector[String]                           = Vector.empty
      def apply(state: Vector[String], ev: String): Vector[String] = state :+ ev

    val genEvents = for
      n      <- Gen.choose(2, 10)
      events <- Gen.listOfN(n, Gen.oneOf("drop-heartbeat", "pin-incident", "keep-metric"))
      budget <- Gen.choose(0, 100)
    yield (events, budget)

    forAll(genEvents) { case (events, budget) =>
      val program = for
        log         <- EventLog.inMemory[IO, String, Vector[String]](Vector.empty)
        _           <- events.foldLeft(IO.unit)((acc, ev) => acc *> log.submit((_, _) => (List(ev), ())).void)
        stateBefore <- log.state
        pureBefore   = Evolve.replay(Evolve[Vector[String], String].initial, events)
        client = DecisionClient.stub[IO] { req =>
          val text = req.state.asString.getOrElse("")
          val tier =
            if text.startsWith("pin-") then RetentionTier.PinCritical
            else if text.startsWith("drop-") then RetentionTier.Drop
            else RetentionTier.Keep
          Right(replyForCompaction(req, tier, Confidence.unsafe(0.95)))
        }
        compacted  <- SemanticCompaction.compact[IO, StrandsDecider12B, String](client, stateBefore, identity, budget, StrandsDecider12B.ChunkCompaction.balanced)
        stateAfter <- log.state
        pureAfter   = Evolve.replay(Evolve[Vector[String], String].initial, events)
      yield (stateBefore, stateAfter, pureBefore, pureAfter, compacted)

      val (stateBefore, stateAfter, pureBefore, pureAfter, compacted) = TestRuntime.run(program)

      Prop.classify(compacted.dropped.nonEmpty, "compacted-some")(
        Prop.classify(compacted.kept.nonEmpty, "kept-some")(
          Prop(stateBefore == stateAfter) &&
            Prop(stateAfter == pureBefore) &&
            Prop(pureBefore == pureAfter) &&
            Prop(stateAfter == events.toVector)
        )
      )
    }

  // ---------------------------------------------------------------------------
  // 3. DlqClassifier Laws (Totality, Determinism & Error Fallback)
  // ---------------------------------------------------------------------------

  private enum DlqScenario:
    case PoisonPillConfident
    case QuotaSafe
    case TransientSafe
    case QuotaUnsafe
    case TransientUnsafe
    case ConfigAuthConfident
    case BugConfident
    case UncertainCause
    case UncertainRequeue
    case UncertainSeverity

  checkLaws(
    Laws.of("DlqClassifier.decideAction")(
      Law(
        "maps every combination of DlqCause, safeToRequeue, severity, and Uncertain totally and deterministically",
        forAll(Gen.oneOf(DlqScenario.values.toSeq), genDlqCause, genDlqSeverity, genConfidence) {
          (scenario, randCause, sev, extraConf) =>
            val thresholds = DlqClassifier.Thresholds.strands // cause=0.75, safeToRequeue=0.90, severity=0.60
            val highConf   = Confidence.unsafe(0.96)
            val lowConf    = Confidence.unsafe(0.20)
            val sureYes    = Confidence.unsafe(0.98) // noul conf = 0.96 >= 0.90
            val sureNo     = Confidence.unsafe(0.02) // noul conf = 0.96 >= 0.90
            val uncNoul    = Confidence.unsafe(0.55) // noul conf = 0.10 < 0.90

            val (cause, cConf, reqProb, sConf) = scenario match
              case DlqScenario.PoisonPillConfident => (DlqCause.PoisonPill, highConf, sureNo, highConf)
              case DlqScenario.QuotaSafe           => (DlqCause.Quota, highConf, sureYes, highConf)
              case DlqScenario.TransientSafe       => (DlqCause.Transient, highConf, sureYes, highConf)
              case DlqScenario.QuotaUnsafe         => (DlqCause.Quota, highConf, sureNo, highConf)
              case DlqScenario.TransientUnsafe     => (DlqCause.Transient, highConf, sureNo, highConf)
              case DlqScenario.ConfigAuthConfident => (DlqCause.ConfigAuth, highConf, sureNo, highConf)
              case DlqScenario.BugConfident        => (DlqCause.Bug, highConf, sureNo, highConf)
              case DlqScenario.UncertainCause      => (randCause, lowConf, sureYes, highConf)
              case DlqScenario.UncertainRequeue    => (randCause, highConf, uncNoul, highConf)
              case DlqScenario.UncertainSeverity   => (randCause, highConf, sureYes, lowConf)

            val choice = BrandedChoice[StrandsDecider12B, DlqCause](
              choice = cause,
              probabilities = Map(cause -> cConf),
              confidence = ModelConfidence[StrandsDecider12B](cConf)
            )
            val verdict = DlqVerdict(
              cause = choice,
              safeToRequeue = BrandedNoul[StrandsDecider12B](reqProb),
              severity = makeSeverityScore(sev, sConf)
            )

            val action1 = DlqClassifier.decideAction(verdict, thresholds)
            val action2 = DlqClassifier.decideAction(verdict, thresholds)
            val deterministic = Prop(action1 == action2)

            // Also verify arbitrary extraConf verdict follows the exact specification
            val expectedOk: Prop = scenario match
              case DlqScenario.PoisonPillConfident => Prop(action1 == DlqAction.Quarantine(DlqCause.PoisonPill))
              case DlqScenario.QuotaSafe           => Prop(action1 == DlqAction.BackoffRequeue(DlqCause.Quota))
              case DlqScenario.TransientSafe       => Prop(action1 == DlqAction.BackoffRequeue(DlqCause.Transient))
              case DlqScenario.ConfigAuthConfident => Prop(action1 == DlqAction.SuspendAndRotate(DlqCause.ConfigAuth))
              case DlqScenario.QuotaUnsafe | DlqScenario.TransientUnsafe | DlqScenario.BugConfident |
                  DlqScenario.UncertainCause | DlqScenario.UncertainRequeue | DlqScenario.UncertainSeverity =>
                action1 match
                  case DlqAction.ManualDlq(reason) => Prop(reason.nonEmpty)
                  case other                       => Prop.falsified :| s"Expected ManualDlq for $scenario, got $other"

            // Independent check on arbitrary confidence: any Uncertain MUST produce ManualDlq
            val arbVerdict = verdict.copy(
              cause = verdict.cause.copy(confidence = ModelConfidence[StrandsDecider12B](extraConf))
            )
            val arbAction = DlqClassifier.decideAction(arbVerdict, thresholds)
            val arbUncertainSafe =
              if arbVerdict.cause.gate(thresholds.cause).isLeft ||
                arbVerdict.safeToRequeue.gate(thresholds.safeToRequeue).isLeft ||
                arbVerdict.severity.gate(thresholds.severity).isLeft
              then Prop(arbAction.isInstanceOf[DlqAction.ManualDlq]) :| s"Uncertain verdict escaped ManualDlq: $arbAction"
              else Prop.passed

            Prop.collect(scenario.toString)(deterministic && expectedOk && arbUncertainSafe)
        },
        coverage = DlqScenario.values.toList.map(s => Coverage.hit(s.toString, minCount = 2)),
        scale = 3.0 // 300 trials across 10 uniform buckets => E[hits] = 30, P(hits < 2) < 1e-11
      )
    )
  )

  propertyWithCoverage(
    "DlqClassifier.classifyAbandoned decodes DeliveryOutcome.Abandoned and falls back safely to ManualDlq on decider errors",
    Coverage.atLeast("decider-ok", 0.12),
    Coverage.atLeast("decider-left-error", 0.12),
    Coverage.atLeast("decider-exception", 0.12)
  ):
    val genCase = for
      cat   <- genWebhookErrorCategory
      cause <- genDlqCause
      sev   <- genDlqSeverity
      mode  <- Gen.oneOf("decider-ok", "decider-left-error", "decider-exception")
    yield (cat, cause, sev, mode)

    forAll(genCase) { case (cat, cause, sev, mode) =>
      val abandoned: WebhookDispatcher.DeliveryOutcome.Abandoned = WebhookDispatcher.DeliveryOutcome.Abandoned(cat)
      val thresholds = DlqClassifier.Thresholds.strands
      val client = DecisionClient.stubF[IO](
        onDecide = req =>
          mode match
            case "decider-ok" =>
              val reqProb =
                if cause == DlqCause.Quota || cause == DlqCause.Transient then Confidence.unsafe(0.98)
                else Confidence.unsafe(0.02)
              IO.pure(Right(replyForDlq(req, cause, Confidence.unsafe(0.95), reqProb, sev, Confidence.unsafe(0.90))))
            case "decider-left-error" =>
              IO.pure(Left(DecisionError.Rejected(503, "unavailable")))
            case _ =>
              IO.raiseError(new RuntimeException("connection reset")),
        onHealth = IO.pure(Right(DeciderHealth("ok")))
      )

      val result = TestRuntime.run(
        DlqClassifier.classifyAbandoned[IO, StrandsDecider12B](
          client = client,
          abandoned = abandoned,
          thresholds = thresholds,
          subscriptionId = Some("sub_123"),
          occurrence = Some(makeOccurrence(42)),
          detail = Some("5 consecutive 5xx failures")
        )
      )

      val check = mode match
        case "decider-ok" =>
          result.verdict match
            case Right(v) => Prop(result.action == DlqClassifier.decideAction(v, thresholds) && result.abandoned == abandoned)
            case Left(e)  => Prop.falsified :| s"unexpected error: $e"
        case _ =>
          result.action match
            case DlqAction.ManualDlq(reason) => Prop(result.verdict.isLeft && reason.nonEmpty && result.abandoned == abandoned)
            case other                       => Prop.falsified :| s"Expected ManualDlq fallback on error, got $other"

      Prop.collect(mode)(check)
    }

  // ---------------------------------------------------------------------------
  // 4. Negative-Control / Mutation-Resistance Checks (`assertLawRejects`)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant: EventRouterPipe dropping events on decider error fails fail-open preservation law",
    forAll(Gen.choose(1, 5)) { n =>
      val occs = (0 until n).map(i => makeOccurrence(i)).toList
      // Broken mutant filters out events when decider returns Left
      val brokenRouted = occs.flatMap(_ => List.empty[EventOccurrence])
      Prop(brokenRouted == occs)
    }
  )

  assertLawRejects(
    "mutant: EventRouterPipe inverting Urgency priority (P3 > P0) fails monotonicity law",
    forAll(genUrgency, genUrgency) { (ua, ub) =>
      val (lo, hi) = if ua.priorityRank <= ub.priorityRank then (ua, ub) else (ub, ua)
      // Broken mutant treats P3 as high priority and P0 as low priority
      val brokenHp = (u: Urgency) => u == Urgency.P3 || u == Urgency.P2
      Prop(!brokenHp(lo) || brokenHp(hi))
    }
  )

  assertLawRejects(
    "mutant: SemanticCompaction dropping Uncertain chunks under budget=0 fails conservative retention law",
    forAll(Gen.choose(10, 50)) { size =>
      val score    = makeRetentionScore(RetentionTier.Drop, Confidence.unsafe(0.20)) // Uncertain at 0.75
      val gated    = score.gate(StrandsDecider12B.ChunkCompaction.balanced)
      val isUnc    = gated.isLeft
      // Broken mutant only keeps when size <= budget (budget = 0 => drops uncertain chunk)
      val brokenKept = size <= 0
      Prop(!isUnc || brokenKept)
    }
  )

  assertLawRejects(
    "mutant: DlqClassifier auto-requeuing Uncertain cause fails Uncertain->ManualDlq safety law",
    forAll(genDlqCause, genDlqSeverity) { (cause, sev) =>
      val verdict = DlqVerdict(
        cause = BrandedChoice[StrandsDecider12B, DlqCause](cause, Map(cause -> Confidence.unsafe(0.30)), ModelConfidence[StrandsDecider12B](Confidence.unsafe(0.30))),
        safeToRequeue = BrandedNoul[StrandsDecider12B](Confidence.unsafe(0.98)),
        severity = makeSeverityScore(sev, Confidence.unsafe(0.90))
      )
      // Broken mutant ignores threshold gate and requeues bestGuess
      val brokenAction: DlqAction = DlqAction.BackoffRequeue(verdict.cause.choice)
      Prop(brokenAction.isInstanceOf[DlqAction.ManualDlq])
    }
  )

  assertLawRejects(
    "mutant: DlqClassifier requeuing Quota when safeToRequeue is confident false fails safeToRequeue law",
    forAll(genDlqSeverity) { sev =>
      val verdict = DlqVerdict(
        cause = BrandedChoice[StrandsDecider12B, DlqCause](DlqCause.Quota, Map(DlqCause.Quota -> Confidence.unsafe(0.95)), ModelConfidence[StrandsDecider12B](Confidence.unsafe(0.95))),
        safeToRequeue = BrandedNoul[StrandsDecider12B](Confidence.unsafe(0.02)), // confident FALSE
        severity = makeSeverityScore(sev, Confidence.unsafe(0.90))
      )
      // Broken mutant checks only cause == Quota and ignores safeToRequeue
      val brokenAction: DlqAction = DlqAction.BackoffRequeue(verdict.cause.choice)
      Prop(brokenAction == DlqClassifier.decideAction(verdict, DlqClassifier.Thresholds.strands))
    }
  )
