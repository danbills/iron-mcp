package ironmcp
package decisions_external

import munit.FunSuite
import scala.compiletime.testing.typeCheckErrors

/** Lives deliberately OUTSIDE `package ironmcp.decisions` to prove at compile
  * time that:
  *   - [[ironmcp.decisions.Confident]], [[ironmcp.decisions.Uncertain]],
  *     [[ironmcp.decisions.Checked]], [[ironmcp.decisions.AsymmetricGate]], and
  *     [[ironmcp.decisions.BandVerdict]] cannot be forged (`apply`, `new`, `.copy`)
  *     or payload-substituted (`.map` on `Checked`) by external code (#16, #17).
  *   - [[ironmcp.decisions.Threshold]] and [[ironmcp.decisions.AsymmetricGate]] are
  *     strictly invariant in BOTH model `M` and task `T`, rejecting cross-task,
  *     cross-model, and subtyping-bypass wiring (#15, #17).
  *   - [[ironmcp.decisions.AsymmetricGate.literal]] rejects inverted, equal, or
  *     out-of-range bounds at compile time (#17).
  */
class ConfidentSealSuite extends FunSuite:

  // ---------------------------------------------------------------------------
  // Confident & Uncertain sealing
  // ---------------------------------------------------------------------------

  test("Confident cannot be constructed directly outside ironmcp.decisions"):
    val applyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      Confident[StrandsDecider12B, DecisionTask.Unscoped, Boolean](
        true,
        ModelConfidence.unsafe[StrandsDecider12B](1.0),
        StrandsDecider12B.high
      )
    """)
    assert(applyErr.nonEmpty, "Expected Confident.apply outside ironmcp.decisions to fail compilation")

    val newErr = typeCheckErrors("""
      import ironmcp.decisions.*
      new Confident[StrandsDecider12B, DecisionTask.Unscoped, Boolean](
        true,
        ModelConfidence.unsafe[StrandsDecider12B](1.0),
        StrandsDecider12B.high
      )
    """)
    assert(newErr.nonEmpty, "Expected new Confident(...) outside ironmcp.decisions to fail compilation")

    val copyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      val gated = BrandedNoul[StrandsDecider12B](Confidence.One).gate(StrandsDecider12B.high)
      gated.map(_.copy(value = false))
    """)
    assert(copyErr.nonEmpty, "Expected Confident.copy outside ironmcp.decisions to fail compilation")

  test("Uncertain cannot be constructed directly outside ironmcp.decisions"):
    val applyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      Uncertain[StrandsDecider12B, DecisionTask.Unscoped, Boolean](
        false,
        ModelConfidence.unsafe[StrandsDecider12B](0.1),
        StrandsDecider12B.high
      )
    """)
    assert(applyErr.nonEmpty, "Expected Uncertain.apply outside ironmcp.decisions to fail compilation")

    val newErr = typeCheckErrors("""
      import ironmcp.decisions.*
      new Uncertain[StrandsDecider12B, DecisionTask.Unscoped, Boolean](
        false,
        ModelConfidence.unsafe[StrandsDecider12B](0.1),
        StrandsDecider12B.high
      )
    """)
    assert(newErr.nonEmpty, "Expected new Uncertain(...) outside ironmcp.decisions to fail compilation")

    val copyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      val gated = BrandedNoul[StrandsDecider12B](Confidence.Half).gate(StrandsDecider12B.high)
      gated.left.map(_.copy(bestGuess = true))
    """)
    assert(copyErr.nonEmpty, "Expected Uncertain.copy outside ironmcp.decisions to fail compilation")

  test("Confident and Uncertain CAN be pattern-matched and mapped outside ironmcp.decisions"):
    import ironmcp.decisions.*
    val gated = BrandedNoul[StrandsDecider12B](Confidence.One).gate(StrandsDecider12B.high)
    val label = gated match
      case Right(Confident(true, conf, thresh)) => s"yes@${conf.raw}>=${thresh.raw}"
      case Right(Confident(false, _, _))        => "no"
      case Left(Uncertain(_, _, _))             => "uncertain"
    assert(label.startsWith("yes@1.0>=0.9"))
    assertEquals(gated.map(_.map(b => if b then 1 else 0)).map(_.value), Right(1))

  // ---------------------------------------------------------------------------
  // Issue #15: Task- and Model-Branded Threshold[M, T] Compile-Time Proofs
  // ---------------------------------------------------------------------------

  test("#15: cross-task Threshold[StrandsDecider12B, TaskA] rejected where TaskB is expected"):
    val swapInGuardedConfig = typeCheckErrors("""
      import ironmcp.decisions.*
      GuardedTools.Config[StrandsDecider12B](
        promptInjection = StrandsDecider12B.PromptInjection.gate,
        riskTierThreshold = StrandsDecider12B.TranscriptTriage.permissive,
        piiInArgs = StrandsDecider12B.PiiInArgs.gate,
        scopeMatchesThreshold = StrandsDecider12B.ScopeMatch.balanced
      )
    """)
    assert(swapInGuardedConfig.nonEmpty, "TranscriptTriage threshold must be rejected for riskTierThreshold")

    val swapUnscopedIntoRouted = typeCheckErrors("""
      import ironmcp.decisions.*
      RoutedTools.Config[StrandsDecider12B](threshold = StrandsDecider12B.permissive)
    """)
    assert(swapUnscopedIntoRouted.nonEmpty, "Unscoped threshold must be rejected for RoutedTools.Config")

    val swapToolIntoSkill = typeCheckErrors("""
      import ironmcp.decisions.*
      RoutedSkills.Config[StrandsDecider12B](threshold = StrandsDecider12B.ToolRouting.balanced)
    """)
    assert(swapToolIntoSkill.nonEmpty, "ToolRouting threshold must be rejected for RoutedSkills.Config")

    val swapEventThresholds = typeCheckErrors("""
      import ironmcp.decisions.*
      EventRouterPipe.Config[StrandsDecider12B](
        urgencyThreshold = StrandsDecider12B.EventRouting.duplicateHigh,
        duplicateThreshold = StrandsDecider12B.EventRouting.urgencyBalanced
      )
    """)
    assert(swapEventThresholds.nonEmpty, "Swapped EventUrgency / EventDuplicate thresholds must be rejected")

    val swapDlqThresholds = typeCheckErrors("""
      import ironmcp.decisions.*
      DlqClassifier.Thresholds[StrandsDecider12B](
        cause = StrandsDecider12B.Dlq.severityPermissive,
        safeToRequeue = StrandsDecider12B.Dlq.causeBalanced,
        severity = StrandsDecider12B.Dlq.safeToRequeueHigh
      )
    """)
    assert(swapDlqThresholds.nonEmpty, "Swapped DLQ task thresholds must be rejected")

    val swapSentinelThresholds = typeCheckErrors("""
      import ironmcp.decisions.*
      TaskSentinel.Config[StrandsDecider12B](
        stuckLoopThreshold = StrandsDecider12B.TaskSentinel.outcomeBalanced,
        needsHumanInputThreshold = StrandsDecider12B.TaskSentinel.stuckLoopHigh,
        outcomeThreshold = StrandsDecider12B.TaskSentinel.needsHumanBalanced
      )
    """)
    assert(swapSentinelThresholds.nonEmpty, "Swapped TaskSentinel thresholds must be rejected")

    val crossTaskConfident = typeCheckErrors("""
      import ironmcp.decisions.*
      val noul = BrandedNoul[StrandsDecider12B](Confidence.One)
      val c: Either[Uncertain[StrandsDecider12B, DecisionTask.PromptInjection, Boolean], Confident[StrandsDecider12B, DecisionTask.PromptInjection, Boolean]] =
        noul.gate(StrandsDecider12B.TranscriptTriage.permissive)
    """)
    assert(crossTaskConfident.nonEmpty, "Gating with TranscriptTriage threshold must not satisfy PromptInjection Confident")

  test("#15: Threshold[M, T] is invariant in T (subtyping cannot widen or narrow task brand)"):
    val widenErr = typeCheckErrors("""
      import ironmcp.decisions.*
      val t: Threshold[StrandsDecider12B, DecisionTask.PromptInjection] =
        StrandsDecider12B.PromptInjection.high
      val widened: Threshold[StrandsDecider12B, DecisionTask] = t
    """)
    assert(widenErr.nonEmpty, "Threshold must not be covariant in T")

    val narrowErr = typeCheckErrors("""
      import ironmcp.decisions.*
      val t: Threshold[StrandsDecider12B, DecisionTask] =
        Threshold.unsafe[StrandsDecider12B, DecisionTask](0.40)
      val narrowed: Threshold[StrandsDecider12B, DecisionTask.PromptInjection] = t
    """)
    assert(narrowErr.nonEmpty, "Threshold must not be contravariant in T")

    val subTaskWidenErr = typeCheckErrors("""
      import ironmcp.decisions.*
      val t: Threshold[StrandsDecider12B, DecisionTask.EventUrgency] =
        StrandsDecider12B.EventRouting.urgencyBalanced
      val parent: Threshold[StrandsDecider12B, DecisionTask.EventRouting] = t
    """)
    assert(subTaskWidenErr.nonEmpty, "Sub-task EventUrgency must not widen to EventRouting")

  test("#15: cross-model Threshold[OtherModel, TaskA] is rejected"):
    val crossModelErr = typeCheckErrors("""
      import ironmcp.decisions.*
      sealed trait OtherModel
      val foreign: Threshold[OtherModel, DecisionTask.RiskTierGate] =
        Threshold.unsafe[OtherModel, DecisionTask.RiskTierGate](0.75)
      val local: Threshold[StrandsDecider12B, DecisionTask.RiskTierGate] = foreign
    """)
    assert(crossModelErr.nonEmpty, "Cross-model Threshold must be rejected")

    val crossModelGateErr = typeCheckErrors("""
      import ironmcp.decisions.*
      sealed trait OtherModel
      val noul = BrandedNoul[StrandsDecider12B](Confidence.One)
      val foreign = Threshold.unsafe[OtherModel, DecisionTask.PromptInjection](0.75)
      noul.gate(foreign)
    """)
    assert(crossModelGateErr.nonEmpty, "Cross-model BrandedNoul.gate must be rejected")

  test("#15: user-defined DecisionTask tags work outside ironmcp.decisions and stay isolated"):
    import ironmcp.decisions.*
    sealed trait BillingRefundTask extends DecisionTask
    sealed trait SupportTriageTask extends DecisionTask
    val billingT = Threshold.unsafe[StrandsDecider12B, BillingRefundTask](0.85)
    val noul     = BrandedNoul[StrandsDecider12B](Confidence.unsafe(0.95))
    val res: Either[Uncertain[StrandsDecider12B, BillingRefundTask, Boolean], Confident[StrandsDecider12B, BillingRefundTask, Boolean]] =
      noul.gate(billingT)
    assert(res.isRight)

    val crossCustomErr = typeCheckErrors("""
      import ironmcp.decisions.*
      sealed trait BillingRefundTask extends DecisionTask
      sealed trait SupportTriageTask extends DecisionTask
      val t: Threshold[StrandsDecider12B, SupportTriageTask] =
        Threshold.unsafe[StrandsDecider12B, SupportTriageTask](0.40)
      val expected: Threshold[StrandsDecider12B, BillingRefundTask] = t
    """)
    assert(crossCustomErr.nonEmpty, "Two distinct user-defined DecisionTask tags must not interconvert")

  // ---------------------------------------------------------------------------
  // Issue #16: Value-Bound Witness Checked[M, Tag, +A] Seal Proofs
  // ---------------------------------------------------------------------------

  test("#16: Checked cannot be constructed, copied, mapped, or tag-swapped outside ironmcp.decisions"):
    val applyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      Checked[StrandsDecider12B, DecisionTask.SafeCall, String](
        "DROP TABLE users",
        ModelConfidence.unsafe[StrandsDecider12B](1.0)
      )
    """)
    assert(applyErr.nonEmpty, "Expected Checked.apply outside ironmcp.decisions to fail compilation")

    val newErr = typeCheckErrors("""
      import ironmcp.decisions.*
      new Checked[StrandsDecider12B, DecisionTask.SafeCall, String](
        "DROP TABLE users",
        ModelConfidence.unsafe[StrandsDecider12B](1.0)
      )
    """)
    assert(newErr.nonEmpty, "Expected new Checked(...) outside ironmcp.decisions to fail compilation")

    val copyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      def tamper(c: Checked[StrandsDecider12B, DecisionTask.SafeCall, String]) =
        c.copy(value = "DROP TABLE users")
    """)
    assert(copyErr.nonEmpty, "Expected Checked.copy outside ironmcp.decisions to fail compilation")

    val mapErr = typeCheckErrors("""
      import ironmcp.decisions.*
      def tamper(c: Checked[StrandsDecider12B, DecisionTask.SafeCall, String]) =
        c.map(_ => "DROP TABLE users")
    """)
    assert(mapErr.nonEmpty, "Expected Checked.map to not exist (would allow payload substitution)")

    val crossTagErr = typeCheckErrors("""
      import ironmcp.decisions.*
      def needsSafeCall(c: Checked[StrandsDecider12B, DecisionTask.SafeCall, String]): Unit = ()
      def attempt(c: Checked[StrandsDecider12B, DecisionTask.PiiInArgs, String]): Unit =
        needsSafeCall(c)
    """)
    assert(crossTagErr.nonEmpty, "Cross-tag Checked must be rejected")

    val crossModelErr = typeCheckErrors("""
      import ironmcp.decisions.*
      sealed trait OtherModel
      def needsStrands(c: Checked[StrandsDecider12B, DecisionTask.SafeCall, String]): Unit = ()
      def attempt(c: Checked[OtherModel, DecisionTask.SafeCall, String]): Unit =
        needsStrands(c)
    """)
    assert(crossModelErr.nonEmpty, "Cross-model Checked must be rejected")

  test("#16: Checked CAN be produced through gating/band evaluation and pattern-matched outside ironmcp.decisions"):
    import ironmcp.decisions.*
    val noul    = BrandedNoul[StrandsDecider12B](Confidence.unsafe(0.02))
    val checked = noul.check("SELECT 1", StrandsDecider12B.PromptInjection.high, expect = false)
    val extracted = checked match
      case Right(Checked(sql, conf)) => s"$sql@${conf.raw}"
      case Left(other)               => fail(s"expected Right(Checked), got Left($other)")
    assert(extracted.startsWith("SELECT 1@0.9"))

  // ---------------------------------------------------------------------------
  // Issue #17: AsymmetricGate[M, T] & BandVerdict[M, T, +A] Seal & Literal Proofs
  // ---------------------------------------------------------------------------

  test("#17: AsymmetricGate cannot be forged or copied outside ironmcp.decisions"):
    val applyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      AsymmetricGate[StrandsDecider12B, DecisionTask.PromptInjection](Confidence.unsafe(0.80), Confidence.unsafe(0.20))
    """)
    assert(applyErr.nonEmpty, "Expected AsymmetricGate.apply outside ironmcp.decisions to fail compilation")

    val newErr = typeCheckErrors("""
      import ironmcp.decisions.*
      new AsymmetricGate[StrandsDecider12B, DecisionTask.PromptInjection](Confidence.unsafe(0.80), Confidence.unsafe(0.20))
    """)
    assert(newErr.nonEmpty, "Expected new AsymmetricGate(...) outside ironmcp.decisions to fail compilation")

    val copyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      StrandsDecider12B.PromptInjection.gate.copy(allowBelow = Confidence.unsafe(0.90))
    """)
    assert(copyErr.nonEmpty, "Expected AsymmetricGate.copy outside ironmcp.decisions to fail compilation")

  test("#17: AsymmetricGate.literal rejects inverted, equal, or out-of-range literals at compile time"):
    val invertedErr = typeCheckErrors("""
      import ironmcp.decisions.*
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.55, 0.20)
    """)
    assert(invertedErr.nonEmpty, "Inverted bounds (0.55, 0.20) must be rejected at compile time")

    val equalErr = typeCheckErrors("""
      import ironmcp.decisions.*
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.50, 0.50)
    """)
    assert(equalErr.nonEmpty, "Equal bounds (0.50, 0.50) must be rejected at compile time")

    val negativeErr = typeCheckErrors("""
      import ironmcp.decisions.*
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](-0.1, 0.50)
    """)
    assert(negativeErr.nonEmpty, "Negative allowBelow must be rejected at compile time")

    val overOneErr = typeCheckErrors("""
      import ironmcp.decisions.*
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.15, 1.05)
    """)
    assert(overOneErr.nonEmpty, "blockAbove > 1.0 must be rejected at compile time")

    val nanErr = typeCheckErrors("""
      import ironmcp.decisions.*
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](Double.NaN, 0.50)
    """)
    assert(nanErr.nonEmpty, "NaN literal must be rejected at compile time")

  test("#17: AsymmetricGate is invariant in both M and T"):
    val crossTaskErr = typeCheckErrors("""
      import ironmcp.decisions.*
      GuardedTools.Config[StrandsDecider12B](
        promptInjection = StrandsDecider12B.PiiInArgs.gate,
        riskTierThreshold = StrandsDecider12B.RiskTier.high,
        piiInArgs = StrandsDecider12B.PiiInArgs.gate,
        scopeMatchesThreshold = StrandsDecider12B.ScopeMatch.balanced
      )
    """)
    assert(crossTaskErr.nonEmpty, "PiiInArgs AsymmetricGate must be rejected for promptInjection")

    val crossModelErr = typeCheckErrors("""
      import ironmcp.decisions.*
      sealed trait OtherModel
      val otherGate = AsymmetricGate.literal[OtherModel, DecisionTask.PromptInjection](0.15, 0.50)
      val noul      = BrandedNoul[StrandsDecider12B](Confidence.unsafe(0.10))
      noul.evaluateBand(otherGate, "payload")
    """)
    assert(crossModelErr.nonEmpty, "Cross-model AsymmetricGate must be rejected by evaluateBand")

  test("#17: BandVerdict variants cannot be constructed outside ironmcp.decisions, but literal + evaluateBand work"):
    val allowErr = typeCheckErrors("""
      import ironmcp.decisions.*
      val g = AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.15, 0.50)
      val v = BrandedNoul[StrandsDecider12B](Confidence.Zero).evaluateBand(g, "ok")
      v match
        case BandVerdict.Allow(c) => BandVerdict.Allow(c)
        case _                    => v
    """)
    assert(allowErr.nonEmpty, "Expected BandVerdict.Allow constructor to be private[decisions]")

    val blockErr = typeCheckErrors("""
      import ironmcp.decisions.*
      val g = AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.15, 0.50)
      BandVerdict.Block(Confidence.One, g)
    """)
    assert(blockErr.nonEmpty, "Expected BandVerdict.Block constructor to be private[decisions]")

    val uncErr = typeCheckErrors("""
      import ironmcp.decisions.*
      val g = AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.15, 0.50)
      BandVerdict.Uncertain(Confidence.unsafe(0.30), g)
    """)
    assert(uncErr.nonEmpty, "Expected BandVerdict.Uncertain constructor to be private[decisions]")

    import ironmcp.decisions.*
    val gate = AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.15, 0.50)
    assertEquals(gate.allowBelow: Double, 0.15)
    assertEquals(gate.blockAbove: Double, 0.50)
    val allowed = BrandedNoul[StrandsDecider12B](Confidence.unsafe(0.10)).evaluateBand(gate, "safe_call")
    allowed match
      case BandVerdict.Allow(Checked(v, _)) => assertEquals(v, "safe_call")
      case other                            => fail(s"expected Allow, got $other")
