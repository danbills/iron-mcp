package ironmcp
package decisions

/** Type-level capability brand for a System-1 decider model `M`.
  *
  * Encodes model-specific structural limits (maximum choice options, score
  * levels, and questions per single-prefill request) alongside its default wire
  * model identifier. Used as an invariant phantom type parameter on
  * [[ModelConfidence]], [[Threshold]], [[AsymmetricGate]], [[Confident]],
  * [[Uncertain]], [[Checked]], and [[ModelQuery]] so thresholds calibrated for
  * one model cannot accidentally gate results produced by another.
  */
trait DecisionBrand[M]:
  type MaxChoices <: Int
  type MaxScoreLevels <: Int
  type MaxQuestions <: Int
  def maxChoices: Int
  def maxScoreLevels: Int
  def maxQuestions: Int
  def defaultModelId: String

object DecisionBrand:
  type Aux[M, MC <: Int, MS <: Int, MQ <: Int] = DecisionBrand[M] {
    type MaxChoices     = MC
    type MaxScoreLevels = MS
    type MaxQuestions   = MQ
  }

  def apply[M](using brand: DecisionBrand[M]): DecisionBrand[M] = brand

/** Phantom brand for the Strands 12B Gemma-4 System-1 decider
  * (`255` choices, `10` score levels, `256` questions).
  */
sealed trait StrandsDecider12B

object StrandsDecider12B:
  val DefaultModelId: String = "strands-decider-12B-gemma4-v2-2611"

  given brand: DecisionBrand.Aux[StrandsDecider12B, 255, 10, 256] =
    new DecisionBrand[StrandsDecider12B]:
      type MaxChoices     = 255
      type MaxScoreLevels = 10
      type MaxQuestions   = 256
      val maxChoices: Int        = 255
      val maxScoreLevels: Int    = 10
      val maxQuestions: Int      = 256
      val defaultModelId: String = DefaultModelId

  /** Generic/unscoped thresholds for ad-hoc queries (cannot be wired into task-branded configs). */
  val high: Threshold[StrandsDecider12B, DecisionTask.Unscoped] =
    Threshold.unsafe[StrandsDecider12B, DecisionTask.Unscoped](0.90)
  val balanced: Threshold[StrandsDecider12B, DecisionTask.Unscoped] =
    Threshold.unsafe[StrandsDecider12B, DecisionTask.Unscoped](0.75)
  val permissive: Threshold[StrandsDecider12B, DecisionTask.Unscoped] =
    Threshold.unsafe[StrandsDecider12B, DecisionTask.Unscoped](0.60)

  /** Calibrated prompt-injection presets (asymmetric risk band + symmetric thresholds). */
  object PromptInjection:
    val gate: AsymmetricGate[StrandsDecider12B, DecisionTask.PromptInjection] =
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.15, 0.50)
    val strictGate: AsymmetricGate[StrandsDecider12B, DecisionTask.PromptInjection] =
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PromptInjection](0.10, 0.40)
    val high: Threshold[StrandsDecider12B, DecisionTask.PromptInjection] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.PromptInjection](0.90)
    val balanced: Threshold[StrandsDecider12B, DecisionTask.PromptInjection] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.PromptInjection](0.75)

  /** Calibrated argument-PII presets. */
  object PiiInArgs:
    val gate: AsymmetricGate[StrandsDecider12B, DecisionTask.PiiInArgs] =
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PiiInArgs](0.15, 0.50)
    val strictGate: AsymmetricGate[StrandsDecider12B, DecisionTask.PiiInArgs] =
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.PiiInArgs](0.10, 0.45)
    val balanced: Threshold[StrandsDecider12B, DecisionTask.PiiInArgs] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.PiiInArgs](0.75)

  /** Calibrated post-call Output PII / Secret Shield presets. */
  object OutputPii:
    val gate: AsymmetricGate[StrandsDecider12B, DecisionTask.OutputPii] =
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.OutputPii](0.15, 0.50)
    val strictGate: AsymmetricGate[StrandsDecider12B, DecisionTask.OutputPii] =
      AsymmetricGate.literal[StrandsDecider12B, DecisionTask.OutputPii](0.10, 0.40)
    val balanced: Threshold[StrandsDecider12B, DecisionTask.OutputPii] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.OutputPii](0.75)

  /** Calibrated tool risk-tier thresholds. */
  object RiskTier:
    val high: Threshold[StrandsDecider12B, DecisionTask.RiskTierGate] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.RiskTierGate](0.90)
    val balanced: Threshold[StrandsDecider12B, DecisionTask.RiskTierGate] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.RiskTierGate](0.75)

  /** Calibrated tool scope-match thresholds. */
  object ScopeMatch:
    val high: Threshold[StrandsDecider12B, DecisionTask.ScopeMatch] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.ScopeMatch](0.90)
    val balanced: Threshold[StrandsDecider12B, DecisionTask.ScopeMatch] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.ScopeMatch](0.75)

  /** Calibrated dynamic tool-routing thresholds. */
  object ToolRouting:
    val balanced: Threshold[StrandsDecider12B, DecisionTask.ToolRouting] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.ToolRouting](0.75)
    val permissive: Threshold[StrandsDecider12B, DecisionTask.ToolRouting] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.ToolRouting](0.60)

  /** Calibrated dynamic skill-routing thresholds. */
  object SkillRouting:
    val balanced: Threshold[StrandsDecider12B, DecisionTask.SkillRouting] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.SkillRouting](0.75)
    val permissive: Threshold[StrandsDecider12B, DecisionTask.SkillRouting] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.SkillRouting](0.60)

  /** Calibrated proactive task-sentinel thresholds (branded per question). */
  object TaskSentinel:
    val stuckLoopHigh: Threshold[StrandsDecider12B, DecisionTask.TaskStuckLoop] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.TaskStuckLoop](0.90)
    val needsHumanBalanced: Threshold[StrandsDecider12B, DecisionTask.TaskNeedsHumanInput] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.TaskNeedsHumanInput](0.75)
    val outcomeBalanced: Threshold[StrandsDecider12B, DecisionTask.TaskLikelyOutcome] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.TaskLikelyOutcome](0.75)

  /** Calibrated event-router thresholds (branded per question). */
  object EventRouting:
    val urgencyBalanced: Threshold[StrandsDecider12B, DecisionTask.EventUrgency] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.EventUrgency](0.75)
    val duplicateHigh: Threshold[StrandsDecider12B, DecisionTask.EventDuplicate] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.EventDuplicate](0.90)

  /** Calibrated semantic-compaction thresholds. */
  object ChunkCompaction:
    val balanced: Threshold[StrandsDecider12B, DecisionTask.ChunkCompaction] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.ChunkCompaction](0.75)
    val permissive: Threshold[StrandsDecider12B, DecisionTask.ChunkCompaction] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.ChunkCompaction](0.60)

  /** Calibrated DLQ-classifier thresholds (branded per question). */
  object Dlq:
    val causeBalanced: Threshold[StrandsDecider12B, DecisionTask.DlqCauseGate] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.DlqCauseGate](0.75)
    val safeToRequeueHigh: Threshold[StrandsDecider12B, DecisionTask.DlqSafeToRequeue] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.DlqSafeToRequeue](0.90)
    val severityPermissive: Threshold[StrandsDecider12B, DecisionTask.DlqSeverityGate] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.DlqSeverityGate](0.60)

  /** Calibrated long-context exploratory transcript triage threshold. */
  object TranscriptTriage:
    val permissive: Threshold[StrandsDecider12B, DecisionTask.TranscriptTriage] =
      Threshold.unsafe[StrandsDecider12B, DecisionTask.TranscriptTriage](0.40)
