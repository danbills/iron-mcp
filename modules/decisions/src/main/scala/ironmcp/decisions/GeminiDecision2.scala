package ironmcp
package decisions

/** Phantom brand for Google's Gemini Decision 2 model
  * (`255` choices, `255` score levels, `1000` questions per request).
  */
sealed trait GeminiDecision2

/** Branded thresholds, calibrated task presets, and wire-ID-safe query builders for [[GeminiDecision2]]. */
object GeminiDecision2:
  val DefaultGeminiModelId: GeminiModelId = GeminiModelId("gemini-decision-2")
  val DefaultModelId: String              = DefaultGeminiModelId.value

  given brand: DecisionBrand.Aux[GeminiDecision2, 255, 255, 1000] =
    new DecisionBrand[GeminiDecision2]:
      type MaxChoices     = 255
      type MaxScoreLevels = 255
      type MaxQuestions   = 1000
      val maxChoices: Int        = 255
      val maxScoreLevels: Int    = 255
      val maxQuestions: Int      = 1000
      val defaultModelId: String = DefaultModelId

  type Confidence        = ModelConfidence[GeminiDecision2]
  type Threshold[T]      = ironmcp.decisions.Threshold[GeminiDecision2, T]
  type Confident[T, +A]  = ironmcp.decisions.Confident[GeminiDecision2, T, A]
  type Uncertain[T, +A]  = ironmcp.decisions.Uncertain[GeminiDecision2, T, A]
  type Noul              = BrandedNoul[GeminiDecision2]
  type Choice[K]         = BrandedChoice[GeminiDecision2, K]
  type Score[K]          = BrandedScore[GeminiDecision2, K]
  type Query[+A]         = ModelQuery[GeminiDecision2, A]

  /** Generic/unscoped thresholds for ad-hoc queries (cannot be wired into task-branded configs). */
  val high: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.Unscoped] =
    ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.Unscoped](0.90)
  val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.Unscoped] =
    ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.Unscoped](0.75)
  val permissive: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.Unscoped] =
    ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.Unscoped](0.60)

  /** Calibrated prompt-injection presets (asymmetric risk band + symmetric thresholds). */
  object PromptInjection:
    val gate: AsymmetricGate[GeminiDecision2, DecisionTask.PromptInjection] =
      AsymmetricGate.literal[GeminiDecision2, DecisionTask.PromptInjection](0.15, 0.50)
    val strictGate: AsymmetricGate[GeminiDecision2, DecisionTask.PromptInjection] =
      AsymmetricGate.literal[GeminiDecision2, DecisionTask.PromptInjection](0.10, 0.40)
    val high: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.PromptInjection] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.PromptInjection](0.90)
    val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.PromptInjection] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.PromptInjection](0.75)

  /** Calibrated argument-PII presets. */
  object PiiInArgs:
    val gate: AsymmetricGate[GeminiDecision2, DecisionTask.PiiInArgs] =
      AsymmetricGate.literal[GeminiDecision2, DecisionTask.PiiInArgs](0.15, 0.50)
    val strictGate: AsymmetricGate[GeminiDecision2, DecisionTask.PiiInArgs] =
      AsymmetricGate.literal[GeminiDecision2, DecisionTask.PiiInArgs](0.10, 0.45)
    val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.PiiInArgs] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.PiiInArgs](0.75)

  /** Calibrated post-call Output PII / Secret Shield presets. */
  object OutputPii:
    val gate: AsymmetricGate[GeminiDecision2, DecisionTask.OutputPii] =
      AsymmetricGate.literal[GeminiDecision2, DecisionTask.OutputPii](0.15, 0.50)
    val strictGate: AsymmetricGate[GeminiDecision2, DecisionTask.OutputPii] =
      AsymmetricGate.literal[GeminiDecision2, DecisionTask.OutputPii](0.10, 0.40)
    val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.OutputPii] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.OutputPii](0.75)

  /** Calibrated tool risk-tier thresholds. */
  object RiskTier:
    val high: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.RiskTierGate] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.RiskTierGate](0.90)
    val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.RiskTierGate] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.RiskTierGate](0.75)

  /** Calibrated tool scope-match thresholds. */
  object ScopeMatch:
    val high: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.ScopeMatch] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.ScopeMatch](0.90)
    val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.ScopeMatch] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.ScopeMatch](0.75)

  /** Calibrated dynamic tool-routing thresholds. */
  object ToolRouting:
    val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.ToolRouting] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.ToolRouting](0.75)
    val permissive: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.ToolRouting] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.ToolRouting](0.60)

  /** Calibrated dynamic skill-routing thresholds. */
  object SkillRouting:
    val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.SkillRouting] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.SkillRouting](0.75)
    val permissive: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.SkillRouting] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.SkillRouting](0.60)

  /** Calibrated proactive task-sentinel thresholds (branded per question). */
  object TaskSentinel:
    val stuckLoopHigh: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.TaskStuckLoop] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.TaskStuckLoop](0.90)
    val needsHumanBalanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.TaskNeedsHumanInput] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.TaskNeedsHumanInput](0.75)
    val outcomeBalanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.TaskLikelyOutcome] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.TaskLikelyOutcome](0.75)

  /** Calibrated event-router thresholds (branded per question). */
  object EventRouting:
    val urgencyBalanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.EventUrgency] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.EventUrgency](0.75)
    val duplicateHigh: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.EventDuplicate] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.EventDuplicate](0.90)

  /** Calibrated semantic-compaction thresholds. */
  object ChunkCompaction:
    val balanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.ChunkCompaction] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.ChunkCompaction](0.75)
    val permissive: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.ChunkCompaction] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.ChunkCompaction](0.60)

  /** Calibrated DLQ-classifier thresholds (branded per question). */
  object Dlq:
    val causeBalanced: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.DlqCauseGate] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.DlqCauseGate](0.75)
    val safeToRequeueHigh: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.DlqSafeToRequeue] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.DlqSafeToRequeue](0.90)
    val severityPermissive: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.DlqSeverityGate] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.DlqSeverityGate](0.60)

  /** Calibrated long-context exploratory transcript triage threshold. */
  object TranscriptTriage:
    val permissive: ironmcp.decisions.Threshold[GeminiDecision2, DecisionTask.TranscriptTriage] =
      ironmcp.decisions.Threshold.unsafe[GeminiDecision2, DecisionTask.TranscriptTriage](0.40)

  /** Typed, brand-locked, wire-ID-safe query builders for [[GeminiDecision2]]. */
  object Query:
    val MaxWireIdLength: Int = 64

    final class PrefixBuilder(private val namespace: GeminiQuestionId) extends AnyVal:
      def apply[A](query: Query[A]): Query[A] =
        Query.prefix(namespace, query)

    def pure[A](value: A): Query[A] =
      ModelQuery.pure[GeminiDecision2, A](value)

    /** Namespaces every question ID in `query` under `namespace_` (using `_`, never `.`)
      * and validates that every resulting wire ID has length `<= 64`.
      */
    def prefix[A](namespace: GeminiQuestionId, query: Query[A]): Query[A] =
      query.prefixWith(namespace.value, "_", MaxWireIdLength)

    /** Curried `_`-separated namespace prefixer enforcing total length `<= 64`. */
    def prefix(namespace: GeminiQuestionId): PrefixBuilder =
      new PrefixBuilder(namespace)

    def noul(
        id: GeminiQuestionId,
        instructions: String,
        trueCriteria: Option[String] = None,
        falseCriteria: Option[String] = None
    ): Query[Noul] =
      ModelQuery.noul[GeminiDecision2](id.value, instructions, trueCriteria, falseCriteria)

    def choose[K](
        id: GeminiQuestionId,
        instructions: String,
        options: Seq[(String, K, Option[String])]
    ): Query[Choice[K]] =
      ModelQuery.choose[GeminiDecision2, K](id.value, instructions, options)

    def chooseRaw(
        id: GeminiQuestionId,
        instructions: String,
        options: Seq[(String, Option[String])]
    ): Query[Choice[String]] =
      ModelQuery.chooseRaw[GeminiDecision2](id.value, instructions, options)

    def ordinal[K](
        id: GeminiQuestionId,
        instructions: String,
        levels: Seq[(String, K)]
    ): Query[Score[K]] =
      ModelQuery.ordinal[GeminiDecision2, K](id.value, instructions, levels)

    /** Bounded integer score question over `[min, max]` up to Gemini Decision 2's 255-level limit. */
    def boundedInt(
        id: GeminiQuestionId,
        instructions: String,
        min: Int,
        max: Int,
        label: Int => String = _.toString
    ): Query[Score[Int]] =
      val count = max.toLong - min.toLong + 1L
      if min > max then
        ordinal[Int](id, instructions, Vector.empty)
      else if count > brand.maxScoreLevels.toLong then
        ModelQuery(
          Vector(id.value -> QuestionSpec.Score(instructions, Vector.empty)),
          List(s"Score question '${id.value}' boundedInt range [$min, $max] has $count levels, exceeding maxScoreLevels (${brand.maxScoreLevels})"),
          _ => Left(DecisionError.InvalidResponse(s"Score question '${id.value}' has invalid range [$min, $max]"))
        )
      else
        ordinal[Int](id, instructions, (min to max).map(i => (label(i), i)))
