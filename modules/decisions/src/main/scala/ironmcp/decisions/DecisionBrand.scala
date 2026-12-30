package ironmcp
package decisions

/** Type-level capability brand for a System-1 decider model `M`.
  *
  * Encodes model-specific structural limits (maximum choice options, score
  * levels, and questions per single-prefill request) alongside its default wire
  * model identifier. Used as an invariant phantom type parameter on
  * [[ModelConfidence]], [[Threshold]], [[Confident]], [[Uncertain]], and
  * [[ModelQuery]] so thresholds calibrated for one model cannot accidentally
  * gate results produced by another.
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

  val high: Threshold[StrandsDecider12B]       = Threshold.unsafe[StrandsDecider12B](0.90)
  val balanced: Threshold[StrandsDecider12B]   = Threshold.unsafe[StrandsDecider12B](0.75)
  val permissive: Threshold[StrandsDecider12B] = Threshold.unsafe[StrandsDecider12B](0.60)
