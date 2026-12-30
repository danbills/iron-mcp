package ironmcp
package decisions

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

/** Closed unit interval `[0.0, 1.0]` used for probabilities, confidences, and thresholds. */
type ConfidenceC = Interval.Closed[0.0, 1.0]
type Confidence  = Double :| ConfidenceC

object Confidence:
  val DefaultEpsilon: Double = 1e-6

  val Zero: Confidence = 0.0.assume[ConfidenceC]
  val Half: Confidence = 0.5.assume[ConfidenceC]
  val One: Confidence  = 1.0.assume[ConfidenceC]

  /** Refines a finite `Double` in `[0.0, 1.0]`, normalizing `-0.0` to `0.0`. */
  def fromDouble(d: Double): Either[String, Confidence] =
    if d.isNaN || d.isInfinite then Left(s"Confidence must be finite, got $d")
    else
      val normalized = if d == 0.0 then 0.0 else d
      normalized.refineEither[ConfidenceC]

  /** Clamps finite values within `[-epsilon, 1.0 + epsilon]` to `[0.0, 1.0]`; rejects NaN, Infinity, and out-of-range values. */
  def clampWithinEpsilon(d: Double, epsilon: Double = DefaultEpsilon): Either[String, Confidence] =
    if d.isNaN || d.isInfinite then Left(s"Probability must be finite, got $d")
    else if d < -epsilon || d > 1.0 + epsilon then
      Left(s"Probability $d is outside [0.0, 1.0] beyond tolerance $epsilon")
    else
      val clamped =
        if d <= 0.0 then 0.0
        else if d >= 1.0 then 1.0
        else d
      Right(clamped.assume[ConfidenceC])

  /** Unsafe constructor for known-valid compile-time/test constants. */
  def unsafe(d: Double): Confidence =
    fromDouble(d).fold(err => throw IllegalArgumentException(err), identity)

/** Open marker trait for calibrated decision task profiles (zero runtime cost).
  *
  * Used as the second invariant phantom type parameter on [[Threshold]], [[Confident]],
  * [[Uncertain]], [[Checked]], and [[AsymmetricGate]] so thresholds or gates calibrated
  * for one task profile cannot be wired into a different task on the same model.
  *
  * Intentionally non-sealed so domain modules and application code can define their own
  * zero-cost task tags (`sealed trait MyTask extends DecisionTask`).
  */
trait DecisionTask

object DecisionTask:
  /** Generic/ad-hoc task tag for unscoped queries and tests. */
  sealed trait Unscoped extends DecisionTask

  /** GuardedTools pre-call and post-call safety & risk tasks. */
  sealed trait PromptInjection extends DecisionTask
  sealed trait RiskTierGate    extends DecisionTask
  sealed trait PiiInArgs       extends DecisionTask
  sealed trait ScopeMatch      extends DecisionTask
  sealed trait OutputPii       extends DecisionTask

  /** Composite witness tag proving a [[ToolInvocation]] cleared all pre-call [[GuardedTools]] checks. */
  sealed trait SafeCall extends DecisionTask

  /** Dynamic routing tasks. */
  sealed trait ToolRouting  extends DecisionTask
  sealed trait SkillRouting extends DecisionTask

  /** Proactive [[TaskSentinel]] tasks (distinct per gate so thresholds cannot be swapped). */
  sealed trait TaskSentinelCheck   extends DecisionTask
  sealed trait TaskStuckLoop       extends TaskSentinelCheck
  sealed trait TaskNeedsHumanInput extends TaskSentinelCheck
  sealed trait TaskLikelyOutcome   extends TaskSentinelCheck

  /** Event-plane routing tasks (distinct per gate so thresholds cannot be swapped). */
  sealed trait EventRouting   extends DecisionTask
  sealed trait EventUrgency   extends EventRouting
  sealed trait EventDuplicate extends EventRouting

  /** Read-only LLM-facing semantic compaction task. */
  sealed trait ChunkCompaction extends DecisionTask

  /** Abandoned-webhook DLQ classification tasks (distinct per gate so thresholds cannot be swapped). */
  sealed trait DlqClassification extends DecisionTask
  sealed trait DlqCauseGate      extends DlqClassification
  sealed trait DlqSafeToRequeue  extends DlqClassification
  sealed trait DlqSeverityGate   extends DlqClassification

  /** Exploratory long-context transcript triage task. */
  sealed trait TranscriptTriage extends DecisionTask

/** Model-branded confidence score, invariant in `M` so confidences from one model cannot be compared against another model's thresholds. */
opaque type ModelConfidence[M] = Confidence

object ModelConfidence:
  def apply[M](c: Confidence): ModelConfidence[M] = c

  def fromDouble[M](d: Double): Either[String, ModelConfidence[M]] =
    Confidence.fromDouble(d)

  def unsafe[M](d: Double): ModelConfidence[M] =
    Confidence.unsafe(d)

  given [M]: Ordering[ModelConfidence[M]] =
    Ordering.Double.TotalOrdering.on[ModelConfidence[M]](_.raw)

  extension [M](mc: ModelConfidence[M])
    def value: Confidence = mc
    def raw: Double       = mc: Double
    def meets[T](threshold: Threshold[M, T]): Boolean = (mc: Double) >= threshold.raw
    def >=[T](threshold: Threshold[M, T]): Boolean    = (mc: Double) >= threshold.raw
    def <[T](threshold: Threshold[M, T]): Boolean     = (mc: Double) < threshold.raw

/** Model- and task-branded decision threshold, invariant in BOTH `M` and `T` so a threshold
  * calibrated for one model or task profile cannot gate results for another.
  */
opaque type Threshold[M, T] = Confidence

object Threshold:
  def apply[M, T](c: Confidence): Threshold[M, T] = c

  def fromDouble[M, T](d: Double): Either[String, Threshold[M, T]] =
    Confidence.fromDouble(d)

  def unsafe[M, T](d: Double): Threshold[M, T] =
    Confidence.unsafe(d)

  def zero[M, T]: Threshold[M, T] = Confidence.Zero
  def one[M, T]: Threshold[M, T]  = Confidence.One

  given [M, T]: Ordering[Threshold[M, T]] =
    Ordering.Double.TotalOrdering.on[Threshold[M, T]](_.raw)

  extension [M, T](t: Threshold[M, T])
    def value: Confidence = t
    def raw: Double       = t: Double

/** Witness that `value` met or exceeded `threshold` under model `M` for task `T`.
  *
  * Invariant in `M` and `T`, covariant in `+A`. The constructor is `private[decisions]`:
  * external callers can only obtain a [[Confident]] by gating a branded decider result
  * (`.gate` or `.gateCertainty`).
  */
final case class Confident[M, T, +A] private[decisions] (
    value: A,
    confidence: ModelConfidence[M],
    threshold: Threshold[M, T]
):
  def map[B](f: A => B): Confident[M, T, B] = Confident(f(value), confidence, threshold)

/** Witness that a decider's `bestGuess` fell strictly below `threshold` under model `M` for task `T`.
  *
  * Invariant in `M` and `T`, covariant in `+A`. The constructor is `private[decisions]`:
  * external callers can only obtain an [[Uncertain]] by gating a branded decider result
  * (`.gate` or `.gateCertainty`).
  */
final case class Uncertain[M, T, +A] private[decisions] (
    bestGuess: A,
    confidence: ModelConfidence[M],
    threshold: Threshold[M, T]
):
  def map[B](f: A => B): Uncertain[M, T, B] = Uncertain(f(bestGuess), confidence, threshold)

/** Model-branded binary (noul) decision result backed by probability `p ∈ [0.0, 1.0]`.
  *
  *   - `isYes      = p >= 0.5`
  *   - `certainty  = max(p, 1 - p)` (always in `[0.5, 1.0]`)
  *   - `confidence = 2 * certainty - 1` (mathematically `|2p - 1|`, symmetric in `p` and `1 - p`)
  */
final case class BrandedNoul[M](probability: Confidence):
  def isYes: Boolean = (probability: Double) >= 0.5
  def isNo: Boolean  = !isYes

  def certainty: ModelConfidence[M] =
    val p = probability: Double
    val c = math.max(p, 1.0 - p)
    ModelConfidence[M](math.max(0.5, math.min(1.0, c)).assume[ConfidenceC])

  def confidence: ModelConfidence[M] =
    val c    = certainty.raw
    val raw  = 2.0 * c - 1.0
    val norm = if raw <= 0.0 then 0.0 else if raw >= 1.0 then 1.0 else raw
    ModelConfidence[M](norm.assume[ConfidenceC])

  def gate[T](threshold: Threshold[M, T]): Either[Uncertain[M, T, Boolean], Confident[M, T, Boolean]] =
    val conf = confidence
    if conf >= threshold then Right(Confident(isYes, conf, threshold))
    else Left(Uncertain(isYes, conf, threshold))

  def gateCertainty[T](threshold: Threshold[M, T]): Either[Uncertain[M, T, Boolean], Confident[M, T, Boolean]] =
    val cert = certainty
    if cert >= threshold then Right(Confident(isYes, cert, threshold))
    else Left(Uncertain(isYes, cert, threshold))

  /** Evaluates this binary verdict against a task-branded [[Threshold]] and binds `payload`
    * into a sealed [[Checked]] witness iff the verdict is confident and equals `expect`.
    */
  def check[Tag, B](
      payload: B,
      threshold: Threshold[M, Tag],
      expect: Boolean = true
  ): Either[CheckFailure[M, Tag], Checked[M, Tag, B]] =
    gate(threshold) match
      case Left(unc) =>
        Left(CheckFailure.UncertainVerdict(unc))
      case Right(Confident(actual, conf, _)) if actual == expect =>
        Right(Checked[M, Tag, B](payload, conf))
      case Right(Confident(_, conf, th)) =>
        Left(CheckFailure.Flagged(conf, th))

  /** Evaluates this binary verdict against an asymmetric two-sided safety band [[AsymmetricGate]],
    * returning [[BandVerdict.Allow]] (binding `payload` in [[Checked]]), [[BandVerdict.Uncertain]],
    * or [[BandVerdict.Block]].
    */
  def evaluateBand[T, A](gate: AsymmetricGate[M, T], payload: A): BandVerdict[M, T, A] =
    gate.evaluate(this, payload)

/** Model-branded multi-way choice result over typed options `K`. */
final case class BrandedChoice[M, K](
    choice: K,
    probabilities: Map[K, Confidence],
    confidence: ModelConfidence[M]
):
  def certainty: ModelConfidence[M] =
    probabilities.get(choice).map(ModelConfidence[M](_)).getOrElse(confidence)

  def gate[T](threshold: Threshold[M, T]): Either[Uncertain[M, T, K], Confident[M, T, K]] =
    if confidence >= threshold then Right(Confident(choice, confidence, threshold))
    else Left(Uncertain(choice, confidence, threshold))

  def gateCertainty[T](threshold: Threshold[M, T]): Either[Uncertain[M, T, K], Confident[M, T, K]] =
    val cert = certainty
    if cert >= threshold then Right(Confident(choice, cert, threshold))
    else Left(Uncertain(choice, cert, threshold))

  /** Evaluates this choice verdict against `threshold` and binds `payload` into a sealed
    * [[Checked]] witness iff the verdict is confident and satisfies `accept`.
    */
  def check[Tag, B](payload: B, threshold: Threshold[M, Tag])(
      accept: K => Boolean
  ): Either[CheckFailure[M, Tag], Checked[M, Tag, B]] =
    gate(threshold) match
      case Left(unc) =>
        Left(CheckFailure.UncertainVerdict(unc))
      case Right(Confident(chosen, conf, _)) if accept(chosen) =>
        Right(Checked[M, Tag, B](payload, conf))
      case Right(Confident(_, conf, th)) =>
        Left(CheckFailure.Flagged(conf, th))

  def topK(k: Int): List[(K, Confidence)] =
    if k <= 0 then Nil
    else probabilities.toList.sortBy { case (_, p) => -(p: Double) }.take(k)

/** Model-branded ordinal/score result over ordered typed levels `K`. */
final case class BrandedScore[M, K](
    score: Double,
    modalIndex: Int,
    modalLevel: K,
    probabilities: Map[Int, Confidence],
    legend: Vector[K],
    confidence: ModelConfidence[M]
):
  def certainty: ModelConfidence[M] =
    probabilities.get(modalIndex).map(ModelConfidence[M](_)).getOrElse(confidence)

  def gate[T](threshold: Threshold[M, T]): Either[Uncertain[M, T, K], Confident[M, T, K]] =
    if confidence >= threshold then Right(Confident(modalLevel, confidence, threshold))
    else Left(Uncertain(modalLevel, confidence, threshold))

  def gateCertainty[T](threshold: Threshold[M, T]): Either[Uncertain[M, T, K], Confident[M, T, K]] =
    val cert = certainty
    if cert >= threshold then Right(Confident(modalLevel, cert, threshold))
    else Left(Uncertain(modalLevel, cert, threshold))

  /** Evaluates this ordinal verdict against `threshold` and binds `payload` into a sealed
    * [[Checked]] witness iff the verdict is confident and satisfies `accept`.
    */
  def check[Tag, B](payload: B, threshold: Threshold[M, Tag])(
      accept: K => Boolean
  ): Either[CheckFailure[M, Tag], Checked[M, Tag, B]] =
    gate(threshold) match
      case Left(unc) =>
        Left(CheckFailure.UncertainVerdict(unc))
      case Right(Confident(level, conf, _)) if accept(level) =>
        Right(Checked[M, Tag, B](payload, conf))
      case Right(Confident(_, conf, th)) =>
        Left(CheckFailure.Flagged(conf, th))

  def probabilityOf(index: Int): Option[Confidence] =
    probabilities.get(index)

object BrandedScore:
  /** Computes the 0-based modal level index: `argmax(probabilities)` (lowest index on ties)
    * when valid probabilities exist, otherwise `round(score)` clamped to `0 .. levelCount - 1`.
    */
  def computeModalIndex(score: Double, probabilities: Map[Int, Confidence], levelCount: Int): Int =
    require(levelCount > 0, s"levelCount must be positive, got $levelCount")
    val inRange = probabilities.iterator.filter { case (idx, _) => idx >= 0 && idx < levelCount }.toVector
    if inRange.nonEmpty then
      inRange
        .sortBy { case (idx, p) => (-(p: Double), idx) }
        .headOption
        .fold(0)(_._1)
    else if score <= 0.0 || score.isNaN then 0
    else if score >= (levelCount - 1).toDouble then levelCount - 1
    else math.max(0, math.min(levelCount - 1, math.round(score).toInt))
