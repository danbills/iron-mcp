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
    def meets(threshold: Threshold[M]): Boolean = (mc: Double) >= threshold.raw
    def >=(threshold: Threshold[M]): Boolean    = (mc: Double) >= threshold.raw
    def <(threshold: Threshold[M]): Boolean     = (mc: Double) < threshold.raw

/** Model-branded decision threshold, invariant in `M` so a threshold calibrated for one model cannot gate results from another. */
opaque type Threshold[M] = Confidence

object Threshold:
  def apply[M](c: Confidence): Threshold[M] = c

  def fromDouble[M](d: Double): Either[String, Threshold[M]] =
    Confidence.fromDouble(d)

  def unsafe[M](d: Double): Threshold[M] =
    Confidence.unsafe(d)

  def zero[M]: Threshold[M] = Confidence.Zero
  def one[M]: Threshold[M]  = Confidence.One

  given [M]: Ordering[Threshold[M]] =
    Ordering.Double.TotalOrdering.on[Threshold[M]](_.raw)

  extension [M](t: Threshold[M])
    def value: Confidence = t
    def raw: Double       = t: Double

/** Witness that `value` met or exceeded `threshold` under model `M`.
  *
  * The constructor is `private[decisions]`: external callers can only obtain a
  * [[Confident]] by gating a branded decider result (`.gate` or `.gateCertainty`).
  */
final case class Confident[M, +A] private[decisions] (
    value: A,
    confidence: ModelConfidence[M],
    threshold: Threshold[M]
):
  def map[B](f: A => B): Confident[M, B] = Confident(f(value), confidence, threshold)

/** Witness that a decider's `bestGuess` fell strictly below `threshold` under model `M`.
  *
  * The constructor is `private[decisions]`: external callers can only obtain an
  * [[Uncertain]] by gating a branded decider result (`.gate` or `.gateCertainty`).
  */
final case class Uncertain[M, +A] private[decisions] (
    bestGuess: A,
    confidence: ModelConfidence[M],
    threshold: Threshold[M]
):
  def map[B](f: A => B): Uncertain[M, B] = Uncertain(f(bestGuess), confidence, threshold)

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

  def gate(threshold: Threshold[M]): Either[Uncertain[M, Boolean], Confident[M, Boolean]] =
    val conf = confidence
    if conf >= threshold then Right(Confident(isYes, conf, threshold))
    else Left(Uncertain(isYes, conf, threshold))

  def gateCertainty(threshold: Threshold[M]): Either[Uncertain[M, Boolean], Confident[M, Boolean]] =
    val cert = certainty
    if cert >= threshold then Right(Confident(isYes, cert, threshold))
    else Left(Uncertain(isYes, cert, threshold))

/** Model-branded multi-way choice result over typed options `K`. */
final case class BrandedChoice[M, K](
    choice: K,
    probabilities: Map[K, Confidence],
    confidence: ModelConfidence[M]
):
  def certainty: ModelConfidence[M] =
    probabilities.get(choice).map(ModelConfidence[M](_)).getOrElse(confidence)

  def gate(threshold: Threshold[M]): Either[Uncertain[M, K], Confident[M, K]] =
    if confidence >= threshold then Right(Confident(choice, confidence, threshold))
    else Left(Uncertain(choice, confidence, threshold))

  def gateCertainty(threshold: Threshold[M]): Either[Uncertain[M, K], Confident[M, K]] =
    val cert = certainty
    if cert >= threshold then Right(Confident(choice, cert, threshold))
    else Left(Uncertain(choice, cert, threshold))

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

  def gate(threshold: Threshold[M]): Either[Uncertain[M, K], Confident[M, K]] =
    if confidence >= threshold then Right(Confident(modalLevel, confidence, threshold))
    else Left(Uncertain(modalLevel, confidence, threshold))

  def gateCertainty(threshold: Threshold[M]): Either[Uncertain[M, K], Confident[M, K]] =
    val cert = certainty
    if cert >= threshold then Right(Confident(modalLevel, cert, threshold))
    else Left(Uncertain(modalLevel, cert, threshold))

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
