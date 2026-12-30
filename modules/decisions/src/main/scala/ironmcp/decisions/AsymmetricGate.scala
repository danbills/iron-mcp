package ironmcp
package decisions

/** Sealed 3-zone verdict returned by evaluating a binary [[BrandedNoul]] against an
  * [[AsymmetricGate]].
  *
  * All variant constructors are `private[decisions]` so external callers cannot forge
  * an [[BandVerdict.Allow]], [[BandVerdict.Uncertain]], or [[BandVerdict.Block]] verdict.
  */
sealed trait BandVerdict[M, T, +A]:
  def isAllow: Boolean = this match
    case _: BandVerdict.Allow[?, ?, ?] => true
    case _                             => false

  def isUncertain: Boolean = this match
    case _: BandVerdict.Uncertain[?, ?] => true
    case _                              => false

  def isBlock: Boolean = this match
    case _: BandVerdict.Block[?, ?] => true
    case _                          => false

  def checkedOption: Option[Checked[M, T, A]] = this match
    case BandVerdict.Allow(checked) => Some(checked)
    case _                          => None

object BandVerdict:
  /** Probability `p <= gate.allowBelow`: cleared and bound to `checked`. */
  final case class Allow[M, T, +A] private[decisions] (
      checked: Checked[M, T, A]
  ) extends BandVerdict[M, T, A]

  /** Probability `gate.allowBelow < p < gate.blockAbove`: middle review / elicitation band. */
  final case class Uncertain[M, T] private[decisions] (
      probability: Confidence,
      gate: AsymmetricGate[M, T]
  ) extends BandVerdict[M, T, Nothing]

  /** Probability `p >= gate.blockAbove`: immediate hard block. */
  final case class Block[M, T] private[decisions] (
      probability: Confidence,
      gate: AsymmetricGate[M, T]
  ) extends BandVerdict[M, T, Nothing]

/** Asymmetric two-sided safety band for binary ([[BrandedNoul]]) detectors, invariant in
  * both decider model `M` and task profile `T`.
  *
  * Enforces strict ordering `0.0 <= allowBelow < blockAbove <= 1.0` at construction so
  * false-negative (`allowBelow`) and false-positive (`blockAbove`) operating points can be
  * tuned independently without ever inverting or collapsing the escalation band:
  *
  *   - `p <= allowBelow`             => [[BandVerdict.Allow]] (binds payload in [[Checked]])
  *   - `allowBelow < p < blockAbove` => [[BandVerdict.Uncertain]] (escalate / elicit)
  *   - `p >= blockAbove`             => [[BandVerdict.Block]] (immediate hard block)
  */
final case class AsymmetricGate[M, T] private[decisions] (
    allowBelow: Confidence,
    blockAbove: Confidence
):
  def evaluate[A](noul: BrandedNoul[M], payload: A): BandVerdict[M, T, A] =
    val p = noul.probability: Double
    if p <= (allowBelow: Double) then
      BandVerdict.Allow(Checked[M, T, A](payload, noul.confidence))
    else if p >= (blockAbove: Double) then
      BandVerdict.Block(noul.probability, this)
    else
      BandVerdict.Uncertain(noul.probability, this)

object AsymmetricGate:

  /** Smart constructor validating strict ordering `allowBelow < blockAbove`. */
  def fromConfidences[M, T](
      allowBelow: Confidence,
      blockAbove: Confidence
  ): Either[String, AsymmetricGate[M, T]] =
    if (allowBelow: Double) < (blockAbove: Double) then
      Right(new AsymmetricGate[M, T](allowBelow, blockAbove))
    else
      Left(s"AsymmetricGate requires allowBelow (${allowBelow: Double}) < blockAbove (${blockAbove: Double})")

  /** Smart constructor validating finite `0.0 <= allowBelow < blockAbove <= 1.0`. */
  def fromDoubles[M, T](
      allowBelow: Double,
      blockAbove: Double
  ): Either[String, AsymmetricGate[M, T]] =
    for
      lo <- Confidence.fromDouble(allowBelow)
      hi <- Confidence.fromDouble(blockAbove)
      g  <- fromConfidences[M, T](lo, hi)
    yield g

  /** Compile-time verified literal constructor enforcing `0.0 <= allowBelow < blockAbove <= 1.0`
    * with zero runtime reflection.
    */
  inline def literal[M, T](
      inline allowBelow: Double,
      inline blockAbove: Double
  ): AsymmetricGate[M, T] =
    inline if allowBelow != allowBelow || allowBelow < 0.0 || allowBelow > 1.0 then
      scala.compiletime.error("AsymmetricGate allowBelow must be a finite literal in [0.0, 1.0]")
    else inline if blockAbove != blockAbove || blockAbove < 0.0 || blockAbove > 1.0 then
      scala.compiletime.error("AsymmetricGate blockAbove must be a finite literal in [0.0, 1.0]")
    else inline if allowBelow >= blockAbove then
      scala.compiletime.error("AsymmetricGate requires allowBelow < blockAbove")
    else
      fromDoubles[M, T](allowBelow, blockAbove).fold(err => throw IllegalArgumentException(err), identity)

  /** Converts a symmetric [[Threshold]] (`t > 0.0`) into its equivalent [[AsymmetricGate]]:
    * `allowBelow = (1 - t) / 2`, `blockAbove = (1 + t) / 2`.
    *
    * Rejects `t == 0.0` because `allowBelow == blockAbove == 0.5` violates strict `<`.
    */
  def symmetric[M, T](threshold: Threshold[M, T]): Either[String, AsymmetricGate[M, T]] =
    val t = threshold.raw
    fromDoubles[M, T]((1.0 - t) / 2.0, (1.0 + t) / 2.0)
