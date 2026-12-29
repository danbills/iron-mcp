package ironmcp.laws

import org.scalacheck.Prop

/** Minimum required distribution for a `Prop.classify` / `Prop.collect` label.
  *
  * Every passing trial whose collected labels contain `label` counts toward both `minCount` and `minRatio`
  * (`matched / succeeded`). Enforced by [[LawSuite]] so laws cannot pass vacuously on degenerate inputs.
  */
final case class Coverage(label: String, minRatio: Double = 0.0, minCount: Int = 1):
  require(label.nonEmpty, "Coverage label must be non-empty")
  require(minRatio >= 0.0 && minRatio <= 1.0, s"Coverage minRatio must be in [0.0, 1.0], got $minRatio")
  require(minCount >= 0, s"Coverage minCount must be non-negative, got $minCount")

object Coverage:
  /** Require at least `minRatio` fraction (and at least 1 hit) of passing trials to carry `label`. */
  def atLeast(label: String, minRatio: Double): Coverage = Coverage(label, minRatio = minRatio, minCount = 1)

  /** Require `label` to be observed at least `minCount` times (default 1). */
  def hit(label: String, minCount: Int = 1): Coverage = Coverage(label, minRatio = 0.0, minCount = minCount)

/** A single named law with optional anti-vacuity coverage requirements and trial-count scaling. */
final case class Law(
    name: String,
    prop: Prop,
    coverage: List[Coverage] = Nil,
    scale: Double = 1.0,
    expectedFailure: Boolean = false
):
  def withCoverage(reqs: Coverage*): Law = copy(coverage = coverage ++ reqs)
  def withScale(factor: Double): Law     = copy(scale = scale * factor)
  def knownGap: Law                      = copy(expectedFailure = true)

/** A composable collection of ScalaCheck [[Law]]s checked as individual MUnit tests by [[LawSuite]]. */
final case class Laws(name: String, laws: List[Law]):
  def ++(other: Laws): Laws           = Laws(name, laws ++ other.laws)
  def prefixed(prefix: String): Laws  = Laws(s"$prefix: $name", laws)
  def mapProps(f: Prop => Prop): Laws = Laws(name, laws.map(l => l.copy(prop = f(l.prop))))
  def withScale(factor: Double): Laws = Laws(name, laws.map(_.withScale(factor)))

object Laws:
  def of(name: String)(entries: Law*): Laws = Laws(name, entries.toList)

  /** Combines several law groups into one, preserving each sub-group's name as a prefix on its laws. */
  def combine(name: String)(groups: Laws*): Laws =
    Laws(
      name,
      groups.toList.flatMap(g => g.laws.map(l => l.copy(name = s"${g.name}: ${l.name}")))
    )

  /** Attaches a classification label unconditionally so a `Prop` (or `Commands` postcondition) records coverage. */
  def tag(label: String)(prop: Prop): Prop = Prop.classify(true, label)(prop)
