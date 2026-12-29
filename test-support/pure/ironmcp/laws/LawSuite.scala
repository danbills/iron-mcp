package ironmcp.laws

import munit.{Location, ScalaCheckSuite, TestOptions}
import org.scalacheck.{Prop, Test}
import org.scalacheck.rng.Seed
import org.scalacheck.util.{FreqMap, Pretty}

import scala.util.control.NonFatal

/** Cross-platform property-testing profile controlled by `IRON_MCP_PROP_PROFILE` (`fast`, `ci`, `thorough`). */
enum PropProfile(val minSuccessful: Int, val statefulMinSuccessful: Int, val maxSize: Int):
  case Fast     extends PropProfile(minSuccessful = 100, statefulMinSuccessful = 50, maxSize = 100)
  case Ci       extends PropProfile(minSuccessful = 300, statefulMinSuccessful = 100, maxSize = 100)
  case Thorough extends PropProfile(minSuccessful = 2000, statefulMinSuccessful = 500, maxSize = 200)

object PropProfile:
  val ProfileKey = "IRON_MCP_PROP_PROFILE"
  val SeedKey    = "IRON_MCP_PROP_SEED"

  /** Reads a JVM system property or environment variable, returning `None` safely on Scala.js / restricted hosts. */
  def readSetting(key: String): Option[String] =
    val prop =
      try sys.props.get(key)
      catch case NonFatal(_) => None
    prop.orElse {
      try sys.env.get(key)
      catch case NonFatal(_) => None
    }.map(_.trim).filter(_.nonEmpty)

  def current: PropProfile =
    readSetting(ProfileKey).map(_.toLowerCase) match
      case Some("ci")       => PropProfile.Ci
      case Some("thorough") => PropProfile.Thorough
      case _                => PropProfile.Fast

  def configuredSeed: Option[Seed] =
    readSetting(SeedKey).flatMap(s => Seed.fromBase64(s).toOption)

/** Base suite for algebraic, security, and state-machine law verification in `iron-mcp`.
  *
  * Built directly on `munit-scalacheck` (`org.scalacheck.Test.check`) so every law gets:
  *   - Hard anti-vacuity gates on `Test.Result.freqMap` ([[Coverage]])
  *   - Profile-driven trial counts (`IRON_MCP_PROP_PROFILE=fast|ci|thorough`) and single-worker determinism
  *   - Seed reproduction (`IRON_MCP_PROP_SEED=<base64>`) printed verbatim on every failure
  *   - Negative-control mutation checks ([[assertLawRejects]]) proving laws actually catch broken invariants
  */
trait LawSuite extends ScalaCheckSuite:

  def lawProfile: PropProfile = PropProfile.current

  def lawInitialSeed: Option[Seed] = PropProfile.configuredSeed

  override def scalaCheckTestParameters: Test.Parameters =
    lawParameters(scale = 1.0)

  def lawParameters(scale: Double = 1.0): Test.Parameters =
    val scaled = math.max(10, math.round(lawProfile.minSuccessful * scale).toInt)
    super.scalaCheckTestParameters
      .withMinSuccessfulTests(scaled)
      .withMaxSize(lawProfile.maxSize)
      .withWorkers(1)

  /** Registers every [[Law]] in `laws` as its own MUnit test case with coverage enforcement. */
  def checkLaws(laws: Laws)(using Location): Unit =
    laws.laws.foreach { law =>
      val baseOpts = TestOptions(s"${laws.name}: ${law.name}")
      val opts     = if law.expectedFailure then baseOpts.fail else baseOpts
      test(opts) {
        runCheckedProp(law.prop, law.coverage, lawParameters(law.scale))
      }
    }

  /** Registers a single ScalaCheck property with hard [[Coverage]] gates. */
  def propertyWithCoverage(name: String, coverage: Coverage*)(prop: => Prop)(using Location): Unit =
    propertyWithCoverage(TestOptions(name), coverage*)(prop)

  def propertyWithCoverage(options: TestOptions, coverage: Coverage*)(prop: => Prop)(using Location): Unit =
    test(options) {
      runCheckedProp(prop, coverage.toList, lawParameters(scale = 1.0))
    }

  /** Negative-control / mutation-resistance check: proves `prop` actually FAILS on a deliberately broken mutant. */
  def assertLawRejects(
      name: String,
      prop: => Prop,
      seed: String = LawSuite.DefaultNegativeSeed,
      minTests: Int = 100
  )(using Location): Unit =
    test(name) {
      val parsed = Seed.fromBase64(seed).getOrElse(Seed(0x51e3d1a0L))
      val params = Test.Parameters.default
        .withMinSuccessfulTests(minTests)
        .withMaxSize(lawProfile.maxSize)
        .withWorkers(1)
        .withInitialSeed(parsed)
      val res = Test.check(params, prop)
      if res.passed then
        fail(
          s"Expected law to reject broken mutant, but it PASSED (${res.succeeded} tests, seed=${parsed.toBase64}).\n" +
            s"Collected frequencies:\n${formatFreqMap(res.freqMap, res.succeeded)}"
        )
    }

  protected def runCheckedProp(prop: Prop, coverage: List[Coverage], params: Test.Parameters)(using Location): Unit =
    val seed      = lawInitialSeed.orElse(params.initialSeed).getOrElse(Seed.random())
    val effective = params.withInitialSeed(seed).withWorkers(1)
    val res       = Test.check(effective, prop)
    val replay    = s"Replay with: ${PropProfile.SeedKey}=${seed.toBase64}"
    if !res.passed then
      val rendered = Pretty.pretty(res, scalaCheckPrettyParameters)
      val freqInfo = if res.freqMap.total > 0 then s"\nCollected:\n${formatFreqMap(res.freqMap, res.succeeded)}" else ""
      fail(s"$rendered\nSeed: ${seed.toBase64}\n$replay$freqInfo")
    else if coverage.nonEmpty then
      val total = math.max(1, res.succeeded)
      val missed = coverage.flatMap { cov =>
        val count = countLabel(res.freqMap, cov.label)
        val ratio = count.toDouble / total.toDouble
        if count < cov.minCount || ratio < cov.minRatio then
          Some(f"  - '${cov.label}': got $count/$total (${ratio * 100}%.1f%%), required >= ${cov.minCount} hits and >= ${cov.minRatio * 100}%.1f%%")
        else None
      }
      if missed.nonEmpty then
        fail(
          s"Vacuous property — coverage gates not met after ${res.succeeded} passing trials:\n" +
            missed.mkString("\n") +
            s"\nObserved distribution:\n${formatFreqMap(res.freqMap, res.succeeded)}\nSeed: ${seed.toBase64}\n$replay"
        )

  private def countLabel(freqMap: FreqMap[Set[Any]], label: String): Int =
    freqMap.getCounts.foldLeft(0) { case (acc, (labels, count)) =>
      if labels.contains(label) then acc + count else acc
    }

  private def formatFreqMap(freqMap: FreqMap[Set[Any]], total: Int): String =
    val denom = math.max(1, total).toDouble
    val perLabel = freqMap.getCounts.foldLeft(Map.empty[String, Int]) { case (acc, (labels, count)) =>
      labels.foldLeft(acc) { (m, l) =>
        val k = String.valueOf(l)
        m.updated(k, m.getOrElse(k, 0) + count)
      }
    }
    if perLabel.isEmpty then "  (none — did you call Prop.classify / Prop.collect?)"
    else
      perLabel.toList.sortBy((_, c) => -c).map { (k, c) =>
        f"  $k: $c/$total (${(c.toDouble / denom) * 100}%.1f%%)"
      }.mkString("\n")

object LawSuite:
  val DefaultNegativeSeed: String = Seed(0x1a0c_2026L).toBase64
