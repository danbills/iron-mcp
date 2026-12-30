package ironmcp
package decisions_external

import munit.FunSuite
import scala.compiletime.testing.typeCheckErrors

/** Lives deliberately OUTSIDE `package ironmcp.decisions` to prove at compile
  * time that [[ironmcp.decisions.Confident]] and [[ironmcp.decisions.Uncertain]]
  * cannot be forged directly (via `apply`, `new`, or `.copy`) by external code.
  */
class ConfidentSealSuite extends FunSuite:

  test("Confident cannot be constructed directly outside ironmcp.decisions"):
    val applyErr = typeCheckErrors("""
      import ironmcp.decisions.*
      Confident[StrandsDecider12B, Boolean](true, ModelConfidence.unsafe[StrandsDecider12B](1.0), StrandsDecider12B.high)
    """)
    assert(applyErr.nonEmpty, "Expected Confident.apply outside ironmcp.decisions to fail compilation")

    val newErr = typeCheckErrors("""
      import ironmcp.decisions.*
      new Confident[StrandsDecider12B, Boolean](true, ModelConfidence.unsafe[StrandsDecider12B](1.0), StrandsDecider12B.high)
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
      Uncertain[StrandsDecider12B, Boolean](false, ModelConfidence.unsafe[StrandsDecider12B](0.1), StrandsDecider12B.high)
    """)
    assert(applyErr.nonEmpty, "Expected Uncertain.apply outside ironmcp.decisions to fail compilation")

    val newErr = typeCheckErrors("""
      import ironmcp.decisions.*
      new Uncertain[StrandsDecider12B, Boolean](false, ModelConfidence.unsafe[StrandsDecider12B](0.1), StrandsDecider12B.high)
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
