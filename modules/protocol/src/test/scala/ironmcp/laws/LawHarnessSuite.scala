package ironmcp.laws

import io.circe.{Json, JsonObject}
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

/** Self-tests verifying the pure ScalaCheck law harness on JVM, Scala Native, and Scala.js. */
class LawHarnessSuite extends LawSuite:

  private val smallInt: Gen[Int] = Gen.choose(-50, 50)
  private val smallSet: Gen[Set[Int]] =
    Gen.choose(0, 6).flatMap(n => Gen.listOfN(n, Gen.choose(0, 5))).map(_.toSet)

  checkLaws(
    Laws.combine("harness algebraic laws")(
      AlgebraicLaws.commutativeMonoid("Int addition", smallInt, 0)(_ + _),
      AlgebraicLaws.boundedMeetSemilattice("Set intersection", smallSet, top = (0 to 5).toSet, bottom = Set.empty)(_ & _),
      AlgebraicLaws.boundedJoinSemilattice("Set union", smallSet, bottom = Set.empty, top = (0 to 5).toSet)(_ | _),
      AlgebraicLaws.roundTrip[Int, String]("Int decimal", smallInt)(_.toString, s => s.toIntOption.toRight("nan")),
      AlgebraicLaws.homomorphism("List length", Gen.listOfN(4, smallInt))(_.size, _ ++ _, _ + _),
      AlgebraicLaws.idempotent("Int abs", smallInt)(math.abs),
      AlgebraicLaws.monoidAction("Int fold", smallInt, Gen.listOfN(5, smallInt))((s, es) => es.foldLeft(s)(_ + _)),
      AlgebraicLaws.equivalenceRelation("Int mod 4", smallInt, Some(a => Gen.choose(-5, 5).map(k => a + k * 4)))((a, b) =>
        math.floorMod(a, 4) == math.floorMod(b, 4)
      )
    )
  )

  propertyWithCoverage(
    "GenUtil.tiered hits boundary, near-miss, and arbitrary distributions",
    Coverage.atLeast("zero", 0.05),
    Coverage.atLeast("positive", 0.15),
    Coverage.atLeast("negative", 0.15)
  ):
    val g = GenUtil.tiered(Gen.oneOf(-1, 0, 1), Gen.choose(-3, 3), smallInt)
    forAll(g) { n =>
      Prop.classify(n == 0, "zero")(
        Prop.classify(n > 0, "positive")(
          Prop.classify(n < 0, "negative")(Prop(n >= -50 && n <= 50))
        )
      )
    }

  propertyWithCoverage("GenUtil.chunkSplits reconstructs exact bytes across arbitrary partitions", Coverage.hit("empty-chunk")):
    val genBytes = Gen.choose(0, 24).flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue))).map(_.toArray)
    forAll(genBytes.flatMap(bs => GenUtil.chunkSplits(bs).map(cs => (bs, cs)))) { (bs, chunks) =>
      val rejoined = chunks.foldLeft(Array.emptyByteArray)(_ ++ _)
      Prop.classify(chunks.exists(_.isEmpty), "empty-chunk")(
        Prop(java.util.Arrays.equals(rejoined, bs)) :| "chunkSplits changed byte content"
      )
    }

  test("GenUtil.canarySecret, permutedJsonObject, and Shrink helpers preserve invariants"):
    val secret = GenUtil.canarySecret.sample.getOrElse(fail("canarySecret did not produce a sample"))
    assert(secret.startsWith("ironmcp_canary_"))
    assert(secret.length >= 43)

    val obj  = JsonObject("a" -> Json.fromInt(1), "b" -> Json.fromString("x"), "c" -> Json.True)
    val perm = GenUtil.permutedJsonObject(obj).sample.getOrElse(fail("permutedJsonObject did not produce a sample"))
    assertEquals(perm.toMap, obj.toMap)

    val shrunkNonEmpty = Shrink.shrink("hello")(using GenUtil.shrinkNonEmptyString).toList
    assert(shrunkNonEmpty.nonEmpty)
    assert(shrunkNonEmpty.forall(_.nonEmpty))

    val shrunkJson = Shrink.shrink(Json.obj("a" -> Json.arr(Json.fromInt(10), Json.fromInt(20))))(using GenUtil.shrinkJson).toList
    assert(shrunkJson.contains(Json.obj()))

  assertLawRejects(
    "assertLawRejects catches a broken non-associative mutant",
    AlgebraicLaws.semigroup("Int subtraction", smallInt)(_ - _).laws.head.prop
  )

  test("LawSuite fails loudly when Coverage gate is not met"):
    val prop = forAll(Gen.const(1))(n => Prop.classify(n < 0, "impossible")(Prop(n == 1)))
    val err = intercept[AssertionError] {
      runCheckedProp(prop, List(Coverage.atLeast("impossible", 0.10)), lawParameters(scale = 0.2))
    }
    assert(err.getMessage.contains("Vacuous property"), err.getMessage)
    assert(err.getMessage.contains("IRON_MCP_PROP_SEED="), err.getMessage)
