package ironmcp.laws

import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

/** Reusable algebraic law builders parameterized by explicit `Gen`/`Shrink` (no global `Arbitrary` pollution). */
object AlgebraicLaws:

  private def eqProp[A](lhs: A, rhs: A, eqv: (A, A) => Boolean, label: String): Prop =
    Prop(eqv(lhs, rhs)) :| s"$label: $lhs != $rhs"

  def semigroup[A](name: String, gen: Gen[A], eqv: (A, A) => Boolean = (x: A, y: A) => x == y)(
      combine: (A, A) => A
  )(using Shrink[A]): Laws =
    Laws.of(name)(
      Law(
        "associativity",
        forAll(gen, gen, gen)((a, b, c) =>
          eqProp(combine(combine(a, b), c), combine(a, combine(b, c)), eqv, "(a |+| b) |+| c == a |+| (b |+| c)")
        )
      )
    )

  def monoid[A](name: String, gen: Gen[A], empty: A, eqv: (A, A) => Boolean = (x: A, y: A) => x == y)(
      combine: (A, A) => A
  )(using Shrink[A]): Laws =
    semigroup(name, gen, eqv)(combine) ++ Laws.of(name)(
      Law("left identity", forAll(gen)(a => eqProp(combine(empty, a), a, eqv, "empty |+| a == a"))),
      Law("right identity", forAll(gen)(a => eqProp(combine(a, empty), a, eqv, "a |+| empty == a")))
    )

  def commutativeMonoid[A](name: String, gen: Gen[A], empty: A, eqv: (A, A) => Boolean = (x: A, y: A) => x == y)(
      combine: (A, A) => A
  )(using Shrink[A]): Laws =
    monoid(name, gen, empty, eqv)(combine) ++ Laws.of(name)(
      Law("commutativity", forAll(gen, gen)((a, b) => eqProp(combine(a, b), combine(b, a), eqv, "a |+| b == b |+| a")))
    )

  def boundedMeetSemilattice[A](
      name: String,
      gen: Gen[A],
      top: A,
      bottom: A,
      eqv: (A, A) => Boolean = (x: A, y: A) => x == y
  )(meet: (A, A) => A)(using Shrink[A]): Laws =
    commutativeMonoid(name, gen, top, eqv)(meet) ++ Laws.of(name)(
      Law("idempotence", forAll(gen)(a => eqProp(meet(a, a), a, eqv, "a ∧ a == a"))),
      Law("left bottom absorption", forAll(gen)(a => eqProp(meet(bottom, a), bottom, eqv, "⊥ ∧ a == ⊥"))),
      Law("right bottom absorption", forAll(gen)(a => eqProp(meet(a, bottom), bottom, eqv, "a ∧ ⊥ == ⊥")))
    )

  def boundedJoinSemilattice[A](
      name: String,
      gen: Gen[A],
      bottom: A,
      top: A,
      eqv: (A, A) => Boolean = (x: A, y: A) => x == y
  )(join: (A, A) => A)(using Shrink[A]): Laws =
    commutativeMonoid(name, gen, bottom, eqv)(join) ++ Laws.of(name)(
      Law("idempotence", forAll(gen)(a => eqProp(join(a, a), a, eqv, "a ∨ a == a"))),
      Law("left top absorption", forAll(gen)(a => eqProp(join(top, a), top, eqv, "⊤ ∨ a == ⊤"))),
      Law("right top absorption", forAll(gen)(a => eqProp(join(a, top), top, eqv, "a ∨ ⊤ == ⊤")))
    )

  def roundTrip[A, B](name: String, gen: Gen[A], eqv: (A, A) => Boolean = (x: A, y: A) => x == y)(
      encode: A => B,
      decode: B => Either[Any, A]
  )(using Shrink[A]): Laws =
    Laws.of(name)(
      Law(
        "round-trip",
        forAll(gen) { a =>
          val encoded = encode(a)
          decode(encoded) match
            case Right(back) => eqProp(back, a, eqv, s"decode(encode($a))")
            case Left(err)   => Prop.falsified :| s"decode failed on encoded($a) = $encoded: $err"
        }
      )
    )

  def homomorphism[A, B](name: String, gen: Gen[A], eqvB: (B, B) => Boolean = (x: B, y: B) => x == y)(
      f: A => B,
      opA: (A, A) => A,
      opB: (B, B) => B
  )(using Shrink[A]): Laws =
    Laws.of(name)(
      Law(
        "homomorphism",
        forAll(gen, gen)((x, y) => eqProp(f(opA(x, y)), opB(f(x), f(y)), eqvB, "f(x ⊕ y) == f(x) ⊗ f(y)"))
      )
    )

  def idempotent[A](name: String, gen: Gen[A], eqv: (A, A) => Boolean = (x: A, y: A) => x == y)(
      f: A => A
  )(using Shrink[A]): Laws =
    Laws.of(name)(
      Law("idempotence", forAll(gen)(a => eqProp(f(f(a)), f(a), eqv, "f(f(a)) == f(a)")))
    )

  def monoidAction[S, E](name: String, genS: Gen[S], genEs: Gen[List[E]], eqv: (S, S) => Boolean = (x: S, y: S) => x == y)(
      act: (S, List[E]) => S
  )(using Shrink[S], Shrink[List[E]]): Laws =
    Laws.of(name)(
      Law("empty action identity", forAll(genS)(s => eqProp(act(s, Nil), s, eqv, "act(s, Nil) == s"))),
      Law(
        "action composition",
        forAll(genS, genEs, genEs)((s, xs, ys) =>
          eqProp(act(s, xs ++ ys), act(act(s, xs), ys), eqv, "act(s, xs ++ ys) == act(act(s, xs), ys)")
        )
      )
    )

  def equivalenceRelation[A](
      name: String,
      gen: Gen[A],
      genEquivalent: Option[A => Gen[A]] = None
  )(rel: (A, A) => Boolean)(using Shrink[A]): Laws =
    val tripleGen: Gen[(A, A, A)] = genEquivalent match
      case Some(eqOf) =>
        for
          a <- gen
          b <- Gen.frequency(3 -> eqOf(a), 1 -> gen)
          c <- Gen.frequency(3 -> eqOf(b), 1 -> gen)
        yield (a, b, c)
      case None =>
        for
          a <- gen
          b <- Gen.frequency(1 -> Gen.const(a), 2 -> gen)
          c <- Gen.frequency(1 -> Gen.const(b), 2 -> gen)
        yield (a, b, c)

    val pairGen: Gen[(A, A)] = genEquivalent match
      case Some(eqOf) => gen.flatMap(a => Gen.frequency(2 -> eqOf(a), 2 -> gen).map(b => (a, b)))
      case None       => Gen.zip(gen, gen)

    Laws.of(name)(
      Law("reflexivity", forAll(gen)(a => Prop(rel(a, a)) :| s"rel($a, $a)")),
      Law(
        "symmetry",
        forAll(pairGen) { (a, b) =>
          val ab = rel(a, b)
          val ba = rel(b, a)
          Prop.classify(ab, "related", "unrelated")(Prop(ab == ba) :| s"rel($a, $b)=$ab != rel($b, $a)=$ba")
        }
      ),
      Law(
        "transitivity",
        forAll(tripleGen) { (a, b, c) =>
          val premise = rel(a, b) && rel(b, c)
          Prop.classify(premise, "transitive-hit", "premise-false")(
            if premise then Prop(rel(a, c)) :| s"rel($a, $b) && rel($b, $c) but !rel($a, $c)"
            else Prop.passed
          )
        },
        coverage = List(Coverage.hit("transitive-hit"))
      )
    )
