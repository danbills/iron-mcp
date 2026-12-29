package ironmcp.laws

import io.circe.{Json, JsonObject}
import org.scalacheck.{Gen, Shrink}

import scala.util.Random

/** Cross-platform generator and invariant-preserving shrink helpers (JVM, Scala Native, Scala.js). */
object GenUtil:

  /** Combines exact boundary cases, valid+near-miss mutations, and general arbitrary values (`3:3:4`). */
  def tiered[A](boundary: Gen[A], nearMiss: Gen[A], arbitrary: Gen[A]): Gen[A] =
    Gen.frequency(3 -> boundary, 3 -> nearMiss, 4 -> arbitrary)

  val boundaryInts: Gen[Int] =
    Gen.oneOf(Int.MinValue, Int.MinValue + 1, -1, 0, 1, Int.MaxValue - 1, Int.MaxValue)

  private val JsMaxSafeInt: Long = (1L << 53) - 1

  def boundaryLongs(portable: Boolean = false): Gen[Long] =
    if portable then Gen.oneOf(-JsMaxSafeInt, -JsMaxSafeInt + 1, -1L, 0L, 1L, JsMaxSafeInt - 1, JsMaxSafeInt)
    else Gen.oneOf(Long.MinValue, Long.MinValue + 1, Int.MinValue.toLong, -1L, 0L, 1L, Int.MaxValue.toLong, Long.MaxValue - 1, Long.MaxValue)

  /** Arbitrary partitions of `bytes` into chunks: single chunk, 1-byte chunks, random slices, and empty chunks. */
  def chunkSplits(bytes: Array[Byte]): Gen[List[Array[Byte]]] =
    if bytes.isEmpty then
      Gen.oneOf(Gen.const(Nil), Gen.const(List(Array.emptyByteArray)), Gen.const(List(Array.emptyByteArray, Array.emptyByteArray)))
    else
      val singleChunk = Gen.const(List(bytes.clone()))
      val oneByte     = Gen.const(bytes.toList.map(b => Array(b)))
      val randomCuts =
        for
          n    <- Gen.choose(1, math.min(bytes.length, 16))
          cuts <- Gen.listOfN(n, Gen.choose(0, bytes.length)).map(cs => (0 :: bytes.length :: cs).distinct.sorted)
          raw   = cuts.sliding(2).collect { case List(a, b) => bytes.slice(a, b) }.toList
          pad  <- Gen.oneOf(false, true)
        yield
          if pad then Array.emptyByteArray :: raw.flatMap(c => List(c, Array.emptyByteArray))
          else raw
      Gen.frequency(1 -> singleChunk, 2 -> oneByte, 5 -> randomCuts)

  private val urlSafeAlphabet: IndexedSeq[Char] =
    (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ Seq('-', '_')).toIndexedSeq

  /** High-entropy canary strings for information-flow non-leakage laws (cannot collide with static error text). */
  val canarySecret: Gen[String] =
    Gen.listOfN(28, Gen.oneOf(urlSafeAlphabet)).map(chars => "ironmcp_canary_" + chars.mkString)

  /** Deterministically permutes the top-level keys of a `JsonObject` using a ScalaCheck-generated seed. */
  def permutedJsonObject(obj: JsonObject): Gen[JsonObject] =
    Gen.long.map { seed =>
      val fields = obj.toList
      JsonObject.fromIterable(new Random(seed).shuffle(fields))
    }

  /** Recursively permutes all object keys inside `json`. */
  def permutedJson(json: Json): Gen[Json] =
    Gen.long.map { seed =>
      val rng = new Random(seed)
      def go(j: Json): Json =
        j.fold(
          jsonNull = Json.Null,
          jsonBoolean = Json.fromBoolean,
          jsonNumber = Json.fromJsonNumber,
          jsonString = Json.fromString,
          jsonArray = arr => Json.fromValues(arr.map(go)),
          jsonObject = obj => Json.fromFields(rng.shuffle(obj.toList.map((k, v) => k -> go(v))))
        )
      go(json)
    }

  /** Filters a `Shrink[A]` so shrunken candidates always satisfy `pred`. */
  def shrinkFiltered[A](pred: A => Boolean)(using base: Shrink[A]): Shrink[A] =
    Shrink.withLazyList[A](a => Shrink.shrink(a)(using base).to(LazyList).filter(pred))

  /** Lifts a `Shrink[A]` to a refined/validated type `B`, keeping only shrunken candidates that still validate. */
  def shrinkRefined[A, B](from: A => Either[Any, B], to: B => A)(using base: Shrink[A]): Shrink[B] =
    Shrink.withLazyList[B](b => Shrink.shrink(to(b))(using base).to(LazyList).flatMap(a => from(a).toOption))

  /** Shrinks non-empty strings without ever shrinking to `""`. */
  val shrinkNonEmptyString: Shrink[String] = shrinkFiltered[String](_.nonEmpty)

  /** Shrinks non-empty lists without ever shrinking to `Nil`. */
  def shrinkNonEmptyList[A](using elemShrink: Shrink[A]): Shrink[List[A]] =
    given Shrink[List[A]] = Shrink.shrinkContainer[List, A]
    shrinkFiltered[List[A]](_.nonEmpty)

  /** Structural shrinker for Circe `Json`: shrinks nested arrays/objects, drops elements/fields, and simplifies leaves. */
  given shrinkJson: Shrink[Json] = Shrink.withLazyList[Json] { json =>
    json.fold(
      jsonNull = LazyList.empty,
      jsonBoolean = b => if b then LazyList(Json.False) else LazyList.empty,
      jsonNumber = n =>
        val zero = LazyList(Json.fromInt(0)).filter(_ != json)
        val shrunkLong = n.toLong.fold(LazyList.empty[Json])(l =>
          Shrink.shrink(l).to(LazyList).map(Json.fromLong).filter(_ != json)
        )
        zero #::: shrunkLong,
      jsonString = s => Shrink.shrink(s).to(LazyList).map(Json.fromString),
      jsonArray = arr =>
        val empty     = if arr.isEmpty then LazyList.empty else LazyList(Json.arr())
        val dropOne   = arr.indices.to(LazyList).map(i => Json.fromValues(arr.patch(i, Nil, 1)))
        val shrinkOne = arr.indices.to(LazyList).flatMap(i =>
          Shrink.shrink(arr(i))(using shrinkJson).to(LazyList).map(v => Json.fromValues(arr.updated(i, v)))
        )
        empty #::: dropOne #::: shrinkOne,
      jsonObject = obj =>
        val list      = obj.toList
        val empty     = if list.isEmpty then LazyList.empty else LazyList(Json.obj())
        val dropField = list.indices.to(LazyList).map(i => Json.fromFields(list.patch(i, Nil, 1)))
        val shrinkVal = list.indices.to(LazyList).flatMap { i =>
          val (k, v) = list(i)
          Shrink.shrink(v)(using shrinkJson).to(LazyList).map(v2 => Json.fromFields(list.updated(i, k -> v2)))
        }
        empty #::: dropField #::: shrinkVal
    )
  }
