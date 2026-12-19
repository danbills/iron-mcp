package ironmcp

import io.circe.{Encoder, Json}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.schema.JsonSchemaOf
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

/** The derived JSON Schema says what the Iron type says.
  *
  * A model or a form reads the schema; the server enforces the type. Where they disagree, a client either cannot
  * send a value the tool would take, or (worse for a tool author's intent) is told a value is fine that the tool
  * then refuses. Each property here feeds the same values to the Iron constraint and to a JSON Schema validator for
  * the keywords the macro emits ([[SchemaPropertySuite.validate]]) and requires the two to agree.
  *
  * Where they knowingly do not (see the `.fail` properties at the end), the property documents the gap and turns red
  * once it is closed, so the expectation can be flipped.
  */
class SchemaPropertySuite extends ScalaCheckSuite:
  import SchemaPropertySuite.validate

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(300)

  private inline def schemaOf[A](using s: JsonSchemaOf[A]): Json = s.schema

  /** Mostly near the bounds under test, sometimes anywhere. */
  private val ints: Gen[Int]       = Gen.frequency(4 -> Gen.choose(-20, 20), 1 -> Gen.choose(Int.MinValue, Int.MaxValue))
  private val doubles: Gen[Double] = Gen.frequency(4 -> Gen.choose(-2.0, 2.0), 1 -> Gen.oneOf(0.0, -0.0, 1.0, -1.0))

  /** BMP text without surrogates, where String.length and JSON Schema's code point count agree. */
  private val bmpStrings: Gen[String] =
    Gen.choose(0, 12).flatMap(n => Gen.listOfN(n, Gen.frequency(4 -> Gen.choose('A', 'Z'), 2 -> Gen.choose('a', 'z'),
      1 -> Gen.choose('0', '9'), 1 -> Gen.oneOf(' ', '-', 'é', '中')))).map(_.mkString)

  property("Interval.Closed: minimum and maximum agree with the constraint"):
    val schema = schemaOf[Int :| Interval.Closed[-5, 10]]
    forAll(ints)(n => assertEquals(validate(schema, n.asJson), n.refineEither[Interval.Closed[-5, 10]].isRight, n))

  property("Interval.Open: the bounds are exclusive in both"):
    val schema = schemaOf[Int :| Interval.Open[-5, 10]]
    forAll(ints)(n => assertEquals(validate(schema, n.asJson), n.refineEither[Interval.Open[-5, 10]].isRight, n))

  property("Greater and Less are exclusive; GreaterEqual and LessEqual inclusive"):
    val gt = schemaOf[Int :| Greater[3]]
    val lt = schemaOf[Int :| Less[3]]
    val ge = schemaOf[Int :| GreaterEqual[3]]
    val le = schemaOf[Int :| LessEqual[3]]
    forAll(ints): n =>
      assertEquals(validate(gt, n.asJson), n.refineEither[Greater[3]].isRight, s"> $n")
      assertEquals(validate(lt, n.asJson), n.refineEither[Less[3]].isRight, s"< $n")
      assertEquals(validate(ge, n.asJson), n.refineEither[GreaterEqual[3]].isRight, s">= $n")
      assertEquals(validate(le, n.asJson), n.refineEither[LessEqual[3]].isRight, s"<= $n")

  property("Positive, Negative and their Or-with-zero forms on Long"):
    val pos  = schemaOf[Long :| Positive]
    val neg  = schemaOf[Long :| Negative]
    val pos0 = schemaOf[Long :| Positive0]
    forAll(ints.map(_.toLong)): n =>
      assertEquals(validate(pos, n.asJson), n.refineEither[Positive].isRight, s"pos $n")
      assertEquals(validate(neg, n.asJson), n.refineEither[Negative].isRight, s"neg $n")
      assertEquals(validate(pos0, n.asJson), n.refineEither[Positive0].isRight, s"pos0 $n")

  property("Double bounds, closed and open"):
    val closed = schemaOf[Double :| Interval.Closed[0.0, 1.0]]
    val open   = schemaOf[Double :| Interval.Open[0.0, 1.0]]
    forAll(doubles): d =>
      assertEquals(validate(closed, d.asJson), d.refineEither[Interval.Closed[0.0, 1.0]].isRight, s"[$d]")
      assertEquals(validate(open, d.asJson), d.refineEither[Interval.Open[0.0, 1.0]].isRight, s"($d)")

  property("MinLength, MaxLength, FixedLength and Not[Empty] on strings"):
    val min   = schemaOf[String :| MinLength[2]]
    val max   = schemaOf[String :| MaxLength[5]]
    val fixed = schemaOf[String :| FixedLength[3]]
    val ne    = schemaOf[String :| Not[Empty]]
    forAll(bmpStrings): s =>
      assertEquals(validate(min, s.asJson), s.refineEither[MinLength[2]].isRight, s"min '$s'")
      assertEquals(validate(max, s.asJson), s.refineEither[MaxLength[5]].isRight, s"max '$s'")
      assertEquals(validate(fixed, s.asJson), s.refineEither[FixedLength[3]].isRight, s"fixed '$s'")
      assertEquals(validate(ne, s.asJson), s.refineEither[Not[Empty]].isRight, s"nonEmpty '$s'")

  property("an anchored Match pattern agrees with the constraint"):
    val schema = schemaOf[String :| Match["^[A-Z]{3}$"]]
    forAll(bmpStrings)(s => assertEquals(validate(schema, s.asJson), s.refineEither[Match["^[A-Z]{3}$"]].isRight, s))

  property("collection length constraints become minItems and maxItems that agree with the constraint"):
    val schema = schemaOf[List[Int] :| (MinLength[2] & MaxLength[4])]
    forAll(Gen.choose(0, 7).flatMap(Gen.listOfN(_, ints))): xs =>
      assertEquals(validate(schema, xs.asJson), xs.refineEither[MinLength[2] & MaxLength[4]].isRight, xs)

  import SchemaPropertySuite.Booking

  private val bookings: Gen[Booking] =
    for
      guest  <- bmpStrings.suchThat(_.nonEmpty).map(_.refineUnsafe[Not[Empty]])
      nights <- Gen.choose(1, 14).map(_.refineUnsafe[Interval.Closed[1, 14]])
      room   <- Gen.listOfN(3, Gen.choose('A', 'Z')).map(_.mkString.refineUnsafe[Match["^[A-Z]{3}$"]])
      notes  <- Gen.option(bmpStrings)
      tags   <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, bmpStrings.suchThat(_.nonEmpty).map(_.refineUnsafe[Not[Empty]])))
    yield Booking(guest, nights, room, notes, tags)

  property("every value of a case class, as circe writes it, validates against its derived schema"):
    val schema = schemaOf[Booking]
    forAll(bookings)(b => assert(validate(schema, b.asJson.deepDropNullValues), b.asJson.noSpaces))

  property("and against the strict form, nulls and all"):
    val schema = JsonSchemaOf.strict(schemaOf[Booking])
    forAll(bookings)(b => assert(validate(schema, b.asJson), b.asJson.noSpaces))

  property("a case class missing a required field, or with a field out of range, does not validate"):
    val schema = schemaOf[Booking]
    forAll(bookings, Gen.oneOf("guest", "nights", "room"), Gen.choose(15, 1000)): (b, field, nights) =>
      val obj = b.asJson.deepDropNullValues
      assert(!validate(schema, obj.mapObject(_.remove(field))), s"without $field")
      assert(!validate(schema, obj.mapObject(_.add("nights", nights.asJson))), s"nights = $nights")

  // Known gaps between the schema and the type. Each is `.fail`: it is expected to find a counterexample today.

  property("KNOWN GAP: MaxLength counts UTF-16 units, JSON Schema counts code points".fail):
    val schema = schemaOf[String :| MaxLength[3]]
    forAll(Gen.choose(0, 4).map("😀" * _)): s =>
      assertEquals(validate(schema, s.asJson), s.refineEither[MaxLength[3]].isRight, s)

  property("KNOWN GAP: an unanchored Match is a full match in Iron but a search in JSON Schema".fail):
    val schema = schemaOf[String :| Match["[A-Z]{3}"]]
    forAll(bmpStrings)(s => assertEquals(validate(schema, s.asJson), s.refineEither[Match["[A-Z]{3}"]].isRight, s))

object SchemaPropertySuite:

  final case class Booking(
      guest: String :| Not[Empty],
      nights: Int :| Interval.Closed[1, 14],
      room: String :| Match["^[A-Z]{3}$"],
      notes: Option[String],
      tags: List[String :| Not[Empty]]
  ) derives JsonSchemaOf

  object Booking:
    given Encoder[Booking] = Encoder.derived

  /** A JSON Schema (2020-12) validator for exactly the keywords the schema macro and [[JsonSchemaOf.strict]] emit:
    * `type`, `properties`, `required`, `additionalProperties`, `items`, `anyOf`, `oneOf`, `const`, `enum`,
    * numeric bounds, length and item counts (in code points, as the specification says), and `pattern` (a search,
    * as the specification says). Annotations (`description`, `title`, `default`, `format`) do not constrain.
    * An unknown keyword fails loudly, so a new keyword cannot be silently treated as always-true.
    */
  def validate(schema: Json, value: Json): Boolean =
    schema.asObject.forall(_.toList.forall((key, arg) => keyword(key, arg, value, schema)))

  private val annotations = Set("description", "title", "default", "format", "examples")

  private def keyword(key: String, arg: Json, value: Json, schema: Json): Boolean = key match
    case "type" => arg.asString.forall(hasType(_, value))
    case "properties" =>
      value.asObject.forall(obj =>
        arg.asObject.forall(_.toList.forall((name, sub) => obj(name).forall(validate(sub, _)))))
    case "required" =>
      value.asObject.forall(obj => arg.asArray.forall(_.flatMap(_.asString).forall(obj.contains)))
    case "additionalProperties" =>
      val declared = schema.hcursor.downField("properties").keys.fold(Set.empty[String])(_.toSet)
      value.asObject.forall(_.toList.filterNot((k, _) => declared(k)).forall((_, v) =>
        if arg.isBoolean then arg.asBoolean.contains(true) else validate(arg, v)))
    case "items"     => value.asArray.forall(_.forall(validate(arg, _)))
    case "anyOf"     => arg.asArray.exists(_.exists(validate(_, value)))
    case "oneOf"     => arg.asArray.exists(_.count(validate(_, value)) == 1)
    case "const"     => value == arg
    case "enum"      => arg.asArray.exists(_.contains(value))
    case "minimum"          => number(value, arg)((v, a) => v >= a)
    case "maximum"          => number(value, arg)((v, a) => v <= a)
    case "exclusiveMinimum" => number(value, arg)((v, a) => v > a)
    case "exclusiveMaximum" => number(value, arg)((v, a) => v < a)
    case "minLength" => value.asString.forall(s => count(arg).forall(codePoints(s) >= _))
    case "maxLength" => value.asString.forall(s => count(arg).forall(codePoints(s) <= _))
    case "minItems"  => value.asArray.forall(xs => count(arg).forall(xs.size >= _))
    case "maxItems"  => value.asArray.forall(xs => count(arg).forall(xs.size <= _))
    case "pattern"   => value.asString.forall(s => arg.asString.forall(p => p.r.findFirstIn(s).isDefined))
    case other if annotations(other) => true
    case other => throw new IllegalArgumentException(s"validator does not know keyword '$other' in ${schema.noSpaces}")

  private def hasType(name: String, value: Json): Boolean = name match
    case "object"  => value.isObject
    case "array"   => value.isArray
    case "string"  => value.isString
    case "boolean" => value.isBoolean
    case "null"    => value.isNull
    case "number"  => value.isNumber
    case "integer" => value.asNumber.flatMap(_.toBigDecimal).exists(_.isWhole)
    case _         => false

  private def number(value: Json, arg: Json)(ok: (BigDecimal, BigDecimal) => Boolean): Boolean =
    value.asNumber.flatMap(_.toBigDecimal).forall(v => arg.asNumber.flatMap(_.toBigDecimal).exists(ok(v, _)))

  private def count(arg: Json): Option[Int] = arg.asNumber.flatMap(_.toInt)

  private def codePoints(s: String): Int = s.codePointCount(0, s.length)
