package ironmcp

import io.circe.{Codec, Encoder, Json}
import io.circe.derivation.{Configuration, ConfiguredCodec, ConfiguredEnumCodec}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.laws.{AlgebraicLaws, Coverage, GenUtil, LawSuite}
import ironmcp.schema.{ConfiguredEnumJsonSchemaOf, ConfiguredJsonSchemaOf, Default, Format, JsonSchemaOf, Titled}
import org.scalacheck.{Gen, Prop}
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
class SchemaPropertySuite extends LawSuite:
  import SchemaPropertySuite.{Booking, Port, Shape, validate}
  import SchemaPropertySuite.Discriminated.DiscriminatedEvent
  import SchemaPropertySuite.Strings.Intent

  private inline def schemaOf[A](using s: JsonSchemaOf[A]): Json = s.schema

  private val bothSides: List[Coverage] = List(
    Coverage.atLeast("accepted", 0.15),
    Coverage.atLeast("rejected", 0.15)
  )

  /** Tiered integers: exact boundaries, near-bound integers, and full-range Ints. */
  private val ints: Gen[Int] =
    GenUtil.tiered(
      boundary = Gen.oneOf(Int.MinValue, -6, -5, -4, -1, 0, 1, 2, 3, 4, 5, 6, 9, 10, 11, Int.MaxValue),
      nearMiss = Gen.choose(-12, 16),
      arbitrary = Gen.choose(Int.MinValue, Int.MaxValue)
    )

  /** Longs explicitly spanning outside Int range as well as near 0. */
  private val longs: Gen[Long] =
    GenUtil.tiered(
      boundary = GenUtil.boundaryLongs(portable = true),
      nearMiss = Gen.choose(-20L, 20L),
      arbitrary = Gen.oneOf(
        Gen.choose(Int.MaxValue.toLong + 1L, (1L << 53) - 1),
        Gen.choose(-(1L << 53) + 1, Int.MinValue.toLong - 1L),
        Gen.choose(-1000L, 1000L)
      )
    )

  private val finiteDoubles: Gen[Double] =
    GenUtil.tiered(
      boundary = Gen.oneOf(-1e12, -1.0, -0.0001, -0.0, 0.0, 0.0001, 0.5, 0.9999, 1.0, 1.0001, 1e12),
      nearMiss = Gen.frequency(2 -> Gen.choose(0.0, 1.0), 1 -> Gen.choose(-1.5, 2.5)),
      arbitrary = Gen.choose(-1e9, 1e9)
    )

  /** BMP text without surrogates, where String.length and JSON Schema's code point count agree. */
  private val bmpStrings: Gen[String] =
    Gen.frequency(2 -> Gen.choose(0, 1), 3 -> Gen.choose(2, 5), 2 -> Gen.choose(6, 10)).flatMap(n =>
      Gen.listOfN(
        n,
        Gen.frequency(
          4 -> Gen.choose('A', 'Z'),
          2 -> Gen.choose('a', 'z'),
          1 -> Gen.choose('0', '9'),
          1 -> Gen.oneOf(' ', '-', 'é', '中')
        )
      )
    ).map(_.mkString)

  private val upper3Strings: Gen[String] =
    Gen.frequency(
      4 -> Gen.listOfN(3, Gen.choose('A', 'Z')).map(_.mkString),
      3 -> Gen.oneOf("", "AB", "ABCD", "abC", "A1C", "AAA ", " AAA"),
      3 -> bmpStrings
    )

  propertyWithCoverage("Interval.Closed: minimum and maximum agree with the constraint", bothSides*):
    val schema = schemaOf[Int :| Interval.Closed[-5, 10]]
    forAll(ints): n =>
      val iron = n.refineEither[Interval.Closed[-5, 10]].isRight
      val js   = validate(schema, n.asJson)
      Prop.classify(iron, "accepted", "rejected")(Prop(js == iron) :| s"n=$n schema=$js iron=$iron")

  propertyWithCoverage("Interval.Open: the bounds are exclusive in both", bothSides*):
    val schema = schemaOf[Int :| Interval.Open[-5, 10]]
    forAll(ints): n =>
      val iron = n.refineEither[Interval.Open[-5, 10]].isRight
      val js   = validate(schema, n.asJson)
      Prop.classify(iron, "accepted", "rejected")(Prop(js == iron) :| s"n=$n schema=$js iron=$iron")

  propertyWithCoverage("Greater and Less are exclusive; GreaterEqual and LessEqual inclusive", bothSides*):
    val gt = schemaOf[Int :| Greater[3]]
    val lt = schemaOf[Int :| Less[3]]
    val ge = schemaOf[Int :| GreaterEqual[3]]
    val le = schemaOf[Int :| LessEqual[3]]
    forAll(ints): n =>
      val ironGt = n.refineEither[Greater[3]].isRight
      val ironLt = n.refineEither[Less[3]].isRight
      val ironGe = n.refineEither[GreaterEqual[3]].isRight
      val ironLe = n.refineEither[LessEqual[3]].isRight
      Prop.classify(ironGt, "accepted", "rejected") {
        (Prop(validate(gt, n.asJson) == ironGt) :| s"> $n") &&
        (Prop(validate(lt, n.asJson) == ironLt) :| s"< $n") &&
        (Prop(validate(ge, n.asJson) == ironGe) :| s">= $n") &&
        (Prop(validate(le, n.asJson) == ironLe) :| s"<= $n")
      }

  propertyWithCoverage(
    "Positive, Negative and Positive0 on Long (including outside Int range)",
    Coverage.atLeast("accepted", 0.15),
    Coverage.atLeast("rejected", 0.15),
    Coverage.atLeast("outside-int", 0.20)
  ):
    val pos  = schemaOf[Long :| Positive]
    val neg  = schemaOf[Long :| Negative]
    val pos0 = schemaOf[Long :| Positive0]
    forAll(longs): n =>
      val ironPos  = n.refineEither[Positive].isRight
      val ironNeg  = n.refineEither[Negative].isRight
      val ironPos0 = n.refineEither[Positive0].isRight
      val outsideInt = n < Int.MinValue.toLong || n > Int.MaxValue.toLong
      Prop.classify(ironPos, "accepted", "rejected")(
        Prop.classify(outsideInt, "outside-int") {
          (Prop(validate(pos, n.asJson) == ironPos) :| s"pos $n") &&
          (Prop(validate(neg, n.asJson) == ironNeg) :| s"neg $n") &&
          (Prop(validate(pos0, n.asJson) == ironPos0) :| s"pos0 $n")
        }
      )

  propertyWithCoverage("Double bounds, closed and open, over wide range", bothSides*):
    val closed = schemaOf[Double :| Interval.Closed[0.0, 1.0]]
    val open   = schemaOf[Double :| Interval.Open[0.0, 1.0]]
    forAll(finiteDoubles): d =>
      val ironClosed = d.refineEither[Interval.Closed[0.0, 1.0]].isRight
      val ironOpen   = d.refineEither[Interval.Open[0.0, 1.0]].isRight
      Prop.classify(ironClosed, "accepted", "rejected") {
        (Prop(validate(closed, d.asJson) == ironClosed) :| s"[$d]") &&
        (Prop(validate(open, d.asJson) == ironOpen) :| s"($d)")
      }

  test("non-finite Doubles (NaN, +/-Infinity) encode as Json.Null and are rejected by number schemas"):
    val closed = schemaOf[Double :| Interval.Closed[0.0, 1.0]]
    List(Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity).foreach { d =>
      assertEquals(d.asJson, Json.Null)
      assert(!validate(closed, d.asJson), s"$d should be rejected as null")
    }

  propertyWithCoverage(
    "OrType: matching Greater|StrictEqual and Less|StrictEqual collapse; mismatched OrType is a safe over-approximation",
    Coverage.atLeast("iron-accepted", 0.15),
    Coverage.atLeast("iron-rejected", 0.15)
  ):
    val matchedGe    = schemaOf[Int :| (Greater[5] | StrictEqual[5])]
    val matchedGeRev = schemaOf[Int :| (StrictEqual[5] | Greater[5])]
    val matchedLe    = schemaOf[Int :| (Less[5] | StrictEqual[5])]
    val matchedLeRev = schemaOf[Int :| (StrictEqual[5] | Less[5])]
    val mismatchedGt = schemaOf[Int :| (Greater[5] | StrictEqual[0])]
    val mismatchedLt = schemaOf[Int :| (Less[0] | StrictEqual[5])]
    forAll(ints): n =>
      val ironGe = n.refineEither[Greater[5] | StrictEqual[5]].isRight
      val ironLe = n.refineEither[Less[5] | StrictEqual[5]].isRight
      val ironMisGt = n.refineEither[Greater[5] | StrictEqual[0]].isRight
      val ironMisLt = n.refineEither[Less[0] | StrictEqual[5]].isRight
      Prop.classify(ironMisGt, "iron-accepted", "iron-rejected") {
        // Matched OrType collapses cleanly and agrees exactly with Iron
        (Prop(matchedGe.hcursor.get[Int]("minimum") == Right(5)) :| "matchedGe minimum=5") &&
        (Prop(matchedGeRev.hcursor.get[Int]("minimum") == Right(5)) :| "matchedGeRev minimum=5") &&
        (Prop(matchedLe.hcursor.get[Int]("maximum") == Right(5)) :| "matchedLe maximum=5") &&
        (Prop(matchedLeRev.hcursor.get[Int]("maximum") == Right(5)) :| "matchedLeRev maximum=5") &&
        (Prop(validate(matchedGe, n.asJson) == ironGe) :| s"matchedGe $n") &&
        (Prop(validate(matchedLe, n.asJson) == ironLe) :| s"matchedLe $n") &&
        // Mismatched OrType must NOT emit a wrong minimum/maximum; soundness: iron => schema
        (Prop(mismatchedGt.hcursor.downField("minimum").failed) :| "mismatchedGt has no minimum") &&
        (Prop(mismatchedLt.hcursor.downField("maximum").failed) :| "mismatchedLt has no maximum") &&
        (Prop(!ironMisGt || validate(mismatchedGt, n.asJson)) :| s"soundness mismatchedGt $n") &&
        (Prop(!ironMisLt || validate(mismatchedLt, n.asJson)) :| s"soundness mismatchedLt $n")
      }

  propertyWithCoverage(
    "overlapping AndType keeps the tighter numeric and length bounds regardless of order",
    Coverage.atLeast("accepted", 0.12),
    Coverage.atLeast("rejected", 0.12),
    Coverage.hit("between-bounds", 3)
  ):
    val gt5AndGt1 = schemaOf[Int :| (Greater[5] & Greater[1])]
    val gt1AndGt5 = schemaOf[Int :| (Greater[1] & Greater[5])]
    val lt1AndLt5 = schemaOf[Int :| (Less[1] & Less[5])]
    val lt5AndLt1 = schemaOf[Int :| (Less[5] & Less[1])]
    val min5And2  = schemaOf[String :| (MinLength[5] & MinLength[2])]
    val max2And5  = schemaOf[String :| (MaxLength[2] & MaxLength[5])]
    forAll(ints, bmpStrings): (n, s) =>
      val ironGt = n.refineEither[Greater[5] & Greater[1]].isRight
      val ironLt = n.refineEither[Less[1] & Less[5]].isRight
      val between = n > 1 && n <= 5
      Prop.classify(ironGt, "accepted", "rejected")(
        Prop.classify(between, "between-bounds") {
          (Prop(gt5AndGt1.hcursor.get[Int]("exclusiveMinimum") == Right(5)) :| "gt5&gt1 -> 5") &&
          (Prop(gt1AndGt5.hcursor.get[Int]("exclusiveMinimum") == Right(5)) :| "gt1&gt5 -> 5") &&
          (Prop(lt1AndLt5.hcursor.get[Int]("exclusiveMaximum") == Right(1)) :| "lt1&lt5 -> 1") &&
          (Prop(lt5AndLt1.hcursor.get[Int]("exclusiveMaximum") == Right(1)) :| "lt5&lt1 -> 1") &&
          (Prop(min5And2.hcursor.get[Int]("minLength") == Right(5)) :| "min5&min2 -> 5") &&
          (Prop(max2And5.hcursor.get[Int]("maxLength") == Right(2)) :| "max2&max5 -> 2") &&
          (Prop(validate(gt5AndGt1, n.asJson) == ironGt) :| s"gt5&gt1 $n") &&
          (Prop(validate(lt1AndLt5, n.asJson) == ironLt) :| s"lt1&lt5 $n") &&
          (Prop(validate(min5And2, s.asJson) == s.refineEither[MinLength[5] & MinLength[2]].isRight) :| s"min5&min2 $s") &&
          (Prop(validate(max2And5, s.asJson) == s.refineEither[MaxLength[2] & MaxLength[5]].isRight) :| s"max2&max5 $s")
        }
      )

  propertyWithCoverage(
    "asLength clamps shifted bounds to >= 0 (never emits negative minLength/maxLength)",
    Coverage.atLeast("empty", 0.05),
    Coverage.atLeast("non-empty", 0.50)
  ):
    val lt0 = schemaOf[String :| Length[Less[0]]]
    val lt1 = schemaOf[String :| Length[Less[1]]]
    val gtNeg = schemaOf[String :| Length[Greater[-5]]]
    forAll(Gen.frequency(1 -> Gen.const(""), 4 -> bmpStrings)): s =>
      Prop.classify(s.isEmpty, "empty", "non-empty") {
        (Prop(lt0.hcursor.get[Int]("maxLength").forall(_ >= 0)) :| s"lt0 schema $lt0") &&
        (Prop(lt1.hcursor.get[Int]("maxLength") == Right(0)) :| s"lt1 schema $lt1") &&
        (Prop(gtNeg.hcursor.get[Int]("minLength") == Right(0)) :| s"gtNeg schema $gtNeg") &&
        (Prop(validate(lt1, s.asJson) == s.refineEither[Length[Less[1]]].isRight) :| s"lt1 $s") &&
        (Prop(validate(gtNeg, s.asJson) == s.refineEither[Length[Greater[-5]]].isRight) :| s"gtNeg $s")
      }

  propertyWithCoverage("MinLength, MaxLength, FixedLength and Not[Empty] on strings", bothSides*):
    val min   = schemaOf[String :| MinLength[2]]
    val max   = schemaOf[String :| MaxLength[5]]
    val fixed = schemaOf[String :| FixedLength[3]]
    val ne    = schemaOf[String :| Not[Empty]]
    forAll(bmpStrings): s =>
      val ironMin = s.refineEither[MinLength[2]].isRight
      Prop.classify(ironMin, "accepted", "rejected") {
        (Prop(validate(min, s.asJson) == ironMin) :| s"min '$s'") &&
        (Prop(validate(max, s.asJson) == s.refineEither[MaxLength[5]].isRight) :| s"max '$s'") &&
        (Prop(validate(fixed, s.asJson) == s.refineEither[FixedLength[3]].isRight) :| s"fixed '$s'") &&
        (Prop(validate(ne, s.asJson) == s.refineEither[Not[Empty]].isRight) :| s"nonEmpty '$s'")
      }

  propertyWithCoverage("an anchored Match pattern agrees with the constraint", bothSides*):
    val schema = schemaOf[String :| Match["^[A-Z]{3}$"]]
    forAll(upper3Strings): s =>
      val iron = s.refineEither[Match["^[A-Z]{3}$"]].isRight
      Prop.classify(iron, "accepted", "rejected")(
        Prop(validate(schema, s.asJson) == iron) :| s"pattern on '$s'"
      )

  propertyWithCoverage("collection length constraints become minItems and maxItems that agree with the constraint", bothSides*):
    val schema = schemaOf[List[Int] :| (MinLength[2] & MaxLength[4])]
    forAll(Gen.choose(0, 7).flatMap(Gen.listOfN(_, ints))): xs =>
      val iron = xs.refineEither[MinLength[2] & MaxLength[4]].isRight
      Prop.classify(iron, "accepted", "rejected")(
        Prop(validate(schema, xs.asJson) == iron) :| s"xs=$xs"
      )

  private val bookings: Gen[Booking] =
    for
      guest  <- bmpStrings.suchThat(_.nonEmpty).map(_.refineUnsafe[Not[Empty]])
      nights <- Gen.choose(1, 14).map(_.refineUnsafe[Interval.Closed[1, 14]])
      room   <- Gen.listOfN(3, Gen.choose('A', 'Z')).map(_.mkString.refineUnsafe[Match["^[A-Z]{3}$"]])
      notes  <- Gen.oneOf(Gen.const(None), bmpStrings.map(Some(_)))
      tags   <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, bmpStrings.suchThat(_.nonEmpty).map(_.refineUnsafe[Not[Empty]])))
      port   <- Gen.choose(1, 65535).map(Port.applyUnsafe)
      labels <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, bmpStrings.suchThat(_.nonEmpty))).map(_.toSet)
      meta   <- Gen.choose(0, 3).flatMap(n => Gen.listOfN(n, Gen.zip(bmpStrings.suchThat(_.nonEmpty), ints))).map(_.toMap)
    yield Booking(guest, nights, room, notes, tags, port, labels, meta)

  propertyWithCoverage(
    "every value of a case class (with RefinedType, Set, Map), as circe writes it, validates against its derived schema",
    Coverage.atLeast("has-notes", 0.25),
    Coverage.atLeast("no-notes", 0.25)
  ):
    val schema = schemaOf[Booking]
    forAll(bookings): b =>
      Prop.classify(b.notes.isDefined, "has-notes", "no-notes")(
        Prop(validate(schema, b.asJson.deepDropNullValues)) :| b.asJson.noSpaces
      )

  propertyWithCoverage(
    "and against the strict form, nulls and all",
    Coverage.atLeast("has-notes", 0.25),
    Coverage.atLeast("no-notes", 0.25)
  ):
    val schema = JsonSchemaOf.strict(schemaOf[Booking])
    forAll(bookings): b =>
      Prop.classify(b.notes.isDefined, "has-notes", "no-notes")(
        Prop(validate(schema, b.asJson)) :| b.asJson.noSpaces
      )

  propertyWithCoverage("a case class missing a required field, or with a field out of range, does not validate", Coverage.hit("mutated", 10)):
    val schema = schemaOf[Booking]
    forAll(bookings, Gen.oneOf("guest", "nights", "room", "port"), Gen.choose(15, 1000)): (b, field, nights) =>
      val obj = b.asJson.deepDropNullValues
      Prop.classify(true, "mutated") {
        (Prop(!validate(schema, obj.mapObject(_.remove(field)))) :| s"without $field") &&
        (Prop(!validate(schema, obj.mapObject(_.add("nights", nights.asJson)))) :| s"nights = $nights")
      }

  private val shapes: Gen[Shape] = Gen.oneOf(
    Gen.choose(0.1, 100.0).map(r => Shape.Circle(r.refineUnsafe[Positive])),
    Gen.zip(Gen.choose(0.1, 100.0).map(_.refineUnsafe[Positive]), Gen.option(bmpStrings)).map(Shape.Square.apply)
  )

  private val events: Gen[DiscriminatedEvent] = Gen.oneOf(
    bmpStrings.map(DiscriminatedEvent.Started.apply),
    Gen.zip(bmpStrings, ints).map(DiscriminatedEvent.Finished.apply)
  )

  propertyWithCoverage(
    "derived sums (tagged, discriminated, string enum) validate against both derived and strict schemas",
    Coverage.atLeast("circle", 0.20),
    Coverage.atLeast("square", 0.20),
    Coverage.atLeast("started", 0.20),
    Coverage.atLeast("finished", 0.20)
  ):
    val shapeSchema = schemaOf[Shape]
    val shapeStrict = JsonSchemaOf.strict(shapeSchema)
    val eventSchema = schemaOf[DiscriminatedEvent]
    val eventStrict = JsonSchemaOf.strict(eventSchema)
    val intentSchema = schemaOf[Intent]
    val intentStrict = JsonSchemaOf.strict(intentSchema)
    forAll(shapes, events, Gen.oneOf(Intent.Lookup, Intent.SmallTalk, Intent.Remember)): (s, e, intent) =>
      val sLabel = s match
        case _: Shape.Circle => "circle"
        case _: Shape.Square => "square"
      val eLabel = e match
        case _: DiscriminatedEvent.Started  => "started"
        case _: DiscriminatedEvent.Finished => "finished"
      Prop.classify(true, sLabel)(
        Prop.classify(true, eLabel) {
          (Prop(validate(shapeSchema, s.asJson.deepDropNullValues)) :| s"shape $s") &&
          (Prop(validate(shapeStrict, s.asJson)) :| s"shape strict $s") &&
          (Prop(validate(eventSchema, e.asJson.deepDropNullValues)) :| s"event $e") &&
          (Prop(validate(eventStrict, e.asJson)) :| s"event strict $e") &&
          (Prop(validate(intentSchema, intent.asJson)) :| s"intent $intent") &&
          (Prop(validate(intentStrict, intent.asJson)) :| s"intent strict $intent")
        }
      )

  private val sampleSchemas: Gen[Json] = Gen.oneOf(
    schemaOf[Booking],
    schemaOf[Shape],
    schemaOf[DiscriminatedEvent],
    schemaOf[Intent],
    schemaOf[Map[String, Int :| Positive]],
    schemaOf[List[Option[Shape]]]
  )

  checkLaws(
    AlgebraicLaws.idempotent[Json]("JsonSchemaOf.strict", sampleSchemas)(JsonSchemaOf.strict)
  )

  propertyWithCoverage(
    "JsonSchemaOf.strict closes every object with properties, requires all keys, and eliminates oneOf",
    Coverage.hit("checked", 10)
  ):
    def checkStrictInvariants(s: Json): Boolean =
      s.asObject.forall { obj =>
        val noOneOf = !obj.contains("oneOf")
        val propsOk = obj("properties").flatMap(_.asObject).forall { props =>
          val apFalse = obj("additionalProperties").contains(Json.False)
          val reqSet  = obj("required").flatMap(_.asArray).map(_.flatMap(_.asString).toSet).getOrElse(Set.empty)
          apFalse && reqSet == props.keys.toSet && props.values.forall(checkStrictInvariants)
        }
        val itemsOk = obj("items").forall(checkStrictInvariants)
        val apObjOk = obj("additionalProperties").filter(_.isObject).forall(checkStrictInvariants)
        val anyOfOk = obj("anyOf").flatMap(_.asArray).forall(_.forall(checkStrictInvariants))
        val allOfOk = obj("allOf").flatMap(_.asArray).forall(_.forall(checkStrictInvariants))
        noOneOf && propsOk && itemsOk && apObjOk && anyOfOk && allOfOk
      }

    forAll(sampleSchemas): raw =>
      val s = JsonSchemaOf.strict(raw)
      Prop.classify(true, "checked")(Prop(checkStrictInvariants(s)) :| s.noSpaces)

  test("macro escaping preserves quotes, backslashes, whitespace and control chars in annotations"):
    val desc = schemaOf[String :| ((Not[Empty] & Titled["T\b\f\u0001\u001f"] & Default["a\"b\\c\nd\re\tf"] & Format["fmt\u0000x"]) DescribedAs "line1\nline2\t\"q\"\\b\u0007")]
    assertEquals(desc.hcursor.get[String]("description"), Right("line1\nline2\t\"q\"\\b\u0007"))
    assertEquals(desc.hcursor.get[String]("title"), Right("T\b\f\u0001\u001f"))
    assertEquals(desc.hcursor.get[String]("default"), Right("a\"b\\c\nd\re\tf"))
    assertEquals(desc.hcursor.get[String]("format"), Right("fmt\u0000x"))
    assertEquals(desc.hcursor.get[Int]("minLength"), Right(1))

  // Negative-control mutation checks
  assertLawRejects(
    "mutant: broken Greater schema emitting inclusive minimum is caught",
    forAll(ints) { n =>
      val broken = Json.obj("type" -> Json.fromString("integer"), "minimum" -> Json.fromInt(3))
      Prop(validate(broken, n.asJson) == n.refineEither[Greater[3]].isRight)
    }
  )

  assertLawRejects(
    "mutant: broken strict transform that leaves oneOf is caught",
    forAll(Gen.const(schemaOf[Shape])) { raw =>
      val brokenStrict = raw // forgets to rewrite oneOf -> anyOf
      Prop(brokenStrict.hcursor.downField("oneOf").failed)
    }
  )

  // Known gaps between the schema and the type. Each is `.fail`: it is expected to find a counterexample today.

  property("KNOWN GAP: MaxLength counts UTF-16 units, JSON Schema counts code points".fail):
    val schema = schemaOf[String :| MaxLength[3]]
    forAll(Gen.choose(0, 4).map("😀" * _)): s =>
      assertEquals(validate(schema, s.asJson), s.refineEither[MaxLength[3]].isRight, s)

  property("KNOWN GAP: an unanchored Match is a full match in Iron but a search in JSON Schema".fail):
    val schema = schemaOf[String :| Match["[A-Z]{3}"]]
    forAll(bmpStrings)(s => assertEquals(validate(schema, s.asJson), s.refineEither[Match["[A-Z]{3}"]].isRight, s))

object SchemaPropertySuite:

  type Port = Port.T
  object Port extends RefinedType[Int, Interval.Closed[1, 65535]]

  final case class Booking(
      guest: String :| Not[Empty],
      nights: Int :| Interval.Closed[1, 14],
      room: String :| Match["^[A-Z]{3}$"],
      notes: Option[String],
      tags: List[String :| Not[Empty]],
      port: Port,
      labels: Set[String],
      meta: Map[String, Int]
  ) derives JsonSchemaOf

  object Booking:
    given Encoder[Booking] = Encoder.derived

  enum Shape derives Codec.AsObject, JsonSchemaOf:
    case Circle(radius: Double :| Positive)
    case Square(side: Double :| Positive, label: Option[String])

  object Discriminated:
    given Configuration = Configuration.default.withDiscriminator("kind").withSnakeCaseMemberNames

    enum DiscriminatedEvent derives ConfiguredCodec, ConfiguredJsonSchemaOf:
      case Started(jobId: String)
      case Finished(jobId: String, exitCode: Int)

  object Strings:
    given Configuration = Configuration.default.withSnakeCaseConstructorNames

    enum Intent derives ConfiguredEnumCodec, ConfiguredEnumJsonSchemaOf:
      case Lookup, SmallTalk, Remember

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
