package ironmcp

import io.circe.Json
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import munit.FunSuite

class SchemaSuite extends FunSuite:

  final case class Greet(name: NonEmptyString, times: Int :| Interval.Closed[1, 10]) derives JsonSchemaOf

  test("the schema is derived from the Iron constraints, not written by hand"):
    val schema = summon[JsonSchemaOf[Greet]].schema
    val name   = schema.hcursor.downField("properties").downField("name")
    val times  = schema.hcursor.downField("properties").downField("times")

    assertEquals(schema.hcursor.get[String]("type"), Right("object"))
    assertEquals(name.get[String]("type"), Right("string"))
    assertEquals(name.get[Int]("minLength"), Right(1))          // from Not[Empty]
    assertEquals(times.get[String]("type"), Right("integer"))
    assertEquals(times.get[Int]("minimum"), Right(1))            // from Interval.Closed
    assertEquals(times.get[Int]("maximum"), Right(10))
    assertEquals(schema.hcursor.get[List[String]]("required"), Right(List("name", "times")))

  final case class WithOptional(required: NonEmptyString, note: Option[String]) derives JsonSchemaOf

  test("only Option makes a field optional"):
    val schema = summon[JsonSchemaOf[WithOptional]].schema
    assertEquals(schema.hcursor.get[List[String]]("required"), Right(List("required")))
    assertEquals(
      schema.hcursor.downField("properties").downField("note").get[String]("type"),
      Right("string")
    )

  final case class Bounded(
      port: Int :| Interval.Closed[1, 65535],
      ratio: Double :| GreaterEqual[0.0],
      code: String :| Match["^[A-Z]{3}$"],
      tags: List[NonEmptyString]
  ) derives JsonSchemaOf

  test("each constraint shape maps to its JSON Schema keyword"):
    val properties = summon[JsonSchemaOf[Bounded]].schema.hcursor.downField("properties")
    assertEquals(properties.downField("port").get[Int]("maximum"), Right(65535))
    assertEquals(properties.downField("ratio").get[Double]("minimum"), Right(0.0))
    assertEquals(properties.downField("code").get[String]("pattern"), Right("^[A-Z]{3}$"))
    assertEquals(properties.downField("tags").get[String]("type"), Right("array"))
    assertEquals(
      properties.downField("tags").downField("items").get[Int]("minLength"),
      Right(1)
    )

  final case class Lengthy(short: String :| MinLength[2], capped: String :| MaxLength[8]) derives JsonSchemaOf

  test("Length constraints become length keywords, not numeric ones"):
    val properties = summon[JsonSchemaOf[Lengthy]].schema.hcursor.downField("properties")
    assertEquals(properties.downField("short").get[Int]("minLength"), Right(2))
    assertEquals(properties.downField("capped").get[Int]("maxLength"), Right(8))
    assertEquals(properties.downField("short").get[Int]("minimum").isLeft, true)
    assertEquals(properties.downField("short").get[Int]("minItems").isLeft, true)
    assertEquals(properties.downField("capped").get[Int]("maxItems").isLeft, true)

  final case class CollectionBounds(
      nonEmptyList: List[NonEmptyString] :| Not[Empty],
      boundedList: List[Int] :| (MinLength[2] & MaxLength[5]),
      fixedList: List[Int] :| FixedLength[3],
      openList: List[Int] :| Length[Interval.Open[1, 5]],
      nonEmptySeq: Seq[String] :| Not[Empty],
      minVec: Vector[Int] :| MinLength[2],
      maxSet: Set[String] :| MaxLength[4],
      nonEmptyArray: Array[Int] :| Not[Empty]
  ) derives JsonSchemaOf

  test("Not[Empty] and Length constraints on collections emit minItems/maxItems, not minLength/maxLength"):
    val props = summon[JsonSchemaOf[CollectionBounds]].schema.hcursor.downField("properties")

    val nonEmptyList = props.downField("nonEmptyList")
    assertEquals(nonEmptyList.get[String]("type"), Right("array"))
    assertEquals(nonEmptyList.get[Int]("minItems"), Right(1))
    assert(nonEmptyList.get[Int]("minLength").isLeft)
    assertEquals(nonEmptyList.downField("items").get[Int]("minLength"), Right(1))
    assert(nonEmptyList.downField("items").get[Int]("minItems").isLeft)

    val boundedList = props.downField("boundedList")
    assertEquals(boundedList.get[Int]("minItems"), Right(2))
    assertEquals(boundedList.get[Int]("maxItems"), Right(5))
    assert(boundedList.get[Int]("minLength").isLeft)
    assert(boundedList.get[Int]("maxLength").isLeft)

    val fixedList = props.downField("fixedList")
    assertEquals(fixedList.get[Int]("minItems"), Right(3))
    assertEquals(fixedList.get[Int]("maxItems"), Right(3))
    assert(fixedList.get[Int]("minLength").isLeft)

    val openList = props.downField("openList")
    assertEquals(openList.get[Int]("minItems"), Right(2))
    assertEquals(openList.get[Int]("maxItems"), Right(4))

    assertEquals(props.downField("nonEmptySeq").get[Int]("minItems"), Right(1))
    assert(props.downField("nonEmptySeq").get[Int]("minLength").isLeft)
    assertEquals(props.downField("minVec").get[Int]("minItems"), Right(2))
    assert(props.downField("minVec").get[Int]("minLength").isLeft)
    assertEquals(props.downField("maxSet").get[Int]("maxItems"), Right(4))
    assert(props.downField("maxSet").get[Int]("maxLength").isLeft)
    assertEquals(props.downField("nonEmptyArray").get[Int]("minItems"), Right(1))
    assert(props.downField("nonEmptyArray").get[Int]("minLength").isLeft)

  final case class Exotic(value: Int :| Multiple[7]) derives JsonSchemaOf

  test("a constraint with no schema reading degrades quietly, still enforced"):
    val property = summon[JsonSchemaOf[Exotic]].schema.hcursor.downField("properties").downField("value")
    assertEquals(property.get[String]("type"), Right("integer"))
    // Multiple[7] has no keyword here, but the decoder still rejects 8:
    assertEquals(Json.fromInt(8).as[Int :| Multiple[7]].isLeft, true)
    assertEquals(Json.fromInt(14).as[Int :| Multiple[7]].isRight, true)

  type Recipient = String :| (Not[Empty] DescribedAs "Who to greet")
  type Repeats   = Int :| (Interval.Closed[1, 10] DescribedAs "How many times to repeat")

  final case class Described(name: Recipient, times: Repeats) derives JsonSchemaOf

  test("a DescribedAs on the type becomes the field description"):
    val properties = summon[JsonSchemaOf[Described]].schema.hcursor.downField("properties")
    assertEquals(properties.downField("name").get[String]("description"), Right("Who to greet"))
    assertEquals(properties.downField("times").get[String]("description"), Right("How many times to repeat"))

  test("a description does not displace the constraint keywords"):
    val times = summon[JsonSchemaOf[Described]].schema.hcursor.downField("properties").downField("times")
    assertEquals(times.get[Int]("minimum"), Right(1))
    assertEquals(times.get[Int]("maximum"), Right(10))
    assertEquals(times.get[String]("type"), Right("integer"))

  final case class Undescribed(name: NonEmptyString) derives JsonSchemaOf

  test("Iron's internal messages on nested aliases do not leak as descriptions"):
    // NonEmptyString is Not[Empty]; Empty is a DescribedAs("Should be empty")
    // one level down, and must not surface as the field's description.
    val name = summon[JsonSchemaOf[Undescribed]].schema.hcursor.downField("properties").downField("name")
    assertEquals(name.get[String]("description").isLeft, true)
    assertEquals(name.get[Int]("minLength"), Right(1))

  final case class BareInterval(times: Int :| Interval.Closed[1, 10]) derives JsonSchemaOf

  test("a bare Iron alias contributes its own message as the description"):
    // Accepted behaviour, not an accident: the outermost DescribedAs here is
    // Iron's, and its message is a true description of the constraint.
    val times = summon[JsonSchemaOf[BareInterval]].schema.hcursor.downField("properties").downField("times")
    assertEquals(times.get[String]("description"), Right("Should be included in [1, 10]"))

class AnnotationSchemaSuite extends munit.FunSuite:
  import io.github.iltotore.iron.*
  import io.github.iltotore.iron.constraint.all.*
  import ironmcp.schema.{Default, Format, JsonSchemaOf, Titled}

  final case class Search(
      checkIn: String :| ((Format["date"] & Match["^\\d{4}-\\d{2}-\\d{2}$"]) DescribedAs "Check-in date."),
      nights: Option[Int :| (Interval.Closed[1, 30] & Default[1])],
      label: String :| (Titled["Label"] & Default["none"])
  ) derives JsonSchemaOf

  final case class Tune(
      abc: Option[String :| (Default["X:1\nK:C\tC D \"E\" \\ F"] DescribedAs "ABC notation:\nrendered, then played.")] = None
  ) derives JsonSchemaOf

  test("a default or description with newlines, tabs, quotes and backslashes keeps every keyword"):
    val tune = summon[JsonSchemaOf[Tune]].schema.hcursor.downField("properties").downField("abc")
    assertEquals(tune.get[String]("default"), Right("X:1\nK:C\tC D \"E\" \\ F"))
    assertEquals(tune.get[String]("description"), Right("ABC notation:\nrendered, then played."))
    assertEquals(tune.get[String]("type"), Right("string"))

  test("Format, Default and Titled add their keywords and nothing else"):
    val props = summon[JsonSchemaOf[Search]].schema.hcursor.downField("properties")
    assertEquals(props.downField("checkIn").get[String]("format"), Right("date"))
    assertEquals(props.downField("checkIn").get[String]("description"), Right("Check-in date."))
    assertEquals(props.downField("nights").get[Int]("default"), Right(1))
    assertEquals(props.downField("nights").get[Int]("maximum"), Right(30))
    assertEquals(props.downField("label").get[String]("title"), Right("Label"))
    assertEquals(props.downField("label").get[String]("default"), Right("none"))
