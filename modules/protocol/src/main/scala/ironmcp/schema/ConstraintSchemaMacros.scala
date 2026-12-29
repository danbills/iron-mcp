package ironmcp
package schema

import scala.quoted.*

/** Reads an Iron constraint *type* and returns the JSON Schema keywords it
  * implies, as a JSON string literal baked into the bytecode.
  *
  * This is a macro rather than a set of `given`s because constraints compose
  * with `&`, and Scala cannot decompose an intersection type into two unknowns
  * during implicit search — `ConstraintSchema[A & B]` has infinitely many
  * candidate splits, so the search simply fails. Walking the `TypeRepr`
  * sidesteps that and handles arbitrary nesting for free.
  *
  * It runs entirely at compile time: no reflection survives into the runtime,
  * so Scala Native and GraalVM are unaffected.
  */
private[schema] object ConstraintSchemaMacros:

  def instanceOf[C: Type](using Quotes): Expr[ConstraintSchema[C]] =
    val keywords = Expr(keywordsJson[C](isArray = false))
    '{ ConstraintSchema.fromJson[C]($keywords) }

  def instanceOfFor[A: Type, C: Type](using Quotes): Expr[ConstraintSchemaFor[A, C]] =
    import quotes.reflect.*
    val keywords = Expr(keywordsJson[C](isArray = isArrayType(TypeRepr.of[A])))
    '{ ConstraintSchemaFor.fromJson[A, C]($keywords) }

  private def keywordsJson[C: Type](isArray: Boolean)(using Quotes): String =
    import quotes.reflect.*
    val constraint = TypeRepr.of[C]
    // Only the OUTERMOST DescribedAs becomes the field description. Iron's own
    // aliases are DescribedAs underneath (GreaterEqual carries "Should be
    // greater than or equal to 1"), so reading every level would smear
    // generated constraint prose across every field. Reading only the top
    // means a description appears when someone wrote one -- and a bare
    // `Interval.Closed[1, 10]` still contributes its own readable message,
    // which is true and useful to a model.
    val description = describe(constraint).map(text => "description" -> text).toList
    render(description ++ read(constraint, isArray))

  private def isArrayType(using Quotes)(tpe: quotes.reflect.TypeRepr): Boolean =
    import quotes.reflect.*
    val dealiased = tpe.dealias
    !(dealiased <:< TypeRepr.of[String]) &&
    !(dealiased <:< TypeRepr.of[scala.collection.Map[?, ?]]) &&
    (dealiased <:< TypeRepr.of[IterableOnce[?]] || dealiased.typeSymbol == defn.ArrayClass)

  /** The message on the outermost `DescribedAs`, if there is one. */
  private def describe(using Quotes)(tpe: quotes.reflect.TypeRepr): Option[String] =
    import quotes.reflect.*
    tpe.dealias match
      case AppliedType(constructor, List(_, message)) if constructor.typeSymbol.name == "DescribedAs" =>
        literal(message)
      case _ => None

  /** A tiny JSON writer: the macro cannot lift a `circe.Json`, and pulling
    * circe into the macro's own classpath is not worth it for object literals.
    */
  private def render(keywords: List[(String, String)]): String =
    keywords.map((key, value) => s""""$key":$value""").mkString("{", ",", "}")

  private def read(using Quotes)(tpe: quotes.reflect.TypeRepr, isArray: Boolean): List[(String, String)] =
    import quotes.reflect.*

    tpe.dealias match
      // Conjunction: every keyword on both sides applies.
      case AndType(left, right) =>
        merge(read(left, isArray), read(right, isArray))

      // Iron spells inclusive bounds as `Greater[V] | StrictEqual[V]`.
      case OrType(left, right) =>
        (constraintOf(left), constraintOf(right)) match
          case (Some(("Greater", v1)), Some(("StrictEqual", v2))) if v1 == v2 => List("minimum" -> v1)
          case (Some(("StrictEqual", v1)), Some(("Greater", v2))) if v1 == v2 => List("minimum" -> v2)
          case (Some(("Less", v1)), Some(("StrictEqual", v2))) if v1 == v2    => List("maximum" -> v1)
          case (Some(("StrictEqual", v1)), Some(("Less", v2))) if v1 == v2    => List("maximum" -> v2)
          case _                                                              => Nil

      case AppliedType(constructor, args) =>
        constructor.typeSymbol.name match
          // Iron's human-readable wrapper; the meaning is underneath.
          case "DescribedAs" => read(args.head, isArray)

          case "Greater" => literal(args.head).map(v => List("exclusiveMinimum" -> v)).getOrElse(Nil)
          case "Less"    => literal(args.head).map(v => List("exclusiveMaximum" -> v)).getOrElse(Nil)
          case "StrictEqual" => literal(args.head).map(v => List("const" -> v)).getOrElse(Nil)
          case "Match"       => literal(args.head).map(v => List("pattern" -> v)).getOrElse(Nil)

          // Annotation-only constraints (see Annotations.scala).
          case "Titled"  => literal(args.head).map(v => List("title" -> v)).getOrElse(Nil)
          case "Default" => literal(args.head).map(v => List("default" -> v)).getOrElse(Nil)
          case "Format"  => literal(args.head).map(v => List("format" -> v)).getOrElse(Nil)

          // A numeric constraint applied to the *length* of the value.
          case "Length" => asLength(read(args.head, isArray = false), isArray)

          // The only negation with a clean schema reading is "not empty".
          case "Not" =>
            val (minKey, maxKey) = if isArray then ("minItems", "maxItems") else ("minLength", "maxLength")
            read(args.head, isArray) match
              case keywords if keywords.contains(minKey -> "0") && keywords.contains(maxKey -> "0") =>
                List(minKey -> "1")
              case _ => Nil

          case _ => Nil

      case _ => Nil

  /** Recognises a single applied constraint and its literal argument. */
  private def constraintOf(using Quotes)(tpe: quotes.reflect.TypeRepr): Option[(String, String)] =
    import quotes.reflect.*
    tpe.dealias match
      case AppliedType(constructor, args) =>
        literal(args.head).map(constructor.typeSymbol.name -> _)
      case _ => None

  private def literal(using Quotes)(tpe: quotes.reflect.TypeRepr): Option[String] =
    import quotes.reflect.*
    tpe.dealias match
      case ConstantType(constant) =>
        constant.value match
          case value: String  => Some(jsonString(value))
          case value: Int     => Some(value.toString)
          case value: Long    => Some(value.toString)
          case value: Short   => Some(value.toString)
          case value: Byte    => Some(value.toString)
          case value: Double  => Some(value.toString)
          case value: Float   => Some(value.toString)
          case value: Boolean => Some(value.toString)
          case _              => None
      case _ => None

  /** A JSON string literal: quotes, backslashes and control characters
    * escaped. A raw newline in a description or a default would otherwise make
    * the keywords unparseable, and the field would silently lose them all.
    */
  private def jsonString(value: String): String =
    val out = StringBuilder("\"")
    value.foreach {
      case '"'          => out.append("\\\"")
      case '\\'         => out.append("\\\\")
      case '\n'         => out.append("\\n")
      case '\r'         => out.append("\\r")
      case '\t'         => out.append("\\t")
      case '\b'         => out.append("\\b")
      case '\f'         => out.append("\\f")
      case c if c < ' ' => out.append(f"\\u${c.toInt}%04x")
      case c            => out.append(c)
    }
    out.append('"').toString

  private val lowerBoundKeys: Set[String] = Set("minimum", "exclusiveMinimum", "minLength", "minItems")
  private val upperBoundKeys: Set[String] = Set("maximum", "exclusiveMaximum", "maxLength", "maxItems")

  private def asLength(keywords: List[(String, String)], isArray: Boolean): List[(String, String)] =
    val (minKey, maxKey) = if isArray then ("minItems", "maxItems") else ("minLength", "maxLength")
    keywords.flatMap {
      case ("minimum", value)          => List(minKey -> clampNonNeg(value))
      case ("maximum", value)          => List(maxKey -> clampNonNeg(value))
      case ("exclusiveMinimum", value) => List(minKey -> shift(value, 1))
      case ("exclusiveMaximum", value) => List(maxKey -> shift(value, -1))
      case ("const", value)            => List(minKey -> clampNonNeg(value), maxKey -> clampNonNeg(value))
      case other                       => List(other)
    }

  private def clampNonNeg(value: String): String =
    value.toLongOption.fold(value)(number => math.max(0L, number).toString)

  private def shift(value: String, by: Int): String =
    value.toLongOption.fold(value)(number => math.max(0L, number + by).toString)

  private def tighter(key: String, leftVal: String, rightVal: String): String =
    (scala.util.Try(BigDecimal(leftVal)).toOption, scala.util.Try(BigDecimal(rightVal)).toOption) match
      case (Some(l), Some(r)) if lowerBoundKeys.contains(key) => if l >= r then leftVal else rightVal
      case (Some(l), Some(r)) if upperBoundKeys.contains(key) => if l <= r then leftVal else rightVal
      case _                                                  => rightVal

  private def merge(
      left: List[(String, String)],
      right: List[(String, String)]
  ): List[(String, String)] =
    val leftMap = left.toMap
    val mergedRight = right.map { (key, rightVal) =>
      leftMap.get(key) match
        case Some(leftVal) => key -> tighter(key, leftVal, rightVal)
        case None          => key -> rightVal
    }
    val rightKeys = right.map(_._1).toSet
    left.filterNot((key, _) => rightKeys.contains(key)) ++ mergedRight
