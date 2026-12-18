package ironmcp

import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import org.scalacheck.Gen

/** ScalaCheck generators for JSON and JSON-RPC messages, shared by the protocol and core property suites
  * (core's tests depend on protocol's).
  *
  * Two kinds: well-formed messages, for round trips, and hostile JSON, for showing that the decoder is total and
  * classifies what it accepts correctly. The hostile objects are built from the field names the decoder looks at
  * (`jsonrpc`, `id`, `method`, `params`, `result`, `error`), each present or absent and holding any JSON, so a
  * small run reaches every branch of the decoder rather than bouncing off the first missing field.
  *
  * [[WireGen]] uses every `Long` and numbers past `Double`'s range. [[PortableWireGen]] keeps integers within
  * ±(2^53 - 1) and leaves out the extremes, for properties that parse text on every platform: Scala.js parses JSON
  * with the host's `JSON.parse`, where every number is a `Double`.
  */
object WireGen extends WireGens(Gen.long, extremes = true)

object PortableWireGen extends WireGens(Gen.choose(-(1L << 53) + 1, (1L << 53) - 1), extremes = false)

class WireGens(longs: Gen[Long], extremes: Boolean):

  /** Text a server can be sent: ASCII, any BMP character, astral characters (surrogate pairs) and controls. */
  val anyChar: Gen[Char] = Gen.frequency(
    6 -> Gen.choose(' ', '~'),
    2 -> Gen.choose('\u00a0', '\ud7ff'),
    1 -> Gen.choose('\u0000', '\u001f'),
    1 -> Gen.oneOf('"', '\\', '/', '\u2028', '\u2029', '\ufeff')
  )

  val anyString: Gen[String] = Gen.frequency(
    8 -> Gen.listOf(anyChar).map(_.mkString),
    1 -> Gen.oneOf(Gen.numStr, Gen.choose(-99L, 99L).map(_.toString)), // what a lenient number decoder would take
    1 -> Gen.const(""),
    1 -> Gen.oneOf("😀", "a😀b", "\ud83d", "\udc00x") // a pair, and lone surrogates
  )

  val nonEmptyString: Gen[NonEmptyString] =
    anyString.suchThat(_.nonEmpty).map(_.refineUnsafe[Not[Empty]])

  private val oddNumbers: List[BigDecimal] =
    List(BigDecimal("1.0"), BigDecimal("1.5")) ++
      (if extremes then List(BigDecimal("1e400"), BigDecimal("-1e-400"), BigDecimal("9223372036854775808")) else Nil)

  val jsonNumber: Gen[Json] = Gen.oneOf(
    longs.map(Json.fromLong),
    Gen.choose(-1000L, 1000L).map(Json.fromLong),
    Gen.double.map(Json.fromDoubleOrNull),
    Gen.oneOf(oddNumbers).map(Json.fromBigDecimal)
  )

  val jsonLeaf: Gen[Json] = Gen.oneOf(
    Gen.const(Json.Null),
    Gen.oneOf(Json.True, Json.False),
    jsonNumber,
    anyString.map(Json.fromString)
  )

  /** Any JSON value, nested at most `depth` deep. */
  def json(depth: Int): Gen[Json] =
    if depth <= 0 then jsonLeaf
    else
      Gen.frequency(
        3 -> jsonLeaf,
        1 -> Gen.choose(0, 4).flatMap(n => Gen.listOfN(n, json(depth - 1))).map(Json.fromValues),
        1 -> Gen.choose(0, 4).flatMap(n => Gen.listOfN(n, Gen.zip(anyString, json(depth - 1))))
          .map(Json.fromFields)
      )

  val anyJson: Gen[Json] = Gen.sized(size => json(math.min(4, 1 + size / 20)))

  /** JSON that is not `null`: what an encoder writes for `Some(params)` and expects back as `Some`. */
  val nonNullJson: Gen[Json] = anyJson.suchThat(!_.isNull)

  val requestId: Gen[RequestId] = Gen.oneOf(
    longs.map(RequestId.Num.apply),
    nonEmptyString.map(RequestId.Text.apply)
  )

  /** A specified code, or any other integer (normalised, since `Other(-32700)` decodes as `ParseError`). */
  val errorCode: Gen[ErrorCode] = Gen.frequency(
    1 -> Gen.choose(-32800, -32000).map(ErrorCode.fromInt),
    1 -> Gen.choose(Int.MinValue, Int.MaxValue).map(ErrorCode.fromInt)
  )

  val jsonRpcError: Gen[JsonRpcError] =
    for
      code    <- errorCode
      message <- nonEmptyString
      data    <- Gen.option(nonNullJson)
    yield JsonRpcError(code, message, data)

  val message: Gen[JsonRpcMessage] = Gen.oneOf(
    Gen.zip(requestId, nonEmptyString, Gen.option(nonNullJson)).map(JsonRpcMessage.Request.apply),
    Gen.zip(nonEmptyString, Gen.option(nonNullJson)).map(JsonRpcMessage.Notification.apply),
    Gen.zip(requestId, anyJson).map(JsonRpcMessage.Success.apply),
    Gen.zip(Gen.option(requestId), jsonRpcError).map(JsonRpcMessage.Failure.apply)
  )

  /** The fields the decoder reads; a hostile object picks a value (or absence) for each. */
  val envelopeFields: List[String] = List("jsonrpc", "id", "method", "params", "result", "error")

  private def fieldValue(name: String): Gen[Json] = name match
    case "jsonrpc" => Gen.frequency(6 -> Gen.const(Json.fromString("2.0")), 1 -> Gen.oneOf(Json.fromString("1.0"),
                        Json.fromString("2.0 "), Json.fromDoubleOrNull(2.0)), 1 -> anyJson)
    case "id"      => Gen.frequency(3 -> requestId.map(io.circe.Encoder[RequestId].apply), 1 -> jsonNumber,
                        1 -> Gen.const(Json.Null), 1 -> anyJson)
    case "method"  => Gen.frequency(3 -> nonEmptyString.map(Json.fromString(_)), 1 -> Gen.const(Json.fromString("")),
                        1 -> anyJson)
    case "error"   => Gen.frequency(3 -> jsonRpcError.map(io.circe.Encoder[JsonRpcError].apply), 1 -> anyJson)
    case _         => anyJson

  /** A JSON object over the envelope's fields (each present with probability ~2/3) plus a few unrelated ones. */
  val hostileEnvelope: Gen[JsonObject] =
    for
      present <- Gen.sequence[List[Option[(String, Json)]], Option[(String, Json)]](
                   envelopeFields.map(name => Gen.frequency(1 -> Gen.const(None), 2 -> fieldValue(name).map(v => Some(name -> v))))
                 )
      extra <- Gen.choose(0, 2).flatMap(n => Gen.listOfN(n, Gen.zip(anyString.suchThat(!envelopeFields.contains(_)), anyJson)))
    yield JsonObject.fromIterable(present.flatten ++ extra)
