package ironmcp

import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import ironmcp.laws.GenUtil
import ironmcp.protocol.*
import org.scalacheck.{Gen, Shrink}

/** ScalaCheck generators and invariant-preserving `Shrink` instances for JSON and JSON-RPC messages,
  * shared by the protocol and core property suites (core's tests depend on protocol's).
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
object WireGen extends WireGens(GenUtil.tiered(GenUtil.boundaryLongs(portable = false), Gen.choose(-1000L, 1000L), Gen.long), extremes = true):

  import GenUtil.given

  given shrinkNonEmptyString: Shrink[NonEmptyString] =
    GenUtil.shrinkRefined[String, NonEmptyString](_.refineEither[Not[Empty]], identity)

  given shrinkRequestId: Shrink[RequestId] = Shrink.withLazyList[RequestId] {
    case RequestId.Num(v)  => Shrink.shrink(v).to(LazyList).map(RequestId.Num.apply)
    case RequestId.Text(s) => Shrink.shrink(s)(using shrinkNonEmptyString).to(LazyList).map(RequestId.Text.apply)
  }

  given shrinkErrorCode: Shrink[ErrorCode] = Shrink.withLazyList[ErrorCode] {
    case ErrorCode.Other(n) => Shrink.shrink(n).to(LazyList).map(ErrorCode.fromInt).filter(_ != ErrorCode.Other(n))
    case _                  => LazyList.empty
  }

  private val shrinkNonNullJson: Shrink[Json] =
    GenUtil.shrinkFiltered[Json](!_.isNull)

  given shrinkJsonRpcError: Shrink[JsonRpcError] = Shrink.withLazyList[JsonRpcError] { err =>
    val byCode = Shrink.shrink(err.code)(using shrinkErrorCode).to(LazyList).map(c => err.copy(code = c))
    val byMsg  = Shrink.shrink(err.message)(using shrinkNonEmptyString).to(LazyList).map(m => err.copy(message = m))
    val byData = err.data match
      case None    => LazyList.empty
      case Some(d) => LazyList(err.copy(data = None)) #::: Shrink.shrink(d)(using shrinkNonNullJson).to(LazyList).map(d2 => err.copy(data = Some(d2)))
    byCode #::: byMsg #::: byData
  }

  given shrinkJsonRpcMessage: Shrink[JsonRpcMessage] = Shrink.withLazyList[JsonRpcMessage] {
    case JsonRpcMessage.Request(id, method, params) =>
      val byId     = Shrink.shrink(id)(using shrinkRequestId).to(LazyList).map(i => JsonRpcMessage.Request(i, method, params))
      val byMethod = Shrink.shrink(method)(using shrinkNonEmptyString).to(LazyList).map(m => JsonRpcMessage.Request(id, m, params))
      val byParams = params match
        case None    => LazyList.empty
        case Some(p) =>
          LazyList(JsonRpcMessage.Request(id, method, None)) #:::
            Shrink.shrink(p)(using shrinkNonNullJson).to(LazyList).map(p2 => JsonRpcMessage.Request(id, method, Some(p2)))
      byId #::: byMethod #::: byParams
    case JsonRpcMessage.Notification(method, params) =>
      val byMethod = Shrink.shrink(method)(using shrinkNonEmptyString).to(LazyList).map(m => JsonRpcMessage.Notification(m, params))
      val byParams = params match
        case None    => LazyList.empty
        case Some(p) =>
          LazyList(JsonRpcMessage.Notification(method, None)) #:::
            Shrink.shrink(p)(using shrinkNonNullJson).to(LazyList).map(p2 => JsonRpcMessage.Notification(method, Some(p2)))
      byMethod #::: byParams
    case JsonRpcMessage.Success(id, result) =>
      val byId  = Shrink.shrink(id)(using shrinkRequestId).to(LazyList).map(i => JsonRpcMessage.Success(i, result))
      val byRes = Shrink.shrink(result).to(LazyList).map(r => JsonRpcMessage.Success(id, r))
      byId #::: byRes
    case JsonRpcMessage.Failure(id, error) =>
      val byId = id match
        case None    => LazyList.empty
        case Some(i) => LazyList(JsonRpcMessage.Failure(None, error)) #::: Shrink.shrink(i)(using shrinkRequestId).to(LazyList).map(i2 => JsonRpcMessage.Failure(Some(i2), error))
      val byErr = Shrink.shrink(error)(using shrinkJsonRpcError).to(LazyList).map(e => JsonRpcMessage.Failure(id, e))
      byId #::: byErr
  }

  given shrinkJsonObject: Shrink[JsonObject] = Shrink.withLazyList[JsonObject] { obj =>
    val fields    = obj.toList
    val empty     = if fields.isEmpty then LazyList.empty else LazyList(JsonObject.empty)
    val dropField = fields.indices.to(LazyList).map(i => JsonObject.fromIterable(fields.patch(i, Nil, 1)))
    val shrinkVal = fields.indices.to(LazyList).flatMap { i =>
      val (k, v) = fields(i)
      Shrink.shrink(v).to(LazyList).map(v2 => JsonObject.fromIterable(fields.updated(i, k -> v2)))
    }
    empty #::: dropField #::: shrinkVal
  }

object PortableWireGen
    extends WireGens(
      GenUtil.tiered(
        GenUtil.boundaryLongs(portable = true),
        Gen.choose(-1000L, 1000L),
        Gen.choose(-(1L << 53) + 1, (1L << 53) - 1)
      ),
      extremes = false
    )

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
    List(BigDecimal("1.0"), BigDecimal("1.5"), BigDecimal("-1.5"), BigDecimal("0.0")) ++
      (if extremes then List(BigDecimal("1e400"), BigDecimal("-1e-400"), BigDecimal("9223372036854775808")) else Nil)

  private val finiteDouble: Gen[Double] =
    if extremes then
      Gen.frequency(
        3 -> Gen.choose(-1e12, 1e12),
        2 -> Gen.oneOf(0.0, -0.0, -1.0, 1.0, 1e-100, -1e-100, 1e100, -1e100, Double.MinPositiveValue, Double.MaxValue, Double.MinValue),
        2 -> Gen.choose(-100.0, 100.0)
      )
    else
      Gen.frequency(
        3 -> Gen.choose(-1e12, 1e12),
        2 -> Gen.oneOf(0.0, -1.0, 1.0, 1.5, -1.5, 1e-6, -1e6),
        2 -> Gen.choose(-100.0, 100.0)
      )

  val jsonNumber: Gen[Json] = Gen.oneOf(
    longs.map(Json.fromLong),
    Gen.choose(-1000L, 1000L).map(Json.fromLong),
    finiteDouble.map(Json.fromDoubleOrNull),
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

  /** All 15 specified protocol error codes. */
  val specifiedErrorCodes: List[ErrorCode] = List(
    ErrorCode.ParseError,
    ErrorCode.InvalidRequest,
    ErrorCode.MethodNotFound,
    ErrorCode.InvalidParams,
    ErrorCode.InternalError,
    ErrorCode.ResourceNotFound,
    ErrorCode.HeaderMismatch,
    ErrorCode.MissingRequiredClientCapability,
    ErrorCode.UnsupportedProtocolVersion,
    ErrorCode.UrlElicitationRequired,
    ErrorCode.NotFound,
    ErrorCode.Forbidden,
    ErrorCode.ResourceExhausted,
    ErrorCode.Unsupported,
    ErrorCode.CallbackEndpointError
  )

  /** A specified code, or any other integer (normalised, since `Other(-32700)` decodes as `ParseError`). */
  val errorCode: Gen[ErrorCode] = Gen.frequency(
    2 -> Gen.oneOf(specifiedErrorCodes),
    1 -> Gen.choose(-32800, -32000).map(ErrorCode.fromInt),
    1 -> Gen.choose(Int.MinValue, Int.MaxValue).map(ErrorCode.fromInt)
  )

  val jsonRpcError: Gen[JsonRpcError] =
    for
      code    <- errorCode
      message <- nonEmptyString
      data    <- Gen.option(nonNullJson)
    yield JsonRpcError(code, message, data)

  val requestMessage: Gen[JsonRpcMessage.Request] =
    Gen.zip(requestId, nonEmptyString, Gen.option(nonNullJson)).map(JsonRpcMessage.Request.apply)

  val notificationMessage: Gen[JsonRpcMessage.Notification] =
    Gen.zip(nonEmptyString, Gen.option(nonNullJson)).map(JsonRpcMessage.Notification.apply)

  val successMessage: Gen[JsonRpcMessage.Success] =
    Gen.zip(requestId, anyJson).map(JsonRpcMessage.Success.apply)

  val failureSomeMessage: Gen[JsonRpcMessage.Failure] =
    Gen.zip(requestId.map(Some(_)), jsonRpcError).map(JsonRpcMessage.Failure.apply)

  val failureNoneMessage: Gen[JsonRpcMessage.Failure] =
    jsonRpcError.map(JsonRpcMessage.Failure(None, _))

  val message: Gen[JsonRpcMessage] = Gen.oneOf(
    requestMessage,
    notificationMessage,
    successMessage,
    failureSomeMessage,
    failureNoneMessage
  )

  /** The fields the decoder reads; a hostile object picks a value (or absence) for each. */
  val envelopeFields: List[String] = List("jsonrpc", "id", "method", "params", "result", "error")

  private def fieldValue(name: String): Gen[Json] = name match
    case "jsonrpc" => Gen.frequency(6 -> Gen.const(Json.fromString("2.0")), 1 -> Gen.oneOf(Json.fromString("1.0"),
                        Json.fromString("2.0 "), Json.fromDoubleOrNull(2.0)), 1 -> anyJson)
    case "id"      => Gen.frequency(3 -> requestId.map(io.circe.Encoder[RequestId].apply), 1 -> jsonNumber,
                        1 -> Gen.const(Json.Null), 1 -> anyJson)
    case "method"  => Gen.frequency(3 -> nonEmptyString.map(Json.fromString(_)), 1 -> Gen.const(Json.fromString("")),
                        1 -> Gen.const(Json.Null), 1 -> anyJson)
    case "params"  => Gen.frequency(2 -> nonNullJson, 1 -> Gen.const(Json.Null))
    case "error"   => Gen.frequency(3 -> jsonRpcError.map(io.circe.Encoder[JsonRpcError].apply), 1 -> anyJson)
    case _         => anyJson

  private val randomEnvelope: Gen[JsonObject] =
    for
      present <- Gen.sequence[List[Option[(String, Json)]], Option[(String, Json)]](
                   envelopeFields.map(name => Gen.frequency(1 -> Gen.const(None), 2 -> fieldValue(name).map(v => Some(name -> v))))
                 )
      extra <- Gen.choose(0, 2).flatMap(n => Gen.listOfN(n, Gen.zip(anyString.suchThat(!envelopeFields.contains(_)), anyJson)))
    yield JsonObject.fromIterable(present.flatten ++ extra)

  private val nearMissEnvelope: Gen[JsonObject] =
    for
      msg <- message
      base = io.circe.Encoder[JsonRpcMessage].apply(msg).asObject.getOrElse(JsonObject.empty)
      mutated <- Gen.oneOf(
                   Gen.const(base.add("method", Json.Null)),
                   Gen.const(base.add("id", Json.Null)),
                   Gen.const(base.add("params", Json.Null)),
                   Gen.const(base.add("result", Json.Null).add("error", io.circe.Encoder[JsonRpcError].apply(JsonRpcError(ErrorCode.InternalError, "err".refineUnsafe[Not[Empty]])))),
                   Gen.const(base.remove("jsonrpc")),
                   anyString.suchThat(!envelopeFields.contains(_)).flatMap(k => anyJson.map(v => base.add(k, v)))
                 )
    yield mutated

  private val validWithExtras: Gen[JsonObject] =
    for
      msg <- message
      base = io.circe.Encoder[JsonRpcMessage].apply(msg).asObject.getOrElse(JsonObject.empty)
      extra <- Gen.choose(0, 2).flatMap(n => Gen.listOfN(n, Gen.zip(anyString.suchThat(!envelopeFields.contains(_)), anyJson)))
    yield extra.foldLeft(base) { case (acc, (k, v)) => acc.add(k, v) }

  /** A JSON object over the envelope's fields covering random field-soup, near-miss mutations
    * (including `method: null`, `id: null`, `params: null`, both `result` & `error`), and valid envelopes with extras.
    */
  val hostileEnvelope: Gen[JsonObject] =
    GenUtil.tiered(boundary = validWithExtras, nearMiss = nearMissEnvelope, arbitrary = randomEnvelope)
