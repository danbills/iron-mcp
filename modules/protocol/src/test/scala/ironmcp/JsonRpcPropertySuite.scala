package ironmcp

import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import ironmcp.protocol.*
import munit.ScalaCheckSuite
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

/** Properties of the hand-written JSON-RPC decoder (`JsonRpcMessage`'s `Decoder`), which classifies every message
  * a server or client is sent by field presence. Hand-written means no derivation backs it, so these check what a
  * derivation would have guaranteed and more: it never throws, it accepts exactly what it writes, and anything it
  * accepts has the shape its case claims.
  */
class JsonRpcPropertySuite extends ScalaCheckSuite:

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(500)

  private def decode(json: Json) = json.as[JsonRpcMessage]

  property("every message decodes back to itself"):
    forAll(WireGen.message): message =>
      assertEquals(decode(message.asJson), Right(message))

  property("every message survives printing and parsing (integers within JavaScript's safe range)"):
    forAll(PortableWireGen.message): message =>
      assertEquals(io.circe.parser.decode[JsonRpcMessage](message.asJson.noSpaces), Right(message))

  property("the order of an object's fields does not change what it decodes to"):
    forAll(WireGen.message, Gen.long): (message, seed) =>
      val fields   = message.asJson.asObject.fold(List.empty[(String, Json)])(_.toList)
      val shuffled = new scala.util.Random(seed).shuffle(fields)
      assertEquals(decode(Json.fromFields(shuffled)), Right(message))

  property("unknown top-level fields are ignored"):
    forAll(WireGen.message, WireGen.anyString.suchThat(!WireGen.envelopeFields.contains(_)), WireGen.anyJson):
      (message, key, value) =>
        val widened = message.asJson.mapObject(_.add(key, value))
        assertEquals(decode(widened), Right(message))

  property("the decoder is total over any JSON value"):
    forAll(WireGen.anyJson): json =>
      decode(json).isLeft || json.isObject

  property("the decoder is total over hostile envelopes, and what it accepts has the shape its case claims"):
    forAll(WireGen.hostileEnvelope): obj =>
      val decoded  = decode(Json.fromJsonObject(obj))
      val has      = (name: String) => obj.contains(name)
      val nonNull  = (name: String) => obj(name).exists(!_.isNull)
      val validVer = obj("jsonrpc").contains(Json.fromString("2.0"))
      decoded match
        case Left(_) => Prop.passed
        case Right(message) =>
          Prop(validVer) :| "only jsonrpc \"2.0\" is accepted" &&
          (message match
            case JsonRpcMessage.Request(id, method, _) =>
              Prop(nonNull("id") && nonNull("method")) :| "a request has a non-null id and method" &&
              Prop(method.nonEmpty) :| "a method is never empty" &&
              Prop(integralId(obj, id)) :| "a numeric id is integral"
            case JsonRpcMessage.Notification(method, _) =>
              Prop(!has("id")) :| "a notification has no id field at all (null is not absent)" &&
              Prop(method.nonEmpty) :| "a method is never empty"
            case JsonRpcMessage.Success(id, _) =>
              Prop(!nonNull("method")) :| "a response has no method" &&
              Prop(has("result") && !has("error")) :| "a success has result and no error" &&
              Prop(integralId(obj, id)) :| "a numeric id is integral"
            case JsonRpcMessage.Failure(_, _) =>
              Prop(!nonNull("method")) :| "a response has no method" &&
              Prop(has("error") && !has("result")) :| "a failure has error and no result"
          )

  property("a version other than the string \"2.0\" is always rejected"):
    forAll(WireGen.message, WireGen.anyJson.suchThat(_ != Json.fromString("2.0"))): (message, version) =>
      assert(decode(message.asJson.mapObject(_.add("jsonrpc", version))).isLeft)

  property("a missing version is always rejected"):
    forAll(WireGen.message): message =>
      assert(decode(message.asJson.mapObject(_.remove("jsonrpc"))).isLeft)

  property("a response carrying both result and error is always rejected"):
    forAll(WireGen.requestId, WireGen.anyJson, WireGen.jsonRpcError): (id, result, error) =>
      val both = JsonObject("jsonrpc" -> "2.0".asJson, "id" -> id.asJson, "result" -> result, "error" -> error.asJson)
      assert(decode(Json.fromJsonObject(both)).isLeft)

  property("a request with a null id is rejected, never read as a notification"):
    forAll(WireGen.nonEmptyString, Gen.option(WireGen.nonNullJson)): (method, params) =>
      val obj = JsonObject("jsonrpc" -> "2.0".asJson, "id" -> Json.Null, "method" -> Json.fromString(method))
      assert(decode(Json.fromJsonObject(params.fold(obj)(p => obj.add("params", p)))).isLeft)

  property("a numeric id keeps its kind: a number is never read back as a string, nor a string as a number"):
    forAll(WireGen.requestId): id =>
      val back = Json.obj("jsonrpc" -> "2.0".asJson, "id" -> id.asJson, "result" -> Json.Null).as[JsonRpcMessage]
      assertEquals(back.map { case JsonRpcMessage.Success(i, _) => i; case other => other }, Right(id))

  property("a fractional or out-of-range numeric id is rejected"):
    forAll(Gen.oneOf(BigDecimal("1.5"), BigDecimal("-0.25"), BigDecimal("9223372036854775808"), BigDecimal("1e30"))):
      n =>
        val obj = Json.obj("jsonrpc" -> "2.0".asJson, "id" -> Json.fromBigDecimal(n), "method" -> "ping".asJson)
        assert(decode(obj).isLeft, obj.noSpaces)

  /** When the raw id is a JSON number, it was a whole number (the decoder must not round `1.5` to `1`). */
  private def integralId(obj: JsonObject, id: RequestId): Boolean =
    obj("id").flatMap(_.asNumber).forall(n => n.toBigDecimal.exists(_.isWhole) && (id match
      case RequestId.Num(v) => n.toBigDecimal.contains(BigDecimal(v))
      case RequestId.Text(_) => false))
