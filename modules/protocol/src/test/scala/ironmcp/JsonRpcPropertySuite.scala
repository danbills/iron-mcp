package ironmcp

import io.circe.{Decoder, DecodingFailure, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.WireGen.given
import ironmcp.laws.{Coverage, GenUtil, LawSuite}
import ironmcp.laws.GenUtil.given
import ironmcp.protocol.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

/** Properties of the hand-written JSON-RPC decoder (`JsonRpcMessage`'s `Decoder`), which classifies every message
  * a server or client is sent by field presence. Hand-written means no derivation backs it, so these check what a
  * derivation would have guaranteed and more: it never throws, it accepts exactly what it writes, and anything it
  * accepts has the shape its case claims.
  */
class JsonRpcPropertySuite extends LawSuite:

  private def decode(json: Json): Decoder.Result[JsonRpcMessage] = json.as[JsonRpcMessage]

  private def variantLabel(message: JsonRpcMessage): String = message match
    case _: JsonRpcMessage.Request            => "request"
    case _: JsonRpcMessage.Notification       => "notification"
    case _: JsonRpcMessage.Success            => "success"
    case JsonRpcMessage.Failure(Some(_), _)   => "failure-some"
    case JsonRpcMessage.Failure(None, _)      => "failure-none"

  private val allVariantCoverage: List[Coverage] = List(
    Coverage.atLeast("request", 0.05),
    Coverage.atLeast("notification", 0.05),
    Coverage.atLeast("success", 0.05),
    Coverage.atLeast("failure-some", 0.05),
    Coverage.atLeast("failure-none", 0.05)
  )

  propertyWithCoverage("every message decodes back to itself", allVariantCoverage*):
    forAll(WireGen.message): message =>
      Prop.classify(true, variantLabel(message)) {
        val back = decode(message.asJson)
        Prop(back == Right(message)) :| s"expected Right($message), got $back"
      }

  propertyWithCoverage(
    "every message survives printing and parsing (integers within JavaScript's safe range)",
    allVariantCoverage*
  ):
    forAll(PortableWireGen.message): message =>
      Prop.classify(true, variantLabel(message)) {
        val back = io.circe.parser.decode[JsonRpcMessage](message.asJson.noSpaces)
        Prop(back == Right(message)) :| s"expected Right($message), got $back"
      }

  propertyWithCoverage("the order of an object's fields does not change what it decodes to", allVariantCoverage*):
    forAll(WireGen.message.flatMap(m =>
      GenUtil.permutedJsonObject(m.asJson.asObject.getOrElse(JsonObject.empty)).map(p => (m, p))
    )): (message, permuted) =>
      Prop.classify(true, variantLabel(message)) {
        val back = decode(Json.fromJsonObject(permuted))
        Prop(back == Right(message)) :| s"expected Right($message), got $back"
      }

  propertyWithCoverage("unknown top-level fields are ignored", allVariantCoverage*):
    forAll(WireGen.message, WireGen.anyString.suchThat(!WireGen.envelopeFields.contains(_)), WireGen.anyJson):
      (message, key, value) =>
        Prop.classify(true, variantLabel(message)) {
          val widened = message.asJson.mapObject(_.add(key, value))
          val back    = decode(widened)
          Prop(back == Right(message)) :| s"expected Right($message), got $back"
        }

  propertyWithCoverage(
    "the decoder is total over any JSON value",
    Coverage.atLeast("object", 0.05),
    Coverage.atLeast("non-object", 0.50)
  ):
    forAll(WireGen.anyJson): json =>
      Prop.classify(json.isObject, "object", "non-object") {
        Prop(decode(json).isLeft || json.isObject) :| s"non-object decoded: $json"
      }

  propertyWithCoverage(
    "the decoder is total over hostile envelopes, and what it accepts has the shape its case claims",
    Coverage.atLeast("rejected", 0.20),
    Coverage.hit("request", 2),
    Coverage.hit("notification", 2),
    Coverage.hit("success", 2),
    Coverage.hit("failure-some", 2),
    Coverage.hit("failure-none", 2)
  ):
    forAll(WireGen.hostileEnvelope): obj =>
      val decoded  = decode(Json.fromJsonObject(obj))
      val has      = (name: String) => obj.contains(name)
      val nonNull  = (name: String) => obj(name).exists(!_.isNull)
      val validVer = obj("jsonrpc").contains(Json.fromString("2.0"))
      decoded match
        case Left(_) =>
          Prop.classify(true, "rejected")(Prop.passed)
        case Right(message) =>
          Prop.classify(true, variantLabel(message)) {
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
                Prop(!has("method")) :| "a response has no method field at all (null is not absent)" &&
                Prop(has("result") && !has("error")) :| "a success has result and no error" &&
                Prop(integralId(obj, id)) :| "a numeric id is integral"
              case JsonRpcMessage.Failure(_, _) =>
                Prop(!has("method")) :| "a response has no method field at all (null is not absent)" &&
                Prop(has("error") && !has("result")) :| "a failure has error and no result"
            )
          }

  propertyWithCoverage("a version other than the string \"2.0\" is always rejected", allVariantCoverage*):
    forAll(WireGen.message, WireGen.anyJson.suchThat(_ != Json.fromString("2.0"))): (message, version) =>
      Prop.classify(true, variantLabel(message)) {
        Prop(decode(message.asJson.mapObject(_.add("jsonrpc", version))).isLeft) :| s"accepted version $version"
      }

  propertyWithCoverage("a missing version is always rejected", allVariantCoverage*):
    forAll(WireGen.message): message =>
      Prop.classify(true, variantLabel(message)) {
        Prop(decode(message.asJson.mapObject(_.remove("jsonrpc"))).isLeft) :| "accepted missing jsonrpc"
      }

  propertyWithCoverage("a response carrying both result and error is always rejected", Coverage.hit("both", 10)):
    forAll(WireGen.requestId, WireGen.anyJson, WireGen.jsonRpcError): (id, result, error) =>
      val both = JsonObject("jsonrpc" -> "2.0".asJson, "id" -> id.asJson, "result" -> result, "error" -> error.asJson)
      Prop.classify(true, "both") {
        Prop(decode(Json.fromJsonObject(both)).isLeft) :| "accepted both result and error"
      }

  propertyWithCoverage(
    "a request with a null id is rejected, never read as a notification",
    Coverage.atLeast("with-params", 0.25),
    Coverage.atLeast("no-params", 0.25)
  ):
    val optParams = Gen.oneOf(Gen.const(None), WireGen.nonNullJson.map(Some(_)))
    forAll(WireGen.nonEmptyString, optParams): (method, params) =>
      val obj = JsonObject("jsonrpc" -> "2.0".asJson, "id" -> Json.Null, "method" -> Json.fromString(method))
      Prop.classify(params.isDefined, "with-params", "no-params") {
        Prop(decode(Json.fromJsonObject(params.fold(obj)(p => obj.add("params", p)))).isLeft) :| "accepted null id"
      }

  propertyWithCoverage(
    "a response with method: null is always rejected (mirrors id: null)",
    Coverage.atLeast("success", 0.12),
    Coverage.atLeast("failure", 0.25)
  ):
    forAll(Gen.oneOf(WireGen.successMessage, WireGen.failureSomeMessage, WireGen.failureNoneMessage)): resp =>
      val label = resp match
        case _: JsonRpcMessage.Success => "success"
        case _                         => "failure"
      val withNullMethod = resp.asJson.mapObject(_.add("method", Json.Null))
      Prop.classify(true, label) {
        Prop(decode(withNullMethod).isLeft) :| s"accepted method: null on $resp"
      }

  propertyWithCoverage(
    "params: null on Request or Notification decodes as params = None",
    Coverage.atLeast("request", 0.25),
    Coverage.atLeast("notification", 0.25)
  ):
    forAll(Gen.oneOf(WireGen.requestMessage, WireGen.notificationMessage)): msg =>
      val withNullParams = msg.asJson.mapObject(_.add("params", Json.Null))
      val expected = msg match
        case JsonRpcMessage.Request(id, m, _)   => JsonRpcMessage.Request(id, m, None)
        case JsonRpcMessage.Notification(m, _)  => JsonRpcMessage.Notification(m, None)
        case other                              => other
      Prop.classify(true, variantLabel(msg)) {
        Prop(decode(withNullParams) == Right(expected)) :| s"params: null decoded as ${decode(withNullParams)}"
      }

  propertyWithCoverage(
    "a numeric id keeps its kind: a number is never read back as a string, nor a string as a number",
    Coverage.atLeast("num", 0.25),
    Coverage.atLeast("text", 0.25)
  ):
    forAll(WireGen.requestId): id =>
      val isNum = id match
        case _: RequestId.Num  => true
        case _: RequestId.Text => false
      val back = Json.obj("jsonrpc" -> "2.0".asJson, "id" -> id.asJson, "result" -> Json.Null).as[JsonRpcMessage]
      Prop.classify(isNum, "num", "text") {
        Prop(back.map { case JsonRpcMessage.Success(i, _) => i; case other => other } == Right(id)) :| s"kind changed: $back"
      }

  propertyWithCoverage("a fractional or out-of-range numeric id is rejected", Coverage.hit("rejected", 10)):
    forAll(Gen.oneOf(BigDecimal("1.5"), BigDecimal("-0.25"), BigDecimal("9223372036854775808"), BigDecimal("1e30"))):
      n =>
        val obj = Json.obj("jsonrpc" -> "2.0".asJson, "id" -> Json.fromBigDecimal(n), "method" -> "ping".asJson)
        Prop.classify(true, "rejected") {
          Prop(decode(obj).isLeft) :| obj.noSpaces
        }

  // Negative-control mutation checks: prove the laws reject broken decoders.
  assertLawRejects(
    "mutant: decoder allowing method: null on responses is caught",
    forAll(WireGen.successMessage) { resp =>
      val brokenDecode: Json => Decoder.Result[JsonRpcMessage] = j =>
        j.mapObject(_.remove("method")).as[JsonRpcMessage]
      val withNullMethod = (resp: JsonRpcMessage).asJson.mapObject(_.add("method", Json.Null))
      Prop(brokenDecode(withNullMethod).isLeft)
    }
  )

  assertLawRejects(
    "mutant: lenient RequestId decoder coercing numeric strings is caught",
    forAll(Gen.choose(-100L, 100L).map(n => RequestId.Text(n.toString.refineUnsafe[Not[Empty]]))) { id =>
      val brokenIdDecoder: Decoder[RequestId] = Decoder.instance { c =>
        c.as[Long].map(RequestId.Num.apply).orElse(c.as[NonEmptyString].map(RequestId.Text.apply))
      }
      val back = (id: RequestId).asJson.as[RequestId](using brokenIdDecoder)
      Prop(back == Right(id))
    }
  )

  assertLawRejects(
    "mutant: decoder accepting jsonrpc 1.0 is caught",
    forAll(WireGen.successMessage) { msg =>
      val brokenDecode: Json => Decoder.Result[JsonRpcMessage] = j =>
        j.hcursor.get[String]("jsonrpc").flatMap {
          case "2.0" | "1.0" => j.mapObject(_.add("jsonrpc", Json.fromString("2.0"))).as[JsonRpcMessage]
          case v             => Left(DecodingFailure(s"bad $v", Nil))
        }
      Prop(brokenDecode((msg: JsonRpcMessage).asJson.mapObject(_.add("jsonrpc", Json.fromString("1.0")))).isLeft)
    }
  )

  /** When the raw id is a JSON number, it was a whole number (the decoder must not round `1.5` to `1`). */
  private def integralId(obj: JsonObject, id: RequestId): Boolean =
    obj("id").flatMap(_.asNumber).forall(n => n.toBigDecimal.exists(_.isWhole) && (id match
      case RequestId.Num(v)  => n.toBigDecimal.contains(BigDecimal(v))
      case RequestId.Text(_) => false))
