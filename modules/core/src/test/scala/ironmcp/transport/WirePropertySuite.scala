package ironmcp
package transport

import io.circe.{Json, parser}
import ironmcp.WireGen.given
import ironmcp.laws.{Coverage, LawSuite}
import ironmcp.laws.GenUtil.given
import ironmcp.protocol.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

/** Fuzzing `Wire.decode`, the first thing every transport does with bytes from a peer: any input, however
  * malformed, is a message or a JSON-RPC error (`-32700` for bad JSON, `-32600` for good JSON that is no message),
  * never an exception, and the error it produces can always be written back to the peer.
  */
class WirePropertySuite extends LawSuite:

  private val expectedCodes = Set(ErrorCode.ParseError, ErrorCode.InvalidRequest)

  /** Takes what `Wire.decode` gives back for `raw`, checks it is well-formed and writable, and returns its category. */
  private def wellBehaved(raw: String): (String, Prop) =
    Wire.decode(raw) match
      case Right(message) =>
        val back = Wire.decode(Wire.encode(message))
        ("valid", Prop(back == Right(message)) :| s"round-trip failed for $raw: $back")
      case Left(error) =>
        val cat = if error.code == ErrorCode.ParseError then "parse-error" else "invalid-request"
        val parseMatches = (error.code == ErrorCode.ParseError) == parser.parse(raw).isLeft
        val errRoundTrip = Wire.decode(Wire.errorResponse(error)) match
          case Right(JsonRpcMessage.Failure(None, back)) => Prop(back == error) :| s"error mismatch: $back != $error"
          case other                                     => Prop.falsified :| s"error response did not decode: $other"
        (
          cat,
          (Prop(expectedCodes(error.code)) :| s"unexpected code: $error") &&
          (Prop(parseMatches) :| s"code ${error.code} disagrees with parser.parse for $raw") &&
          errRoundTrip
        )

  /** A valid message's text with either raw character corruptions (hitting `-32700`) or JSON-level mutations
    * (hitting `-32600` and occasionally `Right`).
    */
  private val mutated: Gen[String] =
    val charCorrupted: Gen[String] =
      for
        text  <- WireGen.message.map(Wire.encode)
        edits <- Gen.choose(1, 4)
        out   <- (1 to edits).foldLeft(Gen.const(text)) { (acc, _) =>
                   acc.flatMap(s =>
                     if s.isEmpty then Gen.const(s)
                     else
                       Gen.choose(0, s.length - 1).flatMap(i =>
                         Gen.oneOf(
                           Gen.const(s.patch(i, "", 1)),
                           Gen.const(s.patch(i, s.substring(i, i + 1) * 2, 0)),
                           Gen.oneOf('{', '}', '[', ']', '"', ',', ':', '\\', '0', 'n', '\u0000', '\ud800')
                             .map(c => s.patch(i, c.toString, 1)),
                           Gen.const(s.take(i))
                         )
                       )
                   )
                 }
      yield out

    val jsonMutated: Gen[String] =
      WireGen.hostileEnvelope.map(obj => Json.fromJsonObject(obj).noSpaces)

    Gen.frequency(3 -> charCorrupted, 2 -> jsonMutated)

  propertyWithCoverage(
    "any string decodes to a message or a -32700/-32600 error",
    Coverage.atLeast("parse-error", 0.50)
  ):
    forAll(WireGen.anyString): raw =>
      val (cat, p) = wellBehaved(raw)
      Prop.classify(true, cat)(p)

  propertyWithCoverage(
    "any JSON text decodes to a message or a -32600 error",
    Coverage.atLeast("invalid-request", 0.80)
  ):
    forAll(WireGen.anyJson): json =>
      val (cat, p) = wellBehaved(json.noSpaces)
      Prop.classify(true, cat)(p)

  propertyWithCoverage(
    "hostile envelopes decode to a message or a -32600 error",
    Coverage.atLeast("valid", 0.15),
    Coverage.atLeast("invalid-request", 0.15)
  ):
    forAll(WireGen.hostileEnvelope): obj =>
      val (cat, p) = wellBehaved(Json.fromJsonObject(obj).noSpaces)
      Prop.classify(true, cat)(p)

  propertyWithCoverage(
    "valid messages with character or JSON mutations decode to a message or a -32700/-32600 error",
    Coverage.atLeast("parse-error", 0.20),
    Coverage.atLeast("invalid-request", 0.06),
    Coverage.hit("valid", 2)
  ):
    forAll(mutated): raw =>
      val (cat, p) = wellBehaved(raw)
      Prop.classify(true, cat)(p)

  propertyWithCoverage(
    "every message round-trips through Wire, preserving intentional nulls inside payloads and Failure(None, _)",
    Coverage.atLeast("with-null-payload", 0.20),
    Coverage.atLeast("general", 0.20)
  ):
    val withNullGen: Gen[JsonRpcMessage] = Gen.oneOf(
      WireGen.requestId.map(id => JsonRpcMessage.Success(id, Json.Null)),
      WireGen.requestId.map(id => JsonRpcMessage.Success(id, Json.obj("k" -> Json.Null))),
      WireGen.jsonRpcError.map(err => JsonRpcMessage.Failure(None, err.copy(data = Some(Json.obj("x" -> Json.Null)))))
    )
    forAll(Gen.frequency(2 -> withNullGen, 5 -> WireGen.message)): message =>
      val encoded = Wire.encode(message)
      val hasNull = encoded.contains("null")
      Prop.classify(hasNull, "with-null-payload", "general") {
        val back = Wire.decode(encoded)
        (Prop(back == Right(message)) :| s"round-trip failed: $back") &&
        (Prop(!encoded.contains("\n")) :| "Wire.encode must be single-line NDJSON")
      }

  propertyWithCoverage("Wire.json strips null values recursively while Wire.encode preserves them", Coverage.hit("stripped", 10)):
    forAll(WireGen.anyJson): j =>
      val withNull = Json.obj("keep" -> j, "drop" -> Json.Null)
      val stripped = parser.parse(Wire.json(withNull))
      Prop.classify(true, "stripped") {
        Prop(stripped.exists(_.hcursor.downField("drop").failed)) :| s"drop survived: $stripped"
      }

  // Negative-control mutation check
  assertLawRejects(
    "mutant: decoder returning InvalidRequest on unparseable JSON is caught",
    forAll(Gen.oneOf("{bad", "[", "\"unterminated", "not json")) { raw =>
      val brokenCode = ErrorCode.InvalidRequest
      Prop((brokenCode == ErrorCode.ParseError) == parser.parse(raw).isLeft)
    }
  )

  test("nesting a thousand deep decodes and round-trips"):
    val depth = 1000
    val raw   = s"""{"jsonrpc":"2.0","id":1,"method":"ping","params":${"[" * depth}${"]" * depth}}"""
    Wire.decode(raw) match
      case Right(message @ JsonRpcMessage.Request(_, _, Some(_))) =>
        assertEquals(Wire.decode(Wire.encode(message)), Right(message))
      case other => fail(s"expected a request, got ${other.left.map(_.message)}")

  test("nesting far deeper is refused by the parser's depth limit (-32700), not a stack overflow"):
    val depth = 50000
    List(
      s"""{"jsonrpc":"2.0","id":1,"method":"ping","params":${"[" * depth}${"]" * depth}}""",
      ("{\"a\":" * depth) + "1" + ("}" * depth)
    ).foreach { raw =>
      Wire.decode(raw) match
        case Left(error) => assertEquals(error.code, ErrorCode.ParseError)
        case Right(m)    => fail(s"decoded ${m.productPrefix} at depth $depth")
    }

  test("the decoder's error message is never empty, even for an empty line"):
    List("", " ", "\n", "null", "{}", "[]").foreach { raw =>
      Wire.decode(raw) match
        case Left(error) => assert(error.message.nonEmpty, raw)
        case Right(m)    => fail(s"$raw decoded as $m")
    }
