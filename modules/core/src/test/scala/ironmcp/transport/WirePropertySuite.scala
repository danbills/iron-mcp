package ironmcp
package transport

import io.circe.{Json, parser}
import ironmcp.protocol.*
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

/** Fuzzing `Wire.decode`, the first thing every transport does with bytes from a peer: any input, however
  * malformed, is a message or a JSON-RPC error (`-32700` for bad JSON, `-32600` for good JSON that is no message),
  * never an exception, and the error it produces can always be written back to the peer.
  */
class WirePropertySuite extends ScalaCheckSuite:

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(500)

  private val expectedCodes = Set(ErrorCode.ParseError, ErrorCode.InvalidRequest)

  /** Takes what Wire.decode gives back for `raw` and checks it is well-formed and writable. */
  private def wellBehaved(raw: String): Unit =
    Wire.decode(raw) match
      case Right(message) =>
        assertEquals(Wire.decode(Wire.encode(message)), Right(message), raw)
      case Left(error) =>
        assert(expectedCodes(error.code), s"$raw -> $error")
        assertEquals(error.code == ErrorCode.ParseError, parser.parse(raw).isLeft, raw)
        Wire.decode(Wire.errorResponse(error)) match
          case Right(JsonRpcMessage.Failure(None, back)) => assertEquals(back, error)
          case other                                     => fail(s"error response did not decode as itself: $other")

  /** A valid message's text with a few characters deleted, duplicated or replaced: close to valid, which is where
    * hand-written decoders go wrong.
    */
  private val mutated: Gen[String] =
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

  property("any string decodes to a message or a -32700/-32600 error"):
    forAll(WireGen.anyString)(wellBehaved)

  property("any JSON text decodes to a message or a -32600 error"):
    forAll(WireGen.anyJson)(json => wellBehaved(json.noSpaces))

  property("hostile envelopes decode to a message or a -32600 error"):
    forAll(WireGen.hostileEnvelope)(obj => wellBehaved(Json.fromJsonObject(obj).noSpaces))

  property("valid messages with a few characters changed still decode to a message or an error"):
    forAll(mutated)(wellBehaved)

  property("every message round-trips through Wire"):
    forAll(WireGen.message)(message => assertEquals(Wire.decode(Wire.encode(message)), Right(message)))

  test("nesting a thousand deep decodes and round-trips"):
    val depth = 1000
    val raw   = s"""{"jsonrpc":"2.0","id":1,"method":"ping","params":${"[" * depth}${"]" * depth}}"""
    Wire.decode(raw) match
      case Right(message @ JsonRpcMessage.Request(_, _, Some(_))) => wellBehaved(Wire.encode(message))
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
