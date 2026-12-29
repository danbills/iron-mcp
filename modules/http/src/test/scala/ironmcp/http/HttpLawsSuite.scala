package ironmcp
package http

import cats.effect.IO
import fs2.{Chunk, Stream}
import io.circe.{Json, JsonObject}
import ironmcp.client.McpClientError
import ironmcp.laws.{Coverage, GenUtil, LawSuite, Laws, TestRuntime}
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

import java.nio.charset.StandardCharsets.UTF_8
import java.util.{Base64, Locale}

class HttpLawsSuite extends LawSuite:

  // Valid Unicode codepoints (excluding UTF-16 lone surrogates, which UTF-8 replaces with U+FFFD).
  private val genUnicodeChar: Gen[String] =
    Gen.frequency(
      6 -> Gen.choose(0x20, 0x7e).map(_.toChar.toString),
      2 -> Gen.oneOf("\r", "\n", "\t", "\u0000", "\u001f", "\u007f", " "),
      2 -> Gen.oneOf(
        Gen.choose(0x0080, 0xd7ff).map(_.toChar.toString),
        Gen.choose(0xe000, 0xfffd).map(_.toChar.toString),
        Gen.oneOf("\uD83D\uDE80", "\uD83C\uDF0D", "\uD83D\uDD12", "日本語", "naïve", "€")
      )
    )

  private val genUnicodeString: Gen[String] =
    Gen.choose(0, 32).flatMap(n => Gen.listOfN(n, genUnicodeChar).map(_.mkString))

  private val genVisibleAscii: Gen[String] =
    val inner = Gen.frequency(
      5 -> Gen.choose(0x21, 0x7e).map(_.toChar),
      1 -> Gen.oneOf(' ', '\t')
    )
    for
      first <- Gen.choose(0x21, 0x7e).map(_.toChar)
      mid   <- Gen.choose(0, 20).flatMap(n => Gen.listOfN(n, inner).map(_.mkString))
      last  <- Gen.choose(0x21, 0x7e).map(_.toChar)
      single <- Gen.oneOf(true, false)
    yield if single then first.toString else s"$first$mid$last"

  private val genHeaderValue: Gen[String] =
    GenUtil.tiered(
      boundary = Gen.oneOf(
        "",
        " ",
        "\t",
        " lead",
        "trail ",
        "\tlead",
        "trail\t",
        "=?base64?",
        "=?base64??=",
        "=?base64?YQ==?=",
        "=?base64?not-valid?=",
        "\r\nX-Injected: yes",
        "a\u0000b",
        "a\u007fb",
        "plain",
        "a b\tc"
      ),
      nearMiss = Gen.oneOf(
        genUnicodeString.map("=?base64?" + _),
        genUnicodeString.map(s => s"=?base64?$s?="),
        genVisibleAscii.map(" " + _),
        genVisibleAscii.map(_ + "\t"),
        genVisibleAscii.map(_ + "\r\nEvil: 1"),
        genVisibleAscii
      ),
      arbitrary = genUnicodeString
    )

  private def isPlainSafe(s: String): Boolean =
    s.nonEmpty &&
      s.forall(c => c == ' ' || c == '\t' || (c >= 0x21 && c <= 0x7e)) &&
      s.head != ' ' && s.head != '\t' && s.last != ' ' && s.last != '\t' &&
      !s.startsWith("=?base64?")

  private def roundTripProp(encode: String => String, decode: String => Option[String]): Prop =
    forAll(genHeaderValue) { s =>
      val enc      = encode(s)
      val dec      = decode(enc)
      val isPlain  = isPlainSafe(s)
      val lookalike = s.startsWith("=?base64?")
      val hasCtrlOrUni = s.exists(c => c < 0x20 || c >= 0x7f)
      Prop.classify(isPlain, "plain-passthrough")(
        Prop.classify(!isPlain, "base64-encoded")(
          Prop.classify(lookalike, "sentinel-lookalike")(
            Prop.classify(hasCtrlOrUni, "unicode-or-ctrl")(
              Prop(dec == Some(s)) :| s"decode(encode(${s.map(_.toInt).mkString(",")})) = $dec (enc=$enc)"
            )
          )
        )
      )
    }

  propertyWithCoverage(
    "McpHeaders.encode/decode total round-trip over arbitrary Unicode, CRLF, NUL, and sentinel lookalikes",
    Coverage.atLeast("plain-passthrough", 0.05),
    Coverage.atLeast("base64-encoded", 0.3),
    Coverage.atLeast("sentinel-lookalike", 0.05),
    Coverage.atLeast("unicode-or-ctrl", 0.1)
  ) {
    roundTripProp(McpHeaders.encode, McpHeaders.decode)
  }

  propertyWithCoverage(
    "McpHeaders.encode output is always non-empty, ASCII, CRLF-free, control-free, and trimmed",
    Coverage.atLeast("had-crlf-or-ctrl", 0.1),
    Coverage.atLeast("had-edge-ws", 0.05)
  ) {
    forAll(genHeaderValue) { s =>
      val enc        = McpHeaders.encode(s)
      val hadCtrl    = s.exists(c => c == '\r' || c == '\n' || c < 0x20 || c == 0x7f)
      val hadEdgeWs  = s.nonEmpty && (s.head == ' ' || s.head == '\t' || s.last == ' ' || s.last == '\t')
      val validChars = enc.nonEmpty && enc.forall(c => c == ' ' || c == '\t' || (c >= 0x21 && c <= 0x7e))
      val noCrlf     = !enc.contains('\r') && !enc.contains('\n')
      val trimmed    = enc.nonEmpty && enc.head != ' ' && enc.head != '\t' && enc.last != ' ' && enc.last != '\t'
      Prop.classify(hadCtrl, "had-crlf-or-ctrl")(
        Prop.classify(hadEdgeWs, "had-edge-ws")(
          Prop(validChars && noCrlf && trimmed) :| s"unsafe encoded header: '$enc'"
        )
      )
    }
  }

  private val genMalformedSentinel: Gen[(String, String)] =
    val unclosed = genUnicodeString.map(s => "unclosed" -> ("=?base64?" + s.replace("?=", "")))
    val badBase64 = Gen
      .oneOf("!", "abc", "a===", "not valid!", "=====", "@#$%", "YWJj\r\n")
      .map(p => "bad-base64" -> s"=?base64?$p?=")
    val badUtf8Bytes: Gen[Array[Byte]] = Gen.oneOf(
      Array(0xff.toByte),
      Array(0xfe.toByte, 0xff.toByte),
      Array(0xc0.toByte, 0xaf.toByte),
      Array(0xe2.toByte, 0x28.toByte, 0xa1.toByte),
      Array(0xf0.toByte, 0x28.toByte, 0x8c.toByte, 0x28.toByte),
      Array(0x80.toByte)
    )
    val badUtf8 = badUtf8Bytes.map { bytes =>
      val b64 = Base64.getEncoder.encodeToString(bytes)
      "bad-utf8" -> s"=?base64?$b64?="
    }
    Gen.oneOf(unclosed, badBase64, badUtf8)

  propertyWithCoverage(
    "McpHeaders.decode rejects malformed sentinels (unclosed, invalid base64, invalid UTF-8)",
    Coverage.atLeast("unclosed", 0.15),
    Coverage.atLeast("bad-base64", 0.15),
    Coverage.atLeast("bad-utf8", 0.15)
  ) {
    forAll(genMalformedSentinel) { case (kind, raw) =>
      Laws.tag(kind)(
        Prop(McpHeaders.decode(raw).isEmpty) :| s"expected None for malformed sentinel ($kind): '$raw'"
      )
    }
  }

  private val tcharAlphabet: IndexedSeq[Char] =
    (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ "!#$%&'*+-.^_`|~".toSeq).toIndexedSeq

  private val reservedNames = List(
    "MCP-Protocol-Version",
    "Mcp-Method",
    "Mcp-Name",
    "Mcp-Session-Id",
    "Mcp-Param"
  )

  private def randomCase(s: String): Gen[String] =
    Gen.sequence[List[Char], Char](s.toList.map(c => Gen.oneOf(c.toLower, c.toUpper))).map(_.mkString)

  private val genValidParamSuffix: Gen[String] =
    Gen
      .choose(1, 16)
      .flatMap(n => Gen.listOfN(n, Gen.oneOf(tcharAlphabet)).map(_.mkString))
      .suchThat { s =>
        val lower = s.toLowerCase(Locale.ROOT)
        !reservedNames.exists(_.equalsIgnoreCase(s)) && !lower.startsWith("mcp-param-")
      }

  private val genInvalidParamSuffix: Gen[(String, String)] =
    val empty    = Gen.const("empty" -> "")
    val badChar  = Gen.oneOf("a b", "a:b", "a/b", "a;b", "a\rb", "a\nb", "a(b)", "a\"b", "café", "a\u0000b").map("bad-char" -> _)
    val reserved = Gen.oneOf(reservedNames).flatMap(randomCase).map("reserved" -> _)
    val prefixed = for
      prefix <- randomCase("Mcp-Param-")
      tail   <- genValidParamSuffix
    yield "prefixed" -> (prefix + tail)
    Gen.oneOf(empty, badChar, reserved, prefixed)

  propertyWithCoverage(
    "McpHeaders.validateParamSuffix accepts valid tchar tokens and rejects empty, non-tchar, reserved, and prefixed suffixes",
    Coverage.atLeast("valid", 0.3),
    Coverage.atLeast("empty", 0.05),
    Coverage.atLeast("bad-char", 0.05),
    Coverage.atLeast("reserved", 0.05),
    Coverage.atLeast("prefixed", 0.05)
  ) {
    val genCase: Gen[(String, String, Boolean)] = Gen.frequency(
      2 -> genValidParamSuffix.map(s => ("valid", s, true)),
      3 -> genInvalidParamSuffix.map { case (k, s) => (k, s, false) }
    )
    forAll(genCase) { case (kind, suffix, expectedOk) =>
      val res = McpHeaders.validateParamSuffix(suffix)
      Laws.tag(kind)(
        Prop(res.isRight == expectedOk && res.forall(_ == suffix)) :| s"validateParamSuffix('$suffix') = $res (expected ok=$expectedOk)"
      )
    }
  }

  propertyWithCoverage(
    "McpHeaders.extractParamHeaders validates scalar types and rejects duplicates and non-scalar schemas",
    Coverage.atLeast("valid-schema", 0.2),
    Coverage.atLeast("ci-duplicate", 0.15),
    Coverage.atLeast("non-scalar", 0.15)
  ) {
    val scalarTypeJson: Gen[Option[Json]] = Gen.oneOf(
      None,
      Some(Json.fromString("string")),
      Some(Json.fromString("integer")),
      Some(Json.fromString("number")),
      Some(Json.fromString("boolean")),
      Some(Json.arr(Json.fromString("string"), Json.fromString("null"))),
      Some(Json.arr(Json.fromString("integer"), Json.fromString("null")))
    )
    val nonScalarTypeJson: Gen[Json] = Gen.oneOf(
      Json.fromString("object"),
      Json.fromString("array"),
      Json.fromString("null"),
      Json.arr(Json.fromString("array"), Json.fromString("null")),
      Json.arr(Json.fromString("object")),
      Json.fromInt(42)
    )

    val validCase: Gen[(String, JsonObject, Boolean)] =
      for
        s1 <- genValidParamSuffix
        s2 <- genValidParamSuffix.suchThat(!_.equalsIgnoreCase(s1))
        t1 <- scalarTypeJson
        t2 <- scalarTypeJson
      yield
        val p1 = JsonObject.fromIterable(List(McpHeaders.ParamAnnotation -> Json.fromString(s1)) ++ t1.map("type" -> _))
        val p2 = JsonObject.fromIterable(List(McpHeaders.ParamAnnotation -> Json.fromString(s2)) ++ t2.map("type" -> _))
        val schema = JsonObject("properties" -> Json.obj("a" -> Json.fromJsonObject(p1), "b" -> Json.fromJsonObject(p2)))
        ("valid-schema", schema, true)

    val dupCase: Gen[(String, JsonObject, Boolean)] =
      for
        s1 <- genValidParamSuffix.suchThat(_.exists(_.isLetter))
        s2 <- randomCase(s1)
      yield
        val p1 = Json.obj(McpHeaders.ParamAnnotation -> Json.fromString(s1), "type" -> Json.fromString("string"))
        val p2 = Json.obj(McpHeaders.ParamAnnotation -> Json.fromString(s2), "type" -> Json.fromString("string"))
        ("ci-duplicate", JsonObject("properties" -> Json.obj("a" -> p1, "b" -> p2)), false)

    val nonScalarCase: Gen[(String, JsonObject, Boolean)] =
      for
        s1 <- genValidParamSuffix
        t  <- nonScalarTypeJson
      yield
        val p1 = Json.obj(McpHeaders.ParamAnnotation -> Json.fromString(s1), "type" -> t)
        ("non-scalar", JsonObject("properties" -> Json.obj("a" -> p1)), false)

    forAll(Gen.oneOf(validCase, dupCase, nonScalarCase)) { case (kind, schema, expectedOk) =>
      val res = McpHeaders.extractParamHeaders(schema)
      Laws.tag(kind)(
        Prop(res.isRight == expectedOk) :| s"extractParamHeaders ($kind) = $res"
      )
    }
  }

  private val genValidLoopbackHost: Gen[String] =
    for
      base <- Gen.oneOf("localhost", "LOCALHOST", "LocalHost", "127.0.0.1", "[::1]")
      port <- Gen.option(Gen.choose(1, 65535))
    yield port.fold(base)(p => s"$base:$p")

  private val genSpoofedLoopbackHost: Gen[String] =
    Gen.oneOf(
      Gen.oneOf("localhost.evil.com", "127.0.0.1.evil.com", "evil.localhost", "notlocalhost", "localhost:80@evil.com", "127.0.0.1:80@evil.com"),
      Gen.oneOf("localhost:", "localhost:abc", "127.0.0.1:80x", "[::1]evil", "[::1]:abc", "[::1]:", "127.0.0.2", "0.0.0.0", ""),
      Gen.alphaLowerStr.suchThat(_.nonEmpty).map(s => s"localhost.$s.com"),
      Gen.alphaLowerStr.suchThat(_.nonEmpty).map(s => s"127.0.0.1.$s")
    )

  private final case class LoopbackCase(kind: String, host: String, origin: String, expected: Boolean)
  private given Shrink[LoopbackCase] = Shrink.shrinkAny

  private def loopbackHostProp(checkHost: String => Boolean, checkOrigin: String => Boolean): Prop =
    val genCase: Gen[LoopbackCase] = Gen.oneOf(
      genValidLoopbackHost.flatMap { h =>
        Gen.oneOf("http", "https").map(scheme => LoopbackCase("valid-loopback", h, s"$scheme://$h", true))
      },
      genSpoofedLoopbackHost.flatMap { h =>
        Gen.oneOf("http", "https").map(scheme => LoopbackCase("spoofed-rejected", h, s"$scheme://$h", false))
      },
      Gen.oneOf("//[::1]", "ftp://localhost", "http://evil@localhost:8080", "https://[::1]:", "javascript://localhost")
        .map(badOrigin => LoopbackCase("spoofed-rejected", "localhost.evil.com", badOrigin, false))
    )
    forAll(genCase) { c =>
      val hOk = checkHost(c.host) == c.expected
      val oOk = if c.expected then checkOrigin(c.origin) else !checkOrigin(c.origin)
      Laws.tag(c.kind)(
        Prop(hOk && oOk) :| s"host='${c.host}' -> ${checkHost(c.host)}, origin='${c.origin}' -> ${checkOrigin(c.origin)} (expected ${c.expected})"
      )
    }

  propertyWithCoverage(
    "McpHttp.Loopback.host and origin accept exact loopback hosts and reject suffix-spoofing and bad ports",
    Coverage.atLeast("valid-loopback", 0.3),
    Coverage.atLeast("spoofed-rejected", 0.3)
  ) {
    loopbackHostProp(McpHttp.Loopback.host, McpHttp.Loopback.origin)
  }

  private def runLimitEvents(
      pipe: fs2.Pipe[IO, Byte, Byte],
      chunks: List[Array[Byte]]
  ): Either[Throwable, Array[Byte]] =
    val stream = Stream.emits(chunks).flatMap(arr => Stream.chunk(Chunk.array(arr)))
    TestRuntime.run(stream.through(pipe).compile.to(Array).attempt)

  private val genDelimiter: Gen[Array[Byte]] =
    Gen.oneOf("\n\n", "\r\n\r\n", "\r\r").map(_.getBytes(UTF_8))

  private val genLineEnd: Gen[Array[Byte]] =
    Gen.oneOf("\n", "\r\n", "\r").map(_.getBytes(UTF_8))

  private def genEventOfExactBytes(n: Int): Gen[Array[Byte]] =
    if n <= 0 then Gen.const(Array.emptyByteArray)
    else
      for
        splitCount <- Gen.choose(1, math.min(n, 4))
        cuts       <- Gen.listOfN(splitCount - 1, Gen.choose(1, n)).map(cs => (0 :: n :: cs).distinct.sorted)
        lineEnds   <- Gen.listOfN(cuts.size - 1, genLineEnd)
        payloads   <- Gen.sequence[List[Array[Byte]], Array[Byte]](
                        cuts.sliding(2).toList.map {
                          case List(a, b) =>
                            val len = b - a
                            Gen.listOfN(len, Gen.choose('a', 'z').map(_.toByte)).map(_.toArray)
                          case _ => Gen.const(Array.emptyByteArray)
                        }
                      )
      yield
        val buf = new java.io.ByteArrayOutputStream()
        payloads.zip(lineEnds).zipWithIndex.foreach { case ((line, eol), idx) =>
          buf.write(line)
          if idx < payloads.size - 1 then buf.write(eol)
        }
        buf.toByteArray

  private final case class SseCase(
      kind: String,
      maxEventBytes: Int,
      raw: Array[Byte],
      chunks: List[Array[Byte]],
      expectTooLarge: Boolean
  )

  private val genSseCase: Gen[SseCase] =
    for
      maxBytes <- Gen.choose(4, 48)
      kind     <- Gen.oneOf("under-cap", "exact-cap", "over-cap", "multi-event-reset")
      raw <- kind match
               case "under-cap" =>
                 for
                   n   <- Gen.choose(1, maxBytes - 1)
                   ev  <- genEventOfExactBytes(n)
                   del <- genDelimiter
                 yield ev ++ del
               case "exact-cap" =>
                 for
                   ev  <- genEventOfExactBytes(maxBytes)
                   del <- genDelimiter
                 yield ev ++ del
               case "over-cap" =>
                 for
                   ev  <- genEventOfExactBytes(maxBytes + 1)
                   del <- genDelimiter
                 yield ev ++ del
               case _ => // multi-event-reset: 2 or 3 events each at exact maxBytes, separated by blank lines
                 for
                   ev1  <- genEventOfExactBytes(maxBytes)
                   del1 <- genDelimiter
                   ev2  <- genEventOfExactBytes(maxBytes)
                   del2 <- genDelimiter
                   ev3  <- genEventOfExactBytes(math.max(1, maxBytes - 1))
                   del3 <- genDelimiter
                 yield ev1 ++ del1 ++ ev2 ++ del2 ++ ev3 ++ del3
      chunks <- GenUtil.chunkSplits(raw)
    yield SseCase(kind, maxBytes, raw, chunks, expectTooLarge = kind == "over-cap")

  private given Shrink[SseCase] = Shrink.shrinkAny

  private def limitEventsLaw(mkPipe: (Int, String) => fs2.Pipe[IO, Byte, Byte]): Prop =
    forAll(genSseCase) { c =>
      val pipe       = mkPipe(c.maxEventBytes, "tools/call")
      val singleRes  = runLimitEvents(pipe, List(c.raw))
      val chunkedRes = runLimitEvents(pipe, c.chunks)

      val outcomeCheck =
        if c.expectTooLarge then
          val sTooLarge = singleRes.left.exists(_.isInstanceOf[McpClientError.TooLarge])
          val cTooLarge = chunkedRes.left.exists(_.isInstanceOf[McpClientError.TooLarge])
          Prop(sTooLarge && cTooLarge) :| s"expected TooLarge for max=${c.maxEventBytes}, single=$singleRes, chunked=$chunkedRes"
        else
          (singleRes, chunkedRes) match
            case (Right(sBytes), Right(cBytes)) =>
              Prop(java.util.Arrays.equals(sBytes, c.raw) && java.util.Arrays.equals(cBytes, c.raw)) :|
                s"output bytes differed under chunking (max=${c.maxEventBytes})"
            case _ =>
              Prop.falsified :| s"expected Right for ${c.kind} (max=${c.maxEventBytes}), single=$singleRes, chunked=$chunkedRes"

      Laws.tag(c.kind)(outcomeCheck)
    }

  propertyWithCoverage(
    "McpHttpClient.limitEvents is invariant to arbitrary chunk splits and enforces exact maxEventBytes with delimiter reset",
    Coverage.atLeast("under-cap", 0.15),
    Coverage.atLeast("exact-cap", 0.15),
    Coverage.atLeast("over-cap", 0.15),
    Coverage.atLeast("multi-event-reset", 0.15)
  ) {
    limitEventsLaw(McpHttpClient.limitEvents[IO])
  }

  // Negative controls (broken mutants)

  assertLawRejects(
    "negative control: McpHeaders encoder ignoring sentinel lookalikes fails round-trip law",
    roundTripProp(
      encode = s =>
        if s.nonEmpty && s.forall(c => c == ' ' || c == '\t' || (c >= 0x21 && c <= 0x7e)) &&
          s.head != ' ' && s.head != '\t' && s.last != ' ' && s.last != '\t'
        then s
        else "=?base64?" + Base64.getEncoder.encodeToString(s.getBytes(UTF_8)) + "?=",
      decode = McpHeaders.decode
    )
  )

  assertLawRejects(
    "negative control: prefix-matching Loopback.host mutant fails suffix-spoofing law",
    loopbackHostProp(
      checkHost = h => h.toLowerCase(Locale.ROOT).startsWith("localhost") || h.startsWith("127.0.0.1") || h.startsWith("[::1]"),
      checkOrigin = McpHttp.Loopback.origin
    )
  )

  assertLawRejects(
    "negative control: limitEvents mutant that never resets on blank lines fails multi-event-reset law",
    limitEventsLaw { (maxBytes, method) => in =>
      in.scan(0L)((n, _) => n + 1L).zip(in).flatMap { case (count, b) =>
        if count > maxBytes.toLong then Stream.raiseError[IO](McpClientError.TooLarge(method, maxBytes.toLong))
        else Stream.emit(b)
      }
    }
  )
