package ironmcp

import io.circe.{Decoder, Encoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.WireGen.given
import ironmcp.laws.{AlgebraicLaws, Coverage, GenUtil, LawSuite}
import ironmcp.protocol.*
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

/** Cross-platform (JVM, Scala Native, Scala.js) algebraic & wire-format law suite for `iron-mcp-protocol`. */
class ProtocolLawsSuite extends LawSuite:

  // --- Generators for protocol types ---

  private val alphaNum: Gen[Char] = Gen.oneOf(Gen.choose('a', 'z'), Gen.choose('A', 'Z'), Gen.choose('0', '9'))
  private val letter: Gen[Char]   = Gen.oneOf(Gen.choose('a', 'z'), Gen.choose('A', 'Z'))

  private val metaLabel: Gen[String] =
    for
      head <- letter
      mid  <- Gen.choose(0, 4).flatMap(Gen.listOfN(_, Gen.oneOf(alphaNum, Gen.const('-'))))
      tail <- Gen.option(alphaNum)
    yield tail.fold(head.toString)(t => s"$head${mid.mkString}$t")

  private val metaName: Gen[String] =
    for
      head <- alphaNum
      mid  <- Gen.choose(0, 5).flatMap(Gen.listOfN(_, Gen.oneOf(alphaNum, Gen.oneOf('-', '_', '.'))))
      tail <- Gen.option(alphaNum)
    yield tail.fold(head.toString)(t => s"$head${mid.mkString}$t")

  private val validMetaKey: Gen[MetaKey] =
    for
      withPrefix <- Gen.oneOf(false, true)
      prefix     <- if withPrefix then Gen.choose(1, 3).flatMap(Gen.listOfN(_, metaLabel)).map(_.mkString(".") + "/")
                    else Gen.const("")
      name       <- metaName
    yield (prefix + name).refineUnsafe[MetaKeyC]

  private val nonReservedMetaKey: Gen[MetaKey] =
    val allReserved = ReservedMeta.requestKeys ++ ReservedMeta.resultKeys + ReservedMeta.SubscriptionId
    validMetaKey.suchThat(!allReserved.contains(_))

  private val invalidMetaKey: Gen[String] = Gen.oneOf(
    "",
    ".leadingdot",
    "-leadingdash",
    "_leadingunder",
    "trailing-",
    "trailing.",
    "trailing_",
    "1digitprefix/name",
    "bad..prefix/name",
    "a-/name",
    "/nonprefix",
    "prefix/",
    "a/b/c",
    "space name",
    "prefix/bad$char"
  )

  private val metaObjectGen: Gen[MetaObject] =
    Gen.choose(0, 3)
      .flatMap(n => Gen.listOfN(n, Gen.zip(nonReservedMetaKey, PortableWireGen.anyJson)))
      .map(_.toMap)

  private val protocolVersionGen: Gen[ProtocolVersion] =
    for
      y <- Gen.choose(2020, 2035)
      m <- Gen.choose(1, 12)
      d <- Gen.choose(1, 28)
    yield f"$y%04d-$m%02d-$d%02d".refineUnsafe[ProtocolVersionC]

  private val progressTokenGen: Gen[ProgressToken] = Gen.oneOf(
    GenUtil.tiered(GenUtil.boundaryLongs(portable = true), Gen.choose(-100L, 100L), Gen.choose(-(1L << 53) + 1, (1L << 53) - 1))
      .map(ProgressToken.Num.apply),
    PortableWireGen.nonEmptyString.map(ProgressToken.Text.apply)
  )

  private val loggingLevelGen: Gen[LoggingLevel] = Gen.oneOf(LoggingLevel.values.toIndexedSeq)
  private val cacheScopeGen: Gen[CacheScope]     = Gen.oneOf(CacheScope.`public`, CacheScope.`private`)
  private val cacheTtlGen: Gen[CacheTtlMs] =
    Gen.oneOf(0L, 1L, 60000L, (1L << 53) - 1).map(_.refineUnsafe[CacheTtlMsC])

  private val mimeTypeGen: Gen[MimeType] =
    for
      t   <- Gen.oneOf("text", "application", "image", "audio")
      sub <- Gen.oneOf("plain", "json", "html", "vnd.mcp+json", "octet-stream")
      p   <- Gen.option(Gen.oneOf(";charset=utf-8", "; profile=mcp-app", "; name=\"a b\""))
    yield s"$t/$sub${p.getOrElse("")}".refineUnsafe[MimeTypeC]

  private val iconGen: Gen[Icon] =
    for
      src   <- PortableWireGen.nonEmptyString
      mime  <- Gen.option(mimeTypeGen)
      sizes <- Gen.option(Gen.choose(0, 2).flatMap(Gen.listOfN(_, PortableWireGen.nonEmptyString)))
      theme <- Gen.option(Gen.oneOf(IconTheme.light, IconTheme.dark))
    yield Icon(src, mime, sizes, theme)

  private val implGen: Gen[Implementation] =
    for
      name  <- PortableWireGen.nonEmptyString
      ver   <- PortableWireGen.nonEmptyString
      title <- Gen.option(PortableWireGen.nonEmptyString)
      desc  <- Gen.option(PortableWireGen.nonEmptyString)
      url   <- Gen.option(PortableWireGen.nonEmptyString)
      icons <- Gen.option(Gen.choose(0, 2).flatMap(Gen.listOfN(_, iconGen)))
    yield Implementation(name, ver, title, desc, url, icons)

  private val clientCapsGen: Gen[ClientCapabilities] =
    for
      roots   <- Gen.option(Gen.const(JsonObject.empty))
      samp    <- Gen.option(Gen.const(SamplingCapability()))
      elicit  <- Gen.option(Gen.zip(Gen.option(Gen.const(JsonObject.empty)), Gen.option(Gen.const(JsonObject.empty))).map(ElicitationCapability.apply))
    yield ClientCapabilities(roots = roots, sampling = samp, elicitation = elicit)

  private val serverCapsGen: Gen[ServerCapabilities] =
    for
      tools <- Gen.option(Gen.option(Gen.oneOf(true, false)).map(ToolsCapability.apply))
      res   <- Gen.option(Gen.zip(Gen.option(Gen.oneOf(true, false)), Gen.option(Gen.oneOf(true, false))).map(ResourcesCapability.apply))
      prm   <- Gen.option(Gen.option(Gen.oneOf(true, false)).map(PromptsCapability.apply))
      comp  <- Gen.option(Gen.const(JsonObject.empty))
    yield ServerCapabilities(tools = tools, resources = res, prompts = prm, completions = comp)

  private def opt50[A](g: Gen[A]): Gen[Option[A]] =
    Gen.oneOf(Gen.const(None), g.map(Some(_)))

  private val requestMetaGen: Gen[RequestMeta] =
    for
      ver   <- protocolVersionGen
      caps  <- clientCapsGen
      info  <- opt50(implGen)
      lvl   <- opt50(loggingLevelGen)
      ptok  <- opt50(progressTokenGen)
      extra <- metaObjectGen
    yield RequestMeta(ver, caps, info, lvl, ptok, extra)

  private val resultMetaGen: Gen[ResultMeta] =
    for
      info  <- opt50(implGen)
      subId <- opt50(PortableWireGen.requestId)
      extra <- metaObjectGen
    yield ResultMeta(info, subId, extra)

  private val notificationMetaGen: Gen[NotificationMeta] =
    for
      subId <- opt50(PortableWireGen.requestId)
      extra <- metaObjectGen
    yield NotificationMeta(subId, extra)

  private val loggingMsgGen: Gen[LoggingMessageParams] =
    for
      level  <- loggingLevelGen
      data   <- Gen.frequency(2 -> Gen.const(Json.Null), 3 -> PortableWireGen.anyJson)
      logger <- opt50(PortableWireGen.nonEmptyString)
      meta   <- opt50(notificationMetaGen)
    yield LoggingMessageParams(level, data, logger, meta)

  private val callToolResultGen: Gen[CallToolResult] =
    for
      txt     <- PortableWireGen.anyString
      struct  <- opt50(Gen.const(JsonObject("nullable" -> Json.Null, "ok" -> Json.True)))
      isError <- opt50(Gen.oneOf(true, false))
      meta    <- opt50(resultMetaGen)
    yield CallToolResult(List(ContentBlock.Text(txt)), struct, isError, ResultType.Complete, meta)

  private val discoverResultGen: Gen[DiscoverResult] =
    for
      vers  <- Gen.choose(1, 2).flatMap(Gen.listOfN(_, protocolVersionGen))
      caps  <- serverCapsGen
      ttl   <- cacheTtlGen
      scope <- cacheScopeGen
      instr <- opt50(PortableWireGen.nonEmptyString)
      meta  <- opt50(resultMetaGen)
    yield DiscoverResult(vers, caps, ttl, scope, instr, ResultType.Complete, meta)

  private val elicitFormGen: Gen[ElicitFormParams] =
    for
      msg  <- PortableWireGen.nonEmptyString
      meta <- opt50(metaObjectGen)
    yield ElicitFormParams(msg, ObjectSchema.empty, Some("form"), meta)

  // --- 1. WireCodec laws: round-trip, shallow None-omission, default-value decoding ---

  private def checkShallowNoneOmission[A <: Product](value: A, codec: WireCodec[A]): Prop =
    val obj = codec.encodeObject(value)
    val fields = value.productElementNames.zip(value.productIterator).toList
    fields.foldLeft(Prop.passed) { case (acc, (name, elem)) =>
      val present = obj.contains(name)
      val ok = elem match
        case None => !present
        case _    => present
      acc && (Prop(ok) :| s"field '$name' elem=$elem present=$present in ${Json.fromJsonObject(obj).noSpaces}")
    }

  propertyWithCoverage(
    "WireCodec: round-trip & shallow None-omission on LoggingMessageParams (preserving data: null)",
    Coverage.atLeast("data-null", 0.15),
    Coverage.atLeast("data-non-null", 0.25),
    Coverage.atLeast("logger-some", 0.25),
    Coverage.atLeast("logger-none", 0.25)
  ):
    val codec = summon[WireCodec[LoggingMessageParams]]
    forAll(loggingMsgGen): msg =>
      val encoded = Json.fromJsonObject(codec.encodeObject(msg))
      val decoded = encoded.as[LoggingMessageParams](using codec)
      Prop.classify(msg.data.isNull, "data-null", "data-non-null")(
        Prop.classify(msg.logger.isDefined, "logger-some", "logger-none") {
          (Prop(decoded == Right(msg)) :| s"round-trip failed: $decoded vs $msg") &&
          checkShallowNoneOmission(msg, codec) &&
          (Prop(encoded.hcursor.downField("data").focus.contains(msg.data)) :| "data field preserved verbatim")
        }
      )

  propertyWithCoverage(
    "WireCodec: round-trip & shallow None-omission on CallToolResult (preserving nested nulls in structuredContent)",
    Coverage.atLeast("structured-some", 0.25),
    Coverage.atLeast("structured-none", 0.25)
  ):
    val codec = summon[WireCodec[CallToolResult]]
    forAll(callToolResultGen): res =>
      val encoded = Json.fromJsonObject(codec.encodeObject(res))
      val decoded = encoded.as[CallToolResult](using codec)
      Prop.classify(res.structuredContent.isDefined, "structured-some", "structured-none") {
        (Prop(decoded == Right(res)) :| s"round-trip failed: $decoded vs $res") &&
        checkShallowNoneOmission(res, codec) &&
        (Prop(res.structuredContent.forall(_ =>
          encoded.hcursor.downField("structuredContent").downField("nullable").focus.contains(Json.Null)
        )) :| "nested null in structuredContent preserved")
      }

  propertyWithCoverage(
    "WireCodec: round-trip, shallow None-omission, and default-value decoding on DiscoverResult & ElicitFormParams",
    Coverage.atLeast("instructions-some", 0.25),
    Coverage.atLeast("instructions-none", 0.25)
  ):
    val discCodec   = summon[WireCodec[DiscoverResult]]
    val elicitCodec = summon[WireCodec[ElicitFormParams]]
    forAll(discoverResultGen, elicitFormGen): (disc, elicit) =>
      val discObj = discCodec.encodeObject(disc)
      val discNoDefault = Json.fromJsonObject(discObj.remove("resultType")).as[DiscoverResult](using discCodec)
      val elicitObj = elicitCodec.encodeObject(elicit)
      val elicitNoDefault = Json.fromJsonObject(elicitObj.remove("mode")).as[ElicitFormParams](using elicitCodec)
      Prop.classify(disc.instructions.isDefined, "instructions-some", "instructions-none") {
        (Prop(Json.fromJsonObject(discObj).as[DiscoverResult](using discCodec) == Right(disc)) :| "discover round-trip") &&
        checkShallowNoneOmission(disc, discCodec) &&
        (Prop(discNoDefault == Right(disc.copy(resultType = ResultType.Complete))) :| "discover default resultType") &&
        (Prop(Json.fromJsonObject(elicitObj).as[ElicitFormParams](using elicitCodec) == Right(elicit)) :| "elicit round-trip") &&
        checkShallowNoneOmission(elicit, elicitCodec) &&
        (Prop(elicitNoDefault == Right(elicit.copy(mode = Some("form")))) :| "elicit default mode")
      }

  // --- 2. ErrorCode retraction & JsonRpcError.isResourceNotFound ---

  propertyWithCoverage(
    "ErrorCode: fromInt/code retraction and Circe round-trip",
    Coverage.atLeast("specified", 0.25),
    Coverage.atLeast("other", 0.25)
  ):
    val intGen = Gen.frequency(
      2 -> Gen.oneOf(WireGen.specifiedErrorCodes.map(_.code)),
      2 -> Gen.choose(Int.MinValue, Int.MaxValue)
    )
    forAll(intGen): n =>
      val code = ErrorCode.fromInt(n)
      val isSpec = WireGen.specifiedErrorCodes.contains(code)
      Prop.classify(isSpec, "specified", "other") {
        (Prop(code.code == n) :| s"code.code ${code.code} != $n") &&
        (Prop(ErrorCode.fromInt(code.code) == code) :| s"retraction failed for $code") &&
        (Prop(code.asJson.as[ErrorCode] == Right(code)) :| s"circe round-trip failed for $code")
      }

  propertyWithCoverage(
    "JsonRpcError.isResourceNotFound satisfies its exact biconditional",
    Coverage.atLeast("resource-not-found", 0.08),
    Coverage.atLeast("invalid-params-uri", 0.08),
    Coverage.atLeast("invalid-params-no-uri", 0.08),
    Coverage.atLeast("other-code", 0.08)
  ):
    val errorGen = for
      msg  <- PortableWireGen.nonEmptyString
      err  <- Gen.oneOf(
        Gen.option(PortableWireGen.nonNullJson).map(d => JsonRpcError(ErrorCode.ResourceNotFound, msg, d)),
        PortableWireGen.anyString.map(u => JsonRpcError(ErrorCode.InvalidParams, msg, Some(Json.obj("uri" -> Json.fromString(u))))),
        Gen.oneOf(
          Gen.const(None),
          Gen.const(Some(Json.obj("uri" -> Json.fromInt(42)))),
          Gen.const(Some(Json.obj("other" -> Json.fromString("x"))))
        ).map(d => JsonRpcError(ErrorCode.InvalidParams, msg, d)),
        WireGen.errorCode
          .suchThat(c => c != ErrorCode.ResourceNotFound && c != ErrorCode.InvalidParams)
          .flatMap(c => Gen.option(PortableWireGen.nonNullJson).map(d => JsonRpcError(c, msg, d)))
      )
    yield err

    forAll(errorGen): err =>
      val hasUri   = err.data.exists(_.hcursor.get[String]("uri").isRight)
      val expected = err.code == ErrorCode.ResourceNotFound || (err.code == ErrorCode.InvalidParams && hasUri)
      val label = err.code match
        case ErrorCode.ResourceNotFound          => "resource-not-found"
        case ErrorCode.InvalidParams if hasUri   => "invalid-params-uri"
        case ErrorCode.InvalidParams             => "invalid-params-no-uri"
        case _                                   => "other-code"
      Prop.classify(true, label) {
        Prop(err.isResourceNotFound == expected) :| s"err=$err expected=$expected"
      }

  // --- 3. RequestId & ProgressToken kind preservation ---

  checkLaws(
    AlgebraicLaws.roundTrip[RequestId, Json]("RequestId", PortableWireGen.requestId)(_.asJson, _.as[RequestId])
  )

  private given Shrink[ProgressToken] = Shrink.withLazyList[ProgressToken] {
    case ProgressToken.Num(v)  => Shrink.shrink(v).to(LazyList).map(ProgressToken.Num.apply)
    case ProgressToken.Text(s) => Shrink.shrink(s)(using WireGen.shrinkNonEmptyString).to(LazyList).map(ProgressToken.Text.apply)
  }

  checkLaws(
    AlgebraicLaws.roundTrip[ProgressToken, Json]("ProgressToken", progressTokenGen)(_.asJson, _.as[ProgressToken])
  )

  propertyWithCoverage(
    "RequestId and ProgressToken preserve disjoint numeric vs string kind (even for numeric strings)",
    Coverage.atLeast("num", 0.25),
    Coverage.atLeast("numeric-text", 0.25)
  ):
    val numericOrText = Gen.oneOf(
      GenUtil.boundaryLongs(portable = true).map(Left(_)),
      GenUtil.boundaryLongs(portable = true).map(n => Right(n.toString.refineUnsafe[Not[Empty]]))
    )
    forAll(numericOrText): choice =>
      choice match
        case Left(n) =>
          val rid  = RequestId.Num(n)
          val ptok = ProgressToken.Num(n)
          Prop.classify(true, "num") {
            (Prop(rid.asJson.isNumber) :| "rid num encodes as number") &&
            (Prop(ptok.asJson.isNumber) :| "ptok num encodes as number") &&
            (Prop(io.circe.parser.decode[RequestId](rid.asJson.noSpaces) == Right(rid)) :| "rid num text round-trip") &&
            (Prop(io.circe.parser.decode[ProgressToken](ptok.asJson.noSpaces) == Right(ptok)) :| "ptok num text round-trip")
          }
        case Right(s) =>
          val rid  = RequestId.Text(s)
          val ptok = ProgressToken.Text(s)
          Prop.classify(true, "numeric-text") {
            (Prop(rid.asJson.isString) :| "rid text encodes as string") &&
            (Prop(ptok.asJson.isString) :| "ptok text encodes as string") &&
            (Prop(io.circe.parser.decode[RequestId](rid.asJson.noSpaces) == Right(rid)) :| "rid text never becomes num") &&
            (Prop(io.circe.parser.decode[ProgressToken](ptok.asJson.noSpaces) == Right(ptok)) :| "ptok text never becomes num")
          }

  // --- 4. Meta round-trip, spoofing-resistance, and MetaKey grammar ---

  propertyWithCoverage(
    "RequestMeta round-trips on disjoint extra and strips spoofed reserved keys from extra",
    Coverage.atLeast("info-some", 0.20),
    Coverage.atLeast("info-none", 0.20),
    Coverage.atLeast("extra-non-empty", 0.25)
  ):
    val spoofedInfo = Implementation("spoofed", "9.9.9").asJson
    forAll(requestMetaGen): meta =>
      val roundTrip = meta.asJson.as[RequestMeta]
      // Inject reserved keys into extra when typed fields are None — encoder must strip them!
      val poisonedExtra = meta.extra +
        (ReservedMeta.ClientInfo -> spoofedInfo) +
        (ReservedMeta.LogLevel -> Json.fromString("emergency")) +
        (ReservedMeta.ProgressToken -> Json.fromInt(999))
      val poisoned = meta.copy(clientInfo = None, logLevel = None, progressToken = None, extra = poisonedExtra)
      val poisonedRoundTrip = poisoned.asJson.as[RequestMeta]
      Prop.classify(meta.clientInfo.isDefined, "info-some", "info-none")(
        Prop.classify(meta.extra.nonEmpty, "extra-non-empty") {
          (Prop(roundTrip == Right(meta)) :| s"RequestMeta round-trip: $roundTrip") &&
          (Prop(poisonedRoundTrip == Right(meta.copy(clientInfo = None, logLevel = None, progressToken = None))) :|
            s"spoofed reserved keys leaked into typed fields: $poisonedRoundTrip")
        }
      )

  propertyWithCoverage(
    "ResultMeta and NotificationMeta round-trip and strip spoofed reserved keys from extra",
    Coverage.atLeast("result-sub-some", 0.20),
    Coverage.atLeast("result-sub-none", 0.20)
  ):
    val spoofedServer = Implementation("fake", "0.0.1").asJson
    forAll(resultMetaGen, notificationMetaGen): (rm, nm) =>
      val poisonedRm = rm.copy(
        serverInfo = None,
        subscriptionId = None,
        extra = rm.extra + (ReservedMeta.ServerInfo -> spoofedServer) + (ReservedMeta.SubscriptionId -> Json.fromInt(77))
      )
      val poisonedNm = nm.copy(
        subscriptionId = None,
        extra = nm.extra + (ReservedMeta.SubscriptionId -> Json.fromInt(88))
      )
      Prop.classify(rm.subscriptionId.isDefined, "result-sub-some", "result-sub-none") {
        (Prop(rm.asJson.as[ResultMeta] == Right(rm)) :| "ResultMeta round-trip") &&
        (Prop(poisonedRm.asJson.as[ResultMeta] == Right(rm.copy(serverInfo = None, subscriptionId = None))) :| "ResultMeta strips reserved extra") &&
        (Prop(nm.asJson.as[NotificationMeta] == Right(nm)) :| "NotificationMeta round-trip") &&
        (Prop(poisonedNm.asJson.as[NotificationMeta] == Right(nm.copy(subscriptionId = None))) :| "NotificationMeta strips reserved extra")
      }

  propertyWithCoverage(
    "MetaKey grammar: valid keys round-trip through MetaObject codec and invalid keys are rejected",
    Coverage.atLeast("prefixed", 0.20),
    Coverage.atLeast("unprefixed", 0.20)
  ):
    import MetaObject.given
    forAll(validMetaKey, invalidMetaKey, PortableWireGen.anyJson): (good, bad, value) =>
      val encoded = Map[MetaKey, Json](good -> value).asJson
      val badJson = Json.obj(bad -> value)
      Prop.classify((good: String).contains("/"), "prefixed", "unprefixed") {
        (Prop(encoded.as[MetaObject] == Right(Map(good -> value))) :| s"good key failed: $good") &&
        (Prop(badJson.as[MetaObject].isLeft) :| s"bad key accepted: '$bad'")
      }

  // --- 5. Iso8601Timestamp.fromEpochMillis validity & strict order preservation ---

  private val MinEpochMs: Long = -62167219200000L // 0000-01-01T00:00:00Z
  private val MaxEpochMs: Long = 253402300799999L // 9999-12-31T23:59:59.999Z

  private val epochMsGen: Gen[Long] =
    GenUtil.tiered(
      boundary = Gen.oneOf(
        MinEpochMs,
        MinEpochMs + 1L,
        -2208988800000L, // 1900-01-01 (non-leap century)
        -1L,
        0L,
        1L,
        951782400000L,   // 2000-02-29 (leap century)
        1709164800000L,  // 2024-02-29 (leap year)
        1709164800500L,
        MaxEpochMs - 1000L,
        MaxEpochMs
      ),
      nearMiss = Gen.choose(-86400000L * 400L, 86400000L * 400L),
      arbitrary = Gen.choose(MinEpochMs, MaxEpochMs)
    )

  /** Normalizes whole-second `...Z` to `....000Z` so ASCII order compares timestamps at uniform millisecond precision. */
  private def normalizeIso(ts: Iso8601Timestamp): String =
    val s: String = ts
    if s.contains(".") then s else s.dropRight(1) + ".000Z"

  propertyWithCoverage(
    "Iso8601Timestamp.fromEpochMillis produces valid timestamps and strictly preserves order across [0000..9999]",
    Coverage.atLeast("whole-second", 0.05),
    Coverage.atLeast("sub-second", 0.50),
    Coverage.atLeast("negative-epoch", 0.12),
    Coverage.atLeast("positive-epoch", 0.40)
  ):
    forAll(epochMsGen, epochMsGen): (t1, t2) =>
      val ts1 = Iso8601Timestamp.fromEpochMillis(t1)
      val ts2 = Iso8601Timestamp.fromEpochMillis(t2)
      val cmpEpoch = java.lang.Long.compare(t1, t2).sign
      val cmpNorm  = normalizeIso(ts1).compareTo(normalizeIso(ts2)).sign
      val sameSec  = (t1 % 1000L == 0L) == (t2 % 1000L == 0L)
      val rawOk    = !sameSec || ((ts1: String).compareTo(ts2: String).sign == cmpEpoch)
      Prop.classify(Math.floorMod(t1, 1000L) == 0L, "whole-second", "sub-second")(
        Prop.classify(t1 < 0L, "negative-epoch", "positive-epoch") {
          (Prop((ts1: String).refineEither[Iso8601TimestampC].isRight) :| s"invalid ts1: $ts1") &&
          (Prop((ts2: String).refineEither[Iso8601TimestampC].isRight) :| s"invalid ts2: $ts2") &&
          (Prop(cmpNorm == cmpEpoch) :| s"order mismatch: $t1 ($ts1) vs $t2 ($ts2)") &&
          (Prop(rawOk) :| s"raw order mismatch for same precision: $t1 ($ts1) vs $t2 ($ts2)")
        }
      )

  test("Iso8601Timestamp.fromEpochMillis rejects out-of-range years (< 0000 or > 9999)"):
    intercept[IllegalArgumentException](Iso8601Timestamp.fromEpochMillis(MinEpochMs - 1L))
    intercept[IllegalArgumentException](Iso8601Timestamp.fromEpochMillis(MaxEpochMs + 1L))

  // --- 6. JS-portable regexes in Refined.scala ---

  private val validToolName: Gen[String] =
    Gen.choose(1, 32).flatMap(Gen.listOfN(_, Gen.oneOf(alphaNum, Gen.oneOf('_', '.', '-')))).map(_.mkString)

  private val invalidToolName: Gen[String] = Gen.oneOf(
    "",
    "a" * 129,
    "has space",
    "bad/slash",
    "bad:colon",
    "emoji😀"
  )

  private val validBase64: Gen[String] =
    val b64 = Gen.oneOf(('A' to 'Z') ++ ('a' to 'z') ++ ('0' to '9') ++ Seq('+', '/'))
    for
      blocks <- Gen.choose(0, 6).flatMap(n => Gen.listOfN(n * 4, b64)).map(_.mkString)
      tail   <- Gen.oneOf(
        Gen.listOfN(4, b64).map(_.mkString),
        Gen.listOfN(3, b64).map(_.mkString + "="),
        Gen.listOfN(2, b64).map(_.mkString + "==")
      )
    yield blocks + tail

  private val invalidBase64: Gen[String] = Gen.oneOf(
    "",
    "A",
    "AB",
    "ABC",
    "A===",
    "AB=C",
    "====",
    "AB!D",
    "AB C"
  )

  propertyWithCoverage(
    "JS-portable refined regexes accept valid inputs and reject invalid inputs identically across JVM/Native/JS",
    Coverage.hit("checked", 10)
  ):
    val badVersion = Gen.oneOf("", "2026-7-28", "26-07-28", "2026/07/28", "2026-07-28T00:00:00Z")
    val badMime    = Gen.oneOf("", "text", "/plain", "text/", "text/plain;", "text /plain")
    val badIso     = Gen.oneOf("", "2026-07-28", "2026-13-01T00:00:00Z", "2026-07-28T25:00:00Z", "2026-07-28T00:00:00")
    forAll(
      Gen.zip(protocolVersionGen, badVersion),
      Gen.zip(validToolName, invalidToolName),
      Gen.zip(mimeTypeGen, badMime),
      Gen.zip(validBase64, invalidBase64),
      Gen.zip(epochMsGen.map(Iso8601Timestamp.fromEpochMillis), badIso)
    ): (ver, tool, mime, b64, iso) =>
      Prop.classify(true, "checked") {
        (Prop((ver._1: String).refineEither[ProtocolVersionC].isRight && ver._2.refineEither[ProtocolVersionC].isLeft) :| s"ver $ver") &&
        (Prop(tool._1.refineEither[ToolNameC].isRight && tool._2.refineEither[ToolNameC].isLeft) :| s"tool $tool") &&
        (Prop((mime._1: String).refineEither[MimeTypeC].isRight && mime._2.refineEither[MimeTypeC].isLeft) :| s"mime $mime") &&
        (Prop(b64._1.refineEither[Base64C].isRight && b64._2.refineEither[Base64C].isLeft) :| s"b64 $b64") &&
        (Prop((iso._1: String).refineEither[Iso8601TimestampC].isRight && iso._2.refineEither[Iso8601TimestampC].isLeft) :| s"iso $iso")
      }

  // --- 7. Negative-control mutation checks ---

  assertLawRejects(
    "mutant: RequestMeta encoder that forgets to strip reserved keys from extra is caught",
    forAll(requestMetaGen) { meta =>
      import MetaObject.given
      val brokenEnc: Encoder[RequestMeta] = m =>
        val reserved = Map[MetaKey, Json](
          ReservedMeta.ProtocolVersion    -> Json.fromString(m.protocolVersion),
          ReservedMeta.ClientCapabilities -> m.clientCapabilities.asJson
        ) ++ m.clientInfo.map(ReservedMeta.ClientInfo -> _.asJson)
        (m.extra ++ reserved).asJson // bug: does not strip ReservedMeta.requestKeys from extra
      val poisoned = meta.copy(
        clientInfo = None,
        extra = meta.extra + (ReservedMeta.ClientInfo -> Implementation("evil", "1.0").asJson)
      )
      val decoded = brokenEnc(poisoned).as[RequestMeta]
      Prop(decoded == Right(meta.copy(clientInfo = None, logLevel = None, progressToken = None)))
    }
  )

  assertLawRejects(
    "mutant: ErrorCode.fromInt dropping a specified code to Other is caught",
    forAll(Gen.oneOf(WireGen.specifiedErrorCodes)) { code =>
      val brokenFromInt: Int => ErrorCode = n =>
        if n == ErrorCode.CallbackEndpointError.code then ErrorCode.Other(n) else ErrorCode.fromInt(n)
      Prop(brokenFromInt(code.code) == code)
    }
  )

  assertLawRejects(
    "mutant: non-monotonic Iso8601Timestamp comparison without millisecond normalization is caught",
    forAll(Gen.choose(0L, 10000L).map(_ * 1000L)) { wholeSec =>
      val t1 = wholeSec
      val t2 = wholeSec + 1L
      val ts1: String = Iso8601Timestamp.fromEpochMillis(t1)
      val ts2: String = Iso8601Timestamp.fromEpochMillis(t2)
      Prop(ts1 < ts2)
    }
  )
