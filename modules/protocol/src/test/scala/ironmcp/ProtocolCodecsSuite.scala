package ironmcp

import io.circe.*
import io.circe.parser.decode
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import munit.FunSuite

class ProtocolCodecsSuite extends FunSuite:

  private def roundTrip[A: Encoder: Decoder](a: A): Unit =
    assertEquals(decode[A](a.asJson.noSpaces), Right(a))

  test("Common enums and models round-trip and reject invalid values"):
    roundTrip(Role.user)
    roundTrip(Role.assistant)
    assert(decode[Role]("\"system\"").isLeft)

    for lvl <- LoggingLevel.values do roundTrip(lvl)
    assert(decode[LoggingLevel]("\"bogus\"").isLeft)

    roundTrip(ResultType.Complete: ResultType)
    roundTrip(ResultType.InputRequired: ResultType)
    roundTrip(ResultType.Extension("ext"): ResultType)

    roundTrip(CacheScope.`public`)
    roundTrip(CacheScope.`private`)
    assert(decode[CacheScope]("\"shared\"").isLeft)
    assertEquals(CachePolicy.privateShortLived.cacheScope, CacheScope.`private`)

    roundTrip(IconTheme.light)
    roundTrip(IconTheme.dark)
    assert(decode[IconTheme]("\"neon\"").isLeft)

    roundTrip(Icon("https://example.com/icon.png", Some("image/png"), Some(List("16x16")), Some(IconTheme.dark)))
    roundTrip(Implementation("srv", "1.0", Some("Server"), Some("desc"), Some("https://example.com"), Some(List(Icon("https://example.com/i.png")))))

  test("Completion, Subscriptions, Prompts, Sampling, Notifications, Capabilities, Discover round-trip"):
    val meta = RequestMeta(LatestProtocolVersion, ClientCapabilities.none)
    roundTrip(CompletionReference.ForPrompt("p", Some("Prompt")): CompletionReference)
    roundTrip(CompletionReference.ForResourceTemplate("file:///a/{b}"): CompletionReference)
    assert(decode[CompletionReference]("""{"type":"ref/other"}""").isLeft)
    roundTrip(CompleteParams(CompletionReference.ForPrompt("p"), CompletionArgument("arg", "v"), meta, Some(CompletionContext(Some(Map("k" -> "v"))))))
    roundTrip(CompleteResult(Completion(List("a", "b"), Some(2L), Some(false))))

    roundTrip(SubscriptionFilter(Some(true), Some(false), Some(true), Some(List("file:///a"))))
    roundTrip(SubscriptionsListenParams(SubscriptionFilter(), meta))
    roundTrip(SubscriptionsListenResult(RequestId.Num(1L), Some(Implementation("s", "1"))))
    assert(decode[SubscriptionsListenResult]("""{"resultType":"complete","_meta":{}}""").isLeft)

    roundTrip(PromptArgument("a", Some("A"), Some("desc"), Some(true)))
    roundTrip(Prompt("p", Some("Title"), Some("desc"), Some(List(PromptArgument("a")))))
    roundTrip(PromptMessage(Role.user, ContentBlock.Text("hi")))

    roundTrip(ModelHint(Some("claude")))
    roundTrip(ModelPreferences(Some(List(ModelHint(Some("m")))), Some(0.5), Some(0.5), Some(0.5)))

    roundTrip(ProgressParams(ProgressToken.Text("t"), 1.0, Some(2.0), Some("halfway")))
    roundTrip(CancelledParams(RequestId.Num(3L), Some("timeout")))
    roundTrip(LoggingMessageParams(LoggingLevel.info, Json.fromString("ok"), Some("app")))

    roundTrip(ServerCapabilities(Some(ToolsCapability(Some(true))), Some(ResourcesCapability(Some(true), Some(true))), Some(PromptsCapability(Some(true))), Some(JsonObject.empty), None, None, Some(Map("ext" -> JsonObject.empty))))
    val cc = ClientCapabilities(Some(JsonObject.empty), Some(SamplingCapability()), Some(ElicitationCapability()), None, Some(Map("ext" -> JsonObject.empty)))
    roundTrip(cc)
    assert(cc.supportsSampling && cc.supportsElicitation && cc.supportsRoots)
    roundTrip(DiscoverResult(List(LatestProtocolVersion), ServerCapabilities(), 60000L, CacheScope.`public`, Some("hi")))

  test("Content blocks, JsonRpc, Meta, ToolOutput, Elicitation, Schema round-trip"):
    roundTrip(Annotations(Some(List(Role.user)), Some(0.8), Some("2026-01-01T00:00:00Z")))
    val ann = Some(Annotations(Some(List(Role.assistant))))
    roundTrip(ContentBlock.Text("hi", ann): ContentBlock)
    roundTrip(ContentBlock.Image("YWJj", "image/png", ann): ContentBlock)
    roundTrip(ContentBlock.Audio("YWJj", "audio/mp3", ann): ContentBlock)
    assert(decode[ContentBlock]("""{"type":"unknown"}""").isLeft)

    roundTrip(ResourceContents.Text("file:///a", "hi", Some("text/plain")): ResourceContents)
    roundTrip(ResourceContents.Blob("file:///b", "AQID", Some("application/octet-stream")): ResourceContents)
    assert(decode[ResourceContents]("""{"uri":"file:///c"}""").isLeft)

    val req: JsonRpcMessage = JsonRpcMessage.Request(RequestId.Text("r1"), "ping", Some(Json.obj()))
    val not: JsonRpcMessage = JsonRpcMessage.Notification("notifications/ping", None)
    val ok: JsonRpcMessage  = JsonRpcMessage.Success(RequestId.Num(1L), Json.obj())
    val err: JsonRpcMessage = JsonRpcMessage.Failure(None, JsonRpcError(ErrorCode.InternalError, "boom", Some(Json.obj("k" -> "v".asJson))))
    for m <- List(req, not, ok, err) do roundTrip(m)
    assert(decode[JsonRpcMessage]("""{"jsonrpc":"1.0","id":1,"method":"ping"}""").isLeft)
    assert(decode[JsonRpcMessage]("""{"jsonrpc":"2.0","id":null,"method":"ping"}""").isLeft)
    assert(decode[JsonRpcMessage]("""{"jsonrpc":"2.0","id":1,"result":{},"error":{"code":-32600,"message":"bad"}}""").isLeft)
    assert(decode[JsonRpcMessage]("""{"jsonrpc":"2.0","id":1,"result":null,"error":{"code":-32600,"message":"bad"}}""").isLeft)
    assert(decode[JsonRpcMessage]("""{"jsonrpc":"2.0","id":1,"result":{},"error":null}""").isLeft)
    assert(decode[JsonRpcMessage]("""{"jsonrpc":"2.0","id":null,"result":{}}""").isLeft)
    assert(decode[JsonRpcMessage]("""{"jsonrpc":"2.0","id":1,"error":null}""").isLeft)
    assertEquals(
      decode[JsonRpcMessage]("""{"jsonrpc":"2.0","id":1,"result":null}"""),
      Right(JsonRpcMessage.Success(RequestId.Num(1L), Json.Null))
    )
    assert(decode[RequestId]("true").isLeft)
    assert(decode[ProgressToken]("true").isLeft)
    assertEquals(ErrorCode.fromInt(-32099).code, -32099)
    assertEquals(ErrorCode.fromInt(42).code, 42)

    val keyX: MetaKey = "x"
    val keyY: MetaKey = "y"
    roundTrip(RequestMeta(LatestProtocolVersion, ClientCapabilities(), Some(Implementation("c", "1")), None, Some(ProgressToken.Num(5L)), Map(keyX -> Json.True)))
    roundTrip(ResultMeta(Some(Implementation("s", "1")), Some(RequestId.Num(6L)), Map(keyY -> Json.False)))
    assertEquals(ToolAnnotations().readOnlyHint, None)
    assertEquals(ToolOutput.raw.schema, None)
    assertEquals(ToolOutput.text.result("ok").content.size, 1)
    assertEquals(CallToolResult.failed("bad").isError, Some(true))
    roundTrip(ElicitResult(ElicitAction.Accept, Some(JsonObject("a" -> "b".asJson))))
    roundTrip(ElicitResult(ElicitAction.Decline))
    roundTrip(ElicitResult(ElicitAction.Cancel))
    assert(decode[ElicitAction]("\"skip\"").isLeft)
    assert(summon[JsonSchemaOf[Option[Int]]].schema.asJson.noSpaces.contains("integer"))

  test("Iso8601Timestamp round-trips, rejects invalid inputs, and formats epoch millis"):
    val utc: Iso8601Timestamp        = "2026-10-22T14:03:07Z"
    val fractional: Iso8601Timestamp = "2026-10-22T14:03:07.123Z"
    val plusOffset: Iso8601Timestamp = "2026-10-22T14:03:07+02:00"
    val negOffset: Iso8601Timestamp  = "2026-10-22T14:03:07-05:30"
    for ts <- List(utc, fractional, plusOffset, negOffset) do roundTrip(ts)

    assert(decode[Iso8601Timestamp]("1730847000").isLeft)
    assert(decode[Iso8601Timestamp]("\"2026-10-22\"").isLeft)
    assert(decode[Iso8601Timestamp]("\"2026-10-22T14:03:07\"").isLeft)
    assert(decode[Iso8601Timestamp]("\"2026-13-01T00:00:00Z\"").isLeft)
    assert(decode[Iso8601Timestamp]("\"2026-10-22T25:00:00Z\"").isLeft)

    assertEquals(Iso8601Timestamp.fromEpochMillis(0L): String, "1970-01-01T00:00:00Z")
    assertEquals(Iso8601Timestamp.fromEpochMillis(1730847000000L): String, "2024-11-05T22:50:00Z")
    assertEquals(Iso8601Timestamp.fromEpochMillis(1730847000005L): String, "2024-11-05T22:50:00.005Z")
    assertEquals(Iso8601Timestamp.fromEpochMillis(1730847000123L): String, "2024-11-05T22:50:00.123Z")
    assertEquals(Iso8601Timestamp.fromEpochMillis(1709164800000L): String, "2024-02-29T00:00:00Z")
    assertEquals(Iso8601Timestamp.fromEpochMillis(4107456000000L): String, "2100-02-28T00:00:00Z")
    assertEquals(Iso8601Timestamp.fromEpochMillis(4107542400000L): String, "2100-03-01T00:00:00Z")
    assertEquals(Iso8601Timestamp.fromEpochMillis(-1L): String, "1969-12-31T23:59:59.999Z")
    assertEquals(Iso8601Timestamp.fromEpochMillis(-86400000L): String, "1969-12-31T00:00:00Z")
    intercept[IllegalArgumentException](Iso8601Timestamp.fromEpochMillis(Long.MaxValue)): Unit
    intercept[IllegalArgumentException](Iso8601Timestamp.fromEpochMillis(-62167219200001L)): Unit

  test("ToolName allows dots per SEP-986 and MetaKey requires a non-empty name"):
    assert(decode[ToolName]("\"admin.tools_list-v2\"").isRight)
    assert(decode[ToolName]("\"a.b\"").isRight)
    assert(decode[ToolName]("\"\"").isLeft)
    assert(decode[ToolName]("\"bad/name\"").isLeft)
    assert(decode[ToolName]("\"" + ("a" * 129) + "\"").isLeft)

    assert(decode[MetaKey]("\"x\"").isRight)
    assert(decode[MetaKey]("\"io.modelcontextprotocol/serverInfo\"").isRight)
    assert(decode[MetaKey]("\"prefix/a\"").isRight)
    assert(decode[MetaKey]("\"\"").isLeft)
    assert(decode[MetaKey]("\"prefix/\"").isLeft)
    assert(decode[MetaKey]("\"a.b/\"").isLeft)

  test("ClientCapabilities elicitation form vs URL-only and InputRequiredResult resultType"):
    val urlOnly  = ClientCapabilities(elicitation = Some(ElicitationCapability(url = Some(JsonObject.empty))))
    val formOnly = ClientCapabilities(elicitation = Some(ElicitationCapability(form = Some(JsonObject.empty))))
    val emptyObj = ClientCapabilities(elicitation = Some(ElicitationCapability()))
    val both     = ClientCapabilities(elicitation = Some(ElicitationCapability(form = Some(JsonObject.empty), url = Some(JsonObject.empty))))

    assert(!urlOnly.supportsElicitation)
    assert(!ClientCapabilityNeeded.Elicitation.satisfiedBy(urlOnly))
    assert(ClientCapabilityNeeded.ElicitationUrl.satisfiedBy(urlOnly))

    assert(formOnly.supportsElicitation)
    assert(ClientCapabilityNeeded.Elicitation.satisfiedBy(formOnly))
    assert(!ClientCapabilityNeeded.ElicitationUrl.satisfiedBy(formOnly))

    assert(emptyObj.supportsElicitation)
    assert(ClientCapabilityNeeded.Elicitation.satisfiedBy(emptyObj))
    assert(!ClientCapabilityNeeded.ElicitationUrl.satisfiedBy(emptyObj))

    assert(both.supportsElicitation)
    assert(ClientCapabilityNeeded.Elicitation.satisfiedBy(both))
    assert(ClientCapabilityNeeded.ElicitationUrl.satisfiedBy(both))

    assert(!ClientCapabilities.none.supportsElicitation)
    assert(!ClientCapabilityNeeded.Elicitation.satisfiedBy(ClientCapabilities.none))

    roundTrip(InputRequiredResult(inputRequests = Some(Map("k" -> Json.obj())), requestState = Some("s")))
    assert(decode[InputRequiredResult]("""{"resultType":"complete"}""").isLeft)
    assert(decode[InputRequiredResult]("""{"resultType":"task"}""").isLeft)
    assert(decode[InputRequiredResult]("""{}""").isLeft)
    assertEquals(
      decode[InputRequiredResult]("""{"resultType":"input_required"}"""),
      Right(InputRequiredResult())
    )

  test("omitted defaulted fields decode using Scala defaults"):
    assertEquals(
      decode[DiscoverResult]("""{"supportedVersions":["2026-07-28"],"capabilities":{},"ttlMs":60000,"cacheScope":"public"}"""),
      Right(DiscoverResult(List(LatestProtocolVersion), ServerCapabilities.none, 60000L, CacheScope.`public`))
    )
    assertEquals(
      decode[ListToolsResult]("""{"tools":[],"ttlMs":0,"cacheScope":"private"}"""),
      Right(ListToolsResult(Nil, 0L, CacheScope.`private`))
    )
    assertEquals(
      decode[CallToolResult]("""{"content":[{"type":"text","text":"ok"}]}"""),
      Right(CallToolResult(List(ContentBlock.Text("ok"))))
    )
    assertEquals(
      decode[ListResourcesResult]("""{"resources":[],"ttlMs":0,"cacheScope":"private"}"""),
      Right(ListResourcesResult(Nil, 0L, CacheScope.`private`))
    )
    assertEquals(
      decode[ListResourceTemplatesResult]("""{"resourceTemplates":[],"ttlMs":0,"cacheScope":"private"}"""),
      Right(ListResourceTemplatesResult(Nil, 0L, CacheScope.`private`))
    )
    assertEquals(
      decode[ReadResourceResult]("""{"contents":[],"ttlMs":0,"cacheScope":"private"}"""),
      Right(ReadResourceResult(Nil, 0L, CacheScope.`private`))
    )
    assertEquals(
      decode[ListPromptsResult]("""{"prompts":[],"ttlMs":0,"cacheScope":"private"}"""),
      Right(ListPromptsResult(Nil, 0L, CacheScope.`private`))
    )
    assertEquals(
      decode[GetPromptResult]("""{"messages":[]}"""),
      Right(GetPromptResult(Nil))
    )
    assertEquals(
      decode[CompleteResult]("""{"completion":{"values":["a"]}}"""),
      Right(CompleteResult(Completion(List("a"))))
    )
    assertEquals(
      decode[ElicitFormParams]("""{"message":"hi","requestedSchema":{"type":"object"}}"""),
      Right(ElicitFormParams("hi", ObjectSchema.empty, Some("form")))
    )
    assertEquals(
      decode[ElicitUrlParams]("""{"message":"sign in","url":"https://example.com","elicitationId":"e1"}"""),
      Right(ElicitUrlParams("sign in", "https://example.com", "e1", "url"))
    )

  test("protocol models omit None fields on direct .asJson encoding"):
    val meta = RequestMeta(LatestProtocolVersion, ClientCapabilities.none)
    val values: List[(String, Json)] = List(
      "DiscoverResult"             -> DiscoverResult(List(LatestProtocolVersion), ServerCapabilities.none, 60000L, CacheScope.`public`).asJson,
      "ListToolsResult"            -> ListToolsResult(List(Tool("echo", ObjectSchema.empty)), 0L, CacheScope.`private`).asJson,
      "CallToolResult"             -> CallToolResult(List(ContentBlock.Text("ok"))).asJson,
      "ListResourcesResult"        -> ListResourcesResult(List(Resource("file:///a", "a")), 0L, CacheScope.`private`).asJson,
      "ListResourceTemplatesResult" -> ListResourceTemplatesResult(List(ResourceTemplate("file:///{x}", "t")), 0L, CacheScope.`private`).asJson,
      "ReadResourceResult"         -> ReadResourceResult(List(ResourceContents.Text("file:///a", "hi")), 0L, CacheScope.`private`).asJson,
      "ListPromptsResult"          -> ListPromptsResult(List(Prompt("p", arguments = Some(List(PromptArgument("a"))))), 0L, CacheScope.`private`).asJson,
      "GetPromptResult"            -> GetPromptResult(List(PromptMessage(Role.user, ContentBlock.Text("hi")))).asJson,
      "CompleteResult"             -> CompleteResult(Completion(List("a"))).asJson,
      "InputRequiredResult"        -> InputRequiredResult().asJson,
      "ElicitFormParams"           -> ElicitFormParams("m", ObjectSchema.empty, mode = None).asJson,
      "ElicitUrlParams"            -> ElicitUrlParams("m", "https://example.com", "id").asJson,
      "ElicitResult"               -> ElicitResult(ElicitAction.Decline).asJson,
      "ContentBlock.Link"          -> (ContentBlock.Link(Resource("file:///a", "a")): ContentBlock).asJson,
      "Implementation"             -> Implementation("srv", "1.0").asJson,
      "Icon"                       -> Icon("https://example.com/i.png").asJson,
      "Annotations"                -> Annotations().asJson,
      "ServerCapabilities"         -> ServerCapabilities(Some(ToolsCapability()), Some(ResourcesCapability()), Some(PromptsCapability())).asJson,
      "ClientCapabilities"         -> ClientCapabilities(sampling = Some(SamplingCapability()), elicitation = Some(ElicitationCapability())).asJson,
      "ToolAnnotations"            -> ToolAnnotations().asJson,
      "CompletionContext"          -> CompletionContext().asJson,
      "ModelPreferences"           -> ModelPreferences(hints = Some(List(ModelHint()))).asJson,
      "CreateMessageParams"        -> CreateMessageParams(List(SamplingMessage(Role.user, ContentBlock.Text("hi"))), 16).asJson,
      "CreateMessageResult"        -> CreateMessageResult(Role.assistant, ContentBlock.Text("ok"), "m").asJson,
      "CancelledParams"            -> CancelledParams(RequestId.Num(1L)).asJson,
      "ProgressParams"             -> ProgressParams(ProgressToken.Num(1L), 1.0).asJson,
      "LoggingMessageParams"       -> LoggingMessageParams(LoggingLevel.info, Json.fromString("ok")).asJson,
      "ResourceUpdatedParams"      -> ResourceUpdatedParams("file:///a").asJson,
      "ListChangedParams"          -> ListChangedParams().asJson,
      "SubscriptionsAcknowledged"  -> SubscriptionsAcknowledgedParams(SubscriptionFilter()).asJson,
      "Root"                       -> Root("file:///tmp").asJson,
      "ListRootsResult"            -> ListRootsResult(List(Root("file:///tmp"))).asJson,
      "CallToolParams"             -> CallToolParams("echo", meta).asJson,
      "GetPromptParams"            -> GetPromptParams("p", meta).asJson,
      "ReadResourceParams"         -> ReadResourceParams("file:///a", meta).asJson
    )
    values.foreach { (label, json) =>
      assert(!json.noSpaces.contains("null"), s"$label emitted null: ${json.noSpaces}")
    }

  test("non-Option Json fields and nested payload nulls survive .asJson encoding"):
    val logMsg = LoggingMessageParams(LoggingLevel.info, Json.Null)
    val logJson = logMsg.asJson
    assertEquals(logJson.hcursor.downField("data").focus, Some(Json.Null))
    assertEquals(logJson.hcursor.downField("logger").focus, None)
    assertEquals(logJson.as[LoggingMessageParams], Right(logMsg))

    val req = InputRequest("custom/method", Some(Json.obj("nested" -> Json.Null)))
    assertEquals(req.asJson.hcursor.downField("params").downField("nested").focus, Some(Json.Null))
    assertEquals(req.asJson.as[InputRequest], Right(req))

    val noParams = InputRequest("roots/list")
    assertEquals(noParams.asJson.hcursor.downField("params").focus, None)
    assertEquals(decode[InputRequest]("""{"method":"roots/list"}"""), Right(noParams))
    assertEquals(noParams.asJson.as[InputRequest], Right(noParams))

    val meta = RequestMeta(LatestProtocolVersion, ClientCapabilities.none, extra = Map(("custom" : MetaKey) -> Json.Null))
    val callParams = CallToolParams("echo", meta, arguments = Some(JsonObject("nullable" -> Json.Null)))
    val callJson = callParams.asJson
    assertEquals(callJson.hcursor.downField("arguments").downField("nullable").focus, Some(Json.Null))
    assertEquals(callJson.hcursor.downField("_meta").downField("custom").focus, Some(Json.Null))
    assertEquals(callJson.hcursor.downField("requestState").focus, None)

    val toolRes = CallToolResult(List(ContentBlock.Text("ok")), structuredContent = Some(JsonObject("empty" -> Json.Null)))
    val resJson = toolRes.asJson
    assertEquals(resJson.hcursor.downField("structuredContent").downField("empty").focus, Some(Json.Null))
    assertEquals(resJson.hcursor.downField("isError").focus, None)

    val elicitRes = ElicitResult(ElicitAction.Accept, Some(JsonObject("note" -> Json.Null)))
    assertEquals(elicitRes.asJson.hcursor.downField("content").downField("note").focus, Some(Json.Null))

    val sampleParams = CreateMessageParams(
      List(SamplingMessage(Role.user, ContentBlock.Text("hi"))),
      32,
      metadata = Some(JsonObject("tag" -> Json.Null))
    )
    assertEquals(sampleParams.asJson.hcursor.downField("metadata").downField("tag").focus, Some(Json.Null))
    assertEquals(sampleParams.asJson.hcursor.downField("systemPrompt").focus, None)

  test("Base64 rejects empty strings, bad lengths, and invalid padding"):
    for valid <- List("YWJj", "aGk=", "YQ==", "AQID", "AAH/", "YWJjZA==") do
      assert(decode[Base64](s"\"$valid\"").isRight, s"expected valid base64: $valid")
    for invalid <- List("", "abc", "ab=", "====", "YWJ=YWJj", "YWJj=", "YWJ!") do
      assert(decode[Base64](s"\"$invalid\"").isLeft, s"expected invalid base64: $invalid")

  test("shared numeric refinements enforce bounds on decode"):
    assert(decode[NonNegativeLong]("0").isRight)
    assert(decode[NonNegativeLong]("42").isRight)
    assert(decode[NonNegativeLong]("-1").isLeft)

    assert(decode[PositiveLong]("1").isRight)
    assert(decode[PositiveLong]("0").isLeft)
    assert(decode[PositiveLong]("-1").isLeft)

    assert(decode[NonNegativeInt]("0").isRight)
    assert(decode[NonNegativeInt]("5").isRight)
    assert(decode[NonNegativeInt]("-1").isLeft)

    assert(decode[PositiveInt]("1").isRight)
    assert(decode[PositiveInt]("0").isLeft)
    assert(decode[PositiveInt]("-5").isLeft)

    assert(decode[UnitInterval]("0.0").isRight)
    assert(decode[UnitInterval]("0.5").isRight)
    assert(decode[UnitInterval]("1.0").isRight)
    assert(decode[UnitInterval]("-0.01").isLeft)
    assert(decode[UnitInterval]("1.01").isLeft)

  test("tightened protocol models reject out-of-range and malformed wire values"):
    assert(decode[Annotations]("""{"priority":-0.1}""").isLeft)
    assert(decode[Annotations]("""{"priority":1.1}""").isLeft)
    assert(decode[Annotations]("""{"lastModified":"not-a-timestamp"}""").isLeft)
    assert(decode[Annotations]("""{"priority":0.0,"lastModified":"2026-07-28T12:00:00Z"}""").isRight)

    assert(decode[Resource]("""{"uri":"file:///a","name":"a","size":-1}""").isLeft)
    assert(decode[Resource]("""{"uri":"file:///a","name":"a","size":0}""").isRight)

    assert(decode[Completion]("""{"values":[],"total":-1}""").isLeft)
    assert(decode[Completion]("""{"values":[],"total":0}""").isRight)

    assert(decode[ProgressParams]("""{"progressToken":1,"progress":0.5,"total":-1.0}""").isLeft)
    assert(decode[ProgressParams]("""{"progressToken":1,"progress":0.5,"total":0.0}""").isRight)

    assert(decode[ModelPreferences]("""{"costPriority":-0.1}""").isLeft)
    assert(decode[ModelPreferences]("""{"speedPriority":1.5}""").isLeft)
    assert(decode[ModelPreferences]("""{"intelligencePriority":2.0}""").isLeft)

    assert(decode[CreateMessageParams]("""{"messages":[],"maxTokens":0}""").isLeft)
    assert(decode[CreateMessageParams]("""{"messages":[],"maxTokens":-10}""").isLeft)
    assert(decode[CreateMessageParams]("""{"messages":[],"maxTokens":1}""").isRight)

    assert(decode[Tool]("""{"name":"t","inputSchema":{"type":"object"},"outputSchema":{"type":"string"}}""").isLeft)
    assert(decode[Tool]("""{"name":"t","inputSchema":{"type":"object"},"outputSchema":{"type":"object"}}""").isRight)

    assert(decode[CallToolResult]("""{"content":[],"structuredContent":"not-an-object"}""").isLeft)
    assert(decode[CallToolResult]("""{"content":[],"structuredContent":[1,2]}""").isLeft)
    assert(decode[CallToolResult]("""{"content":[],"structuredContent":{"ok":true}}""").isRight)

    assert(decode[ElicitFormParams]("""{"message":"","requestedSchema":{"type":"object"}}""").isLeft)
    assert(decode[ElicitFormParams]("""{"message":"hi","requestedSchema":{"type":"object"},"mode":"url"}""").isLeft)
    assert(decode[ElicitFormParams]("""{"message":"hi","requestedSchema":{"type":"object"},"mode":"form"}""").isRight)

    assert(decode[ElicitUrlParams]("""{"message":"","url":"https://example.com","elicitationId":"e1"}""").isLeft)
    assert(decode[ElicitUrlParams]("""{"message":"hi","url":"","elicitationId":"e1"}""").isLeft)
    assert(decode[ElicitUrlParams]("""{"message":"hi","url":"https://example.com","elicitationId":""}""").isLeft)
    assert(decode[ElicitUrlParams]("""{"message":"hi","url":"https://example.com","elicitationId":"e1","mode":"form"}""").isLeft)
    assert(decode[ElicitUrlParams]("""{"message":"hi","url":"https://example.com","elicitationId":"e1","mode":"url"}""").isRight)

    assertEquals(InputRequest.needsOf(InputRequest("roots/list")), Some(ClientCapabilityNeeded.Roots))
    assertEquals(InputRequest.needsOf(InputRequest("elicitation/create")), Some(ClientCapabilityNeeded.Elicitation))
    assertEquals(
      InputRequest.needsOf(InputRequest.elicitUrl(ElicitUrlParams("Sign in", "https://example.com", "e1"))),
      Some(ClientCapabilityNeeded.ElicitationUrl)
    )

  test("isResourceNotFound: -32602 naming a uri (SEP-2164) or the older -32002, and nothing else"):
    def error(raw: String) = io.circe.parser.decode[JsonRpcError](raw).fold(e => fail("not an error", e), identity)
    assert(error("""{"code":-32602,"message":"Resource not found","data":{"uri":"file:///nope"}}""").isResourceNotFound)
    assert(error("""{"code":-32002,"message":"Resource not found"}""").isResourceNotFound)
    assert(!error("""{"code":-32602,"message":"bad cursor"}""").isResourceNotFound)
    assert(!error("""{"code":-32602,"message":"bad cursor","data":{"cursor":"x"}}""").isResourceNotFound)
    assert(!error("""{"code":-32603,"message":"internal error","data":{"uri":"file:///nope"}}""").isResourceNotFound)

  test("SEP-3415 general-purpose error codes round-trip via fromInt and JSON"):
    val codes = List(
      ErrorCode.NotFound              -> -32023,
      ErrorCode.Forbidden             -> -32024,
      ErrorCode.ResourceExhausted     -> -32025,
      ErrorCode.Unsupported           -> -32026,
      ErrorCode.CallbackEndpointError -> -32027
    )
    codes.foreach { (expected, raw) =>
      assertEquals(expected.code, raw)
      assertEquals(ErrorCode.fromInt(raw), expected)
      roundTrip(expected)
      roundTrip(JsonRpcError(expected, "problem", Some(Json.obj("detail" -> "x".asJson))))
    }

  test("SubscriptionFilter.eventsListChanged round-trips and omits None"):
    val withEvents = SubscriptionFilter(
      toolsListChanged = Some(true),
      eventsListChanged = Some(true)
    )
    roundTrip(withEvents)
    assertEquals(withEvents.asJson.hcursor.get[Boolean]("eventsListChanged"), Right(true))

    val disabled = SubscriptionFilter(eventsListChanged = Some(false))
    roundTrip(disabled)
    assertEquals(disabled.asJson.hcursor.get[Boolean]("eventsListChanged"), Right(false))

    val omitted = SubscriptionFilter(toolsListChanged = Some(true))
    assertEquals(omitted.asJson.hcursor.downField("eventsListChanged").focus, None)
    assertEquals(decode[SubscriptionFilter]("""{"toolsListChanged":true}"""), Right(omitted))

  test("SubscriptionFilter.taskIds round-trips, omits None, and rejects empty ids"):
    val withTasks = SubscriptionFilter(
      toolsListChanged = Some(true),
      taskIds = Some(List("task-1", "task-2"))
    )
    roundTrip(withTasks)
    assertEquals(withTasks.asJson.hcursor.get[List[String]]("taskIds"), Right(List("task-1", "task-2")))

    val meta = RequestMeta(LatestProtocolVersion, ClientCapabilities.none)
    roundTrip(SubscriptionsListenParams(withTasks, meta))
    roundTrip(SubscriptionsAcknowledgedParams(SubscriptionFilter(taskIds = Some(List("task-1")))))

    val emptyList = SubscriptionFilter(taskIds = Some(Nil))
    roundTrip(emptyList)
    assertEquals(emptyList.asJson.hcursor.get[List[String]]("taskIds"), Right(Nil))

    val absent = SubscriptionFilter(toolsListChanged = Some(true))
    assertEquals(absent.asJson.hcursor.downField("taskIds").focus, None)
    assertEquals(decode[SubscriptionFilter]("""{"toolsListChanged":true}"""), Right(absent))

    assert(decode[SubscriptionFilter]("""{"taskIds":[""]}""").isLeft)

  test("optional _meta on sampling, elicitation, and roots round-trips and omits None (PR #3469)"):
    val meta: MetaObject = Map(
      ("example.com/trace" : MetaKey) -> Json.fromString("abc-123"),
      ("nullable" : MetaKey)          -> Json.Null
    )

    val sampleAbsent  = CreateMessageParams(List(SamplingMessage(Role.user, ContentBlock.Text("hi"))), 16)
    val samplePresent = sampleAbsent.copy(_meta = Some(meta))
    assertEquals(sampleAbsent.asJson.hcursor.downField("_meta").focus, None)
    roundTrip(sampleAbsent)
    roundTrip(samplePresent)
    assertEquals(samplePresent.asJson.hcursor.downField("_meta").downField("example.com/trace").as[String], Right("abc-123"))
    assertEquals(samplePresent.asJson.hcursor.downField("_meta").downField("nullable").focus, Some(Json.Null))
    assert(decode[CreateMessageParams]("""{"messages":[],"maxTokens":1,"_meta":{"-bad":1}}""").isLeft)

    val elicitFormAbsent  = ElicitFormParams("Confirm?", ObjectSchema.empty)
    val elicitFormPresent = elicitFormAbsent.copy(_meta = Some(meta))
    assertEquals(elicitFormAbsent.asJson.hcursor.downField("_meta").focus, None)
    roundTrip(elicitFormAbsent)
    roundTrip(elicitFormPresent)
    assertEquals(elicitFormPresent.asJson.hcursor.downField("_meta").downField("example.com/trace").as[String], Right("abc-123"))
    assert(decode[ElicitFormParams]("""{"message":"hi","requestedSchema":{"type":"object"},"_meta":{"":1}}""").isLeft)

    val elicitUrlAbsent  = ElicitUrlParams("Sign in", "https://example.com/auth", "elicit-1")
    val elicitUrlPresent = elicitUrlAbsent.copy(_meta = Some(meta))
    assertEquals(elicitUrlAbsent.asJson.hcursor.downField("_meta").focus, None)
    roundTrip(elicitUrlAbsent)
    roundTrip(elicitUrlPresent)
    assertEquals(elicitUrlPresent.asJson.hcursor.downField("_meta").downField("example.com/trace").as[String], Right("abc-123"))
    assert(decode[ElicitUrlParams]("""{"message":"hi","url":"https://example.com","elicitationId":"e1","_meta":{"bad/":1}}""").isLeft)

    val elicitResultAbsent  = ElicitResult(ElicitAction.Accept, Some(JsonObject("ok" -> Json.True)))
    val elicitResultPresent = elicitResultAbsent.copy(_meta = Some(meta))
    assertEquals(elicitResultAbsent.asJson.hcursor.downField("_meta").focus, None)
    roundTrip(elicitResultAbsent)
    roundTrip(elicitResultPresent)
    assertEquals(elicitResultPresent.asJson.hcursor.downField("_meta").downField("example.com/trace").as[String], Right("abc-123"))
    assert(decode[ElicitResult]("""{"action":"decline","_meta":{"-invalid":true}}""").isLeft)

    val rootsAbsent  = ListRootsResult(List(Root("file:///workspace", Some("workspace"))))
    val rootsPresent = rootsAbsent.copy(_meta = Some(meta))
    assertEquals(rootsAbsent.asJson.hcursor.downField("_meta").focus, None)
    roundTrip(rootsAbsent)
    roundTrip(rootsPresent)
    assertEquals(rootsPresent.asJson.hcursor.downField("_meta").downField("example.com/trace").as[String], Right("abc-123"))
    assert(decode[ListRootsResult]("""{"roots":[],"_meta":{"/leading":1}}""").isLeft)

  // Found by JsonRpcPropertySuite: circe's Decoder[Long] also reads a numeric string, so `"9"` came back as `9`.
  test("a request id that is a string of digits stays a string, and a number stays a number"):
    assertEquals(decode[RequestId]("\"9\""), Right(RequestId.Text("9")))
    assertEquals(decode[RequestId]("\"-12\""), Right(RequestId.Text("-12")))
    assertEquals(decode[RequestId]("9"), Right(RequestId.Num(9L)))
    assertEquals(
      decode[JsonRpcMessage]("""{"jsonrpc":"2.0","id":"1","method":"ping"}"""),
      Right(JsonRpcMessage.Request(RequestId.Text("1"), "ping", None))
    )
    assertEquals((RequestId.Text("1"): RequestId).asJson, Json.fromString("1"))
    assertEquals(decode[ProgressToken]("\"7\""), Right(ProgressToken.Text("7")))
    assertEquals(decode[ProgressToken]("7"), Right(ProgressToken.Num(7L)))
