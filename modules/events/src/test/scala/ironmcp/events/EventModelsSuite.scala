package ironmcp
package events

import cats.data.NonEmptyList
import io.circe.*
import io.circe.parser.decode
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.*
import munit.FunSuite

class EventModelsSuite extends FunSuite:

  private val meta = RequestMeta(LatestProtocolVersion, ClientCapabilities.none)

  private val validSecret24: WebhookSecret =
    WebhookSecret.fromBytes(Array.fill[Byte](24)(0x2a)).fold(fail(_), identity)

  private val validSecret64: WebhookSecret =
    WebhookSecret.fromBytes(Array.fill[Byte](64)(0x55)).fold(fail(_), identity)

  private def roundTrip[A: Encoder: Decoder](a: A): Unit =
    assertEquals(decode[A](a.asJson.noSpaces), Right(a))

  test("EventsExtension capability helpers and EventsCapability round-trip"):
    roundTrip(EventsCapability())
    roundTrip(EventsCapability(Some(true)))
    roundTrip(EventsCapability(Some(false)))

    val serverCaps = ServerCapabilities(extensions = Some(Map(EventsExtension.serverExtension(EventsCapability(Some(true))))))
    assert(EventsExtension.serverSupports(serverCaps))
    assert(EventsExtension.serverSupportsListChanged(serverCaps))

    val noListChanged = ServerCapabilities(extensions = Some(Map(EventsExtension.serverExtension())))
    assert(EventsExtension.serverSupports(noListChanged))
    assert(!EventsExtension.serverSupportsListChanged(noListChanged))
    assert(!EventsExtension.serverSupports(ServerCapabilities.none))

    val clientCaps = ClientCapabilities(extensions = Some(Map(EventsExtension.Id -> EventsExtension.clientCapability)))
    assert(EventsExtension.clientSupports(clientCaps))
    assert(!EventsExtension.clientSupports(ClientCapabilities.none))

  test("EventDeliveryMode and WebhookErrorCategory encode/decode strictly"):
    for m <- EventDeliveryMode.values do roundTrip(m)
    assert(decode[EventDeliveryMode]("\"sse\"").isLeft)

    for c <- WebhookErrorCategory.values do roundTrip(c)
    assertEquals(WebhookErrorCategory.ConnectionRefused.wire, "connection_refused")
    assertEquals(WebhookErrorCategory.Timeout.wire, "timeout")
    assertEquals(WebhookErrorCategory.TlsError.wire, "tls_error")
    assertEquals(WebhookErrorCategory.Http4xx.wire, "http_4xx")
    assertEquals(WebhookErrorCategory.Http5xx.wire, "http_5xx")
    assertEquals(WebhookErrorCategory.ChallengeFailed.wire, "challenge_failed")
    assert(decode[WebhookErrorCategory]("\"dns_error\"").isLeft)

  test("WebhookUrl rejects non-https URLs and accepts valid https URLs"):
    assert(WebhookUrl.parse("https://hooks.example.com/events").isRight)
    assert(WebhookUrl.parse("https://hooks.example.com:8443/v1/mcp?x=1").isRight)
    assert(WebhookUrl.parse("http://hooks.example.com/events").isLeft)
    assert(WebhookUrl.parse("https://").isLeft)
    assert(WebhookUrl.parse("https:///no-host").isLeft)
    assert(WebhookUrl.parse("https://bad host/path").isLeft)
    assert(WebhookUrl.parse("https://user:pass@hooks.example.com/cb").isLeft)
    assert(decode[WebhookUrl]("\"https://user:pass@hooks.example.com/cb\"").isLeft)
    assert(decode[WebhookUrl]("\"http://example.com\"").isLeft)

  test("WebhookSecret enforces whsec_ prefix and 24..64 decoded bytes and redacts toString"):
    assert(WebhookSecret.fromBytes(Array.fill[Byte](23)(1)).isLeft)
    assert(WebhookSecret.fromBytes(Array.fill[Byte](24)(1)).isRight)
    assert(WebhookSecret.fromBytes(Array.fill[Byte](32)(1)).isRight)
    assert(WebhookSecret.fromBytes(Array.fill[Byte](64)(1)).isRight)
    assert(WebhookSecret.fromBytes(Array.fill[Byte](65)(1)).isLeft)

    val b23 = "whsec_" + java.util.Base64.getEncoder.encodeToString(Array.fill[Byte](23)(7))
    val b65 = "whsec_" + java.util.Base64.getEncoder.encodeToString(Array.fill[Byte](65)(7))
    assert(WebhookSecret.parse(b23).isLeft)
    assert(WebhookSecret.parse(b65).isLeft)
    assert(WebhookSecret.parse("not_whsec_AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA").isLeft)
    assert(WebhookSecret.parse("whsec_" + ("A" * 33)).isLeft) // invalid base64 length

    assertEquals(WebhookSecret.parse(validSecret24.value), Right(validSecret24))
    assertEquals(WebhookSecret.parse(validSecret64.value), Right(validSecret64))
    assertEquals(validSecret24.toString, "WebhookSecret(***)")
    roundTrip(validSecret24)
    roundTrip(validSecret64)

  test("EventType rejects empty delivery list and round-trips with ObjectSchema and payloadSchema"):
    val et = EventType(
      name = "order.created",
      description = "Fires when a new order is placed.",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push, EventDeliveryMode.Webhook),
      inputSchema = ObjectSchema(Map("tenant" -> Json.obj("type" -> "string".asJson)), List("tenant")),
      payloadSchema = JsonObject("type" -> "object".asJson),
      title = Some("Order Created")
    )
    roundTrip(et)
    val emptyDelivery = """{"name":"x","description":"d","delivery":[],"inputSchema":{"type":"object"},"payloadSchema":{"type":"object"}}"""
    assert(decode[EventType](emptyDelivery).isLeft)

  test("PollEventsResult, EventsActive, EventsHeartbeat, SubscribeEventsResult, WebhookBody.Gap always encode cursor: null and decode absent cursor as None"):
    val occ = EventOccurrence(
      eventId = "evt-1",
      name = "order.created",
      timestamp = "2026-12-17T12:00:00Z",
      data = JsonObject("id" -> 1.asJson),
      cursor = Some("c1")
    )
    val streamMeta = EventStreamMeta(RequestId.Num(42L))

    // 1. PollEventsResult: explicit cursor: null, resultType: complete, occurrence cursor stripped
    val pollRes = PollEventsResult(List(occ), cursor = None, truncated = false, hasMore = false, nextPollMs = 1000L)
    val pollJson = pollRes.asJson
    assertEquals(pollJson.hcursor.downField("cursor").focus, Some(Json.Null))
    assertEquals(pollJson.hcursor.get[String]("resultType"), Right("complete"))
    assertEquals(pollJson.hcursor.downField("events").downArray.downField("cursor").focus, None)
    assertEquals(decode[PollEventsResult](pollJson.noSpaces), Right(pollRes.copy(events = List(occ.withoutCursor))))
    // Absent cursor decodes as None
    val pollAbsentCursor = """{"resultType":"complete","events":[],"truncated":false,"hasMore":false,"nextPollMs":500}"""
    assertEquals(
      decode[PollEventsResult](pollAbsentCursor),
      Right(PollEventsResult(Nil, None, truncated = false, hasMore = false, nextPollMs = 500L))
    )

    // 2. EventsActiveNotificationParams
    val active = EventsActiveNotificationParams(cursor = None, truncated = true, heartbeatMs = 30000L, _meta = streamMeta)
    assertEquals(active.asJson.hcursor.downField("cursor").focus, Some(Json.Null))
    roundTrip(active)
    val activeAbsent = """{"truncated":false,"heartbeatMs":10000,"_meta":{"io.modelcontextprotocol/subscriptionId":42}}"""
    assertEquals(decode[EventsActiveNotificationParams](activeAbsent).map(_.cursor), Right(None))

    // 3. EventsHeartbeatNotificationParams
    val hb = EventsHeartbeatNotificationParams(cursor = None, _meta = streamMeta)
    assertEquals(hb.asJson.hcursor.downField("cursor").focus, Some(Json.Null))
    roundTrip(hb)
    val hbAbsent = """{"_meta":{"io.modelcontextprotocol/subscriptionId":42}}"""
    assertEquals(decode[EventsHeartbeatNotificationParams](hbAbsent).map(_.cursor), Right(None))

    // 4. SubscribeEventsResult: cursor: null AND refreshBefore: null AND deliveryStatus.lastError: null
    val status = DeliveryStatus(active = true, lastError = None)
    assertEquals(status.asJson.hcursor.downField("lastError").focus, Some(Json.Null))
    val subRes = SubscribeEventsResult(
      id = "sub_0123456789abcdef",
      refreshBefore = None,
      cursor = None,
      truncated = false,
      deliveryStatus = Some(status)
    )
    val subJson = subRes.asJson
    assertEquals(subJson.hcursor.downField("cursor").focus, Some(Json.Null))
    assertEquals(subJson.hcursor.downField("refreshBefore").focus, Some(Json.Null))
    assertEquals(subJson.hcursor.get[String]("resultType"), Right("complete"))
    roundTrip(subRes)
    val subAbsentCursor = """{"resultType":"complete","id":"sub_1","refreshBefore":null,"truncated":false}"""
    assertEquals(decode[SubscribeEventsResult](subAbsentCursor).map(_.cursor), Right(None))

    // 5. WebhookBody.Gap
    val gap: WebhookBody = WebhookBody.Gap(None)
    assertEquals(gap.asJson.hcursor.downField("cursor").focus, Some(Json.Null))
    assertEquals(gap.asJson.hcursor.get[String]("type"), Right("gap"))
    roundTrip(gap)
    assertEquals(decode[WebhookBody]("""{"type":"gap"}"""), Right(WebhookBody.Gap(None)))

  test("SubscribeEventsRequestParams encodes and decodes 3-state TtlSpec cleanly"):
    val delivery = WebhookDelivery("https://hooks.example.com/cb", validSecret24)

    val pDefault = SubscribeEventsRequestParams("order.created", delivery, meta, ttlMs = TtlSpec.Default)
    assertEquals(pDefault.asJson.hcursor.downField("ttlMs").succeeded, false)
    roundTrip(pDefault)

    val pNoExpiry = SubscribeEventsRequestParams("order.created", delivery, meta, ttlMs = TtlSpec.NoExpiry)
    assertEquals(pNoExpiry.asJson.hcursor.downField("ttlMs").focus, Some(Json.Null))
    roundTrip(pNoExpiry)

    val pMillis = SubscribeEventsRequestParams("order.created", delivery, meta, ttlMs = TtlSpec.Millis(60000L))
    assertEquals(pMillis.asJson.hcursor.get[Long]("ttlMs"), Right(60000L))
    roundTrip(pMillis)

    // Invalid ttlMs (0, negative, float) must fail decode
    val badZero = pMillis.asJson.mapObject(_.add("ttlMs", Json.fromInt(0))).noSpaces
    val badNeg  = pMillis.asJson.mapObject(_.add("ttlMs", Json.fromInt(-10))).noSpaces
    assert(decode[SubscribeEventsRequestParams](badZero).isLeft)
    assert(decode[SubscribeEventsRequestParams](badNeg).isLeft)

  test("remaining request/result/notification wire types round-trip cleanly"):
    roundTrip(ListEventsRequestParams(meta, Some("cur-1")))
    roundTrip(ListEventsResult(Nil, Some("cur-2")))
    roundTrip(PollEventsRequestParams("ev", meta, Some(JsonObject("k" -> "v".asJson)), Some("c1"), Some(5000L), Some(10)))
    roundTrip(StreamEventsRequestParams("ev", meta, None, None, Some(0L), Some(15000L)))

    val streamRes = StreamEventsResult(RequestId.Text("s-1"), Some(Implementation("srv", "1.0")))
    roundTrip(streamRes)
    assert(decode[StreamEventsResult]("""{"resultType":"complete","_meta":{}}""").isLeft)

    val occ = EventOccurrence("e1", "ev", "2026-12-17T00:00:00Z", JsonObject("n" -> 1.asJson), Some("1"))
    val notif = EventNotificationParams.fromOccurrence(occ, EventStreamMeta(RequestId.Num(7L)))
    roundTrip(notif)
    assertEquals(notif.toOccurrence, occ)

    val errNotif = EventsErrorNotificationParams(EventsError.forbidden("revoked"), EventStreamMeta(RequestId.Num(7L)))
    roundTrip(errNotif)

    roundTrip(UnsubscribeEventsRequestParams("ev", WebhookUnsubscribeDelivery("https://hooks.example.com/cb"), meta))
    roundTrip(UnsubscribeEventsResult())

    val wellKnown = WellKnownWebhookReceiver(List("/hooks/", "/mcp/cb"))
    roundTrip(wellKnown)
    assert(wellKnown.allowsPath("/hooks/a"))
    assert(wellKnown.allowsPath("/mcp/cb"))
    assert(wellKnown.allowsPath("/mcp/cb/123"))
    assert(!wellKnown.allowsPath("/mcp/cb2"))
    assert(!wellKnown.allowsPath("/other"))

  test("WebhookBody discriminates strictly by presence of top-level type field"):
    val occ: WebhookBody  = WebhookBody.Event(EventOccurrence("e1", "ev", "2026-12-17T00:00:00Z", JsonObject.empty, Some("5")))
    val gap: WebhookBody  = WebhookBody.Gap(Some("10"))
    val term: WebhookBody = WebhookBody.Terminated(EventsError.notFound(Some(NotFoundKind.Event), "removed"))
    val ver: WebhookBody  = WebhookBody.Verification("nonce-xyz")

    for body <- List(occ, gap, term, ver) do roundTrip(body)
    assertEquals(occ.asJson.hcursor.downField("type").succeeded, false)
    assert(decode[WebhookBody]("""{"type":"unknown"}""").isLeft)

  test("EventsError builds spec-compliant SEP-3415 error payloads"):
    val nf = EventsError.notFound(Some(NotFoundKind.Subscription), "missing")
    assertEquals(nf.code, ErrorCode.NotFound)
    assertEquals(nf.data.flatMap(_.hcursor.get[String]("kind").toOption), Some("subscription"))

    val fb = EventsError.forbidden("denied")
    assertEquals(fb.code, ErrorCode.Forbidden)

    val re = EventsError.resourceExhausted("subscriptions", Some(100))
    assertEquals(re.code, ErrorCode.ResourceExhausted)
    assertEquals(re.data.flatMap(_.hcursor.get[String]("limit").toOption), Some("subscriptions"))
    assertEquals(re.data.flatMap(_.hcursor.get[Int]("max").toOption), Some(100))

    val unsup = EventsError.unsupported("deliveryMode", Some("push".asJson))
    assertEquals(unsup.code, ErrorCode.Unsupported)
    assertEquals(unsup.data.flatMap(_.hcursor.get[String]("feature").toOption), Some("deliveryMode"))

    val sc = EventsError.schemaChanged("payloadSchema")
    assertEquals(sc.code, ErrorCode.Unsupported)
    assertEquals(sc.data.flatMap(_.hcursor.get[String]("reason").toOption), Some("schema_changed"))

    val cb = EventsError.callbackEndpointError(WebhookErrorCategory.ChallengeFailed, "mismatch")
    assertEquals(cb.code, ErrorCode.CallbackEndpointError)
    assertEquals(cb.data.flatMap(_.hcursor.get[String]("reason").toOption), Some("challenge_failed"))

  test("CanonicalJson sorts keys recursively and SubscriptionKey.id is deterministic and order-invariant"):
    val a = JsonObject("b" -> Json.obj("y" -> 1.asJson, "x" -> 2.asJson), "a" -> "hello".asJson)
    val b = JsonObject("a" -> "hello".asJson, "b" -> Json.obj("x" -> 2.asJson, "y" -> 1.asJson))
    assertEquals(CanonicalJson.render(a), """{"a":"hello","b":{"x":2,"y":1}}""")
    assertEquals(CanonicalJson.render(a), CanonicalJson.render(b))

    val k1 = SubscriptionKey("user-1", "https://hooks.example.com/cb", "order.created", Some(a))
    val k2 = SubscriptionKey("user-1", "https://hooks.example.com/cb", "order.created", Some(b))
    assertEquals(k1, k2)
    assertEquals(k1.hashCode, k2.hashCode)
    assertEquals(k1.id, k2.id)
    assert((k1.id: String).startsWith("sub_"))
    assertEquals((k1.id: String).length, 4 + 16)

    // Absent arguments canonicalizes identically to {}
    val kAbsent = SubscriptionKey("user-1", "https://hooks.example.com/cb", "order.created", None)
    val kEmpty  = SubscriptionKey.of("user-1", "https://hooks.example.com/cb", "order.created", JsonObject.empty)
    assertEquals(kAbsent, kEmpty)
    assertEquals(kAbsent.id, kEmpty.id)

    // Different principal produces a different id
    val kOther = SubscriptionKey("user-2", "https://hooks.example.com/cb", "order.created", Some(a))
    assertNotEquals(k1.id, kOther.id)
