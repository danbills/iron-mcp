package ironmcp
package events

import cats.data.NonEmptyList
import io.circe.*
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.HmacSha256

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import scala.util.Try

/** Constants and capability helpers for the MCP Events Extension (`io.modelcontextprotocol/events`, SEP-3415). */
object EventsExtension:

  val Id: String                               = "io.modelcontextprotocol/events"
  val SubscriptionIdMetaKey: MetaKey           = ReservedMeta.SubscriptionId
  val WellKnownReceiverPath: String            = "/.well-known/mcp-webhook-receiver.json"
  val DefaultHeartbeatMs: PositiveLong         = 30000L
  val DefaultMinPollFloorMs: Long              = 1000L
  val MaxWebhookBodyBytes: Int                 = 256 * 1024
  val SignatureTimestampToleranceSeconds: Long = 300L
  val SubscriptionIdHeader: String             = "X-MCP-Subscription-Id"

  val clientCapability: JsonObject = JsonObject.empty

  def serverExtension(capability: EventsCapability = EventsCapability()): (String, JsonObject) =
    Id -> Encoder.AsObject[EventsCapability].encodeObject(capability)

  def serverSupports(capabilities: ServerCapabilities): Boolean =
    capabilities.extensions.exists(_.contains(Id))

  def serverSupportsListChanged(capabilities: ServerCapabilities): Boolean =
    capabilities.extensions
      .flatMap(_.get(Id))
      .flatMap(obj => Json.fromJsonObject(obj).as[EventsCapability].toOption)
      .flatMap(_.listChanged)
      .getOrElse(false)

  def clientSupports(capabilities: ClientCapabilities): Boolean =
    capabilities.extensions.exists(_.contains(Id))

/** JSON-RPC method names reserved by `io.modelcontextprotocol/events`. */
object EventsMethod:
  // client -> server requests
  val ListEvents: NonEmptyString  = "events/list"
  val Poll: NonEmptyString        = "events/poll"
  val Stream: NonEmptyString      = "events/stream"
  val Subscribe: NonEmptyString   = "events/subscribe"
  val Unsubscribe: NonEmptyString = "events/unsubscribe"

  // server -> client notifications
  val ListChanged: NonEmptyString = "notifications/events/list_changed"
  val Active: NonEmptyString      = "notifications/events/active"
  val Event: NonEmptyString       = "notifications/events/event"
  val Heartbeat: NonEmptyString   = "notifications/events/heartbeat"
  val Error: NonEmptyString       = "notifications/events/error"
  val Terminated: NonEmptyString  = "notifications/events/terminated"

  val AllRequests: Set[String]   = Set(ListEvents, Poll, Stream, Subscribe, Unsubscribe)
  val NamedRequests: Set[String] = Set(Poll, Stream, Subscribe, Unsubscribe)

/** Server settings object under `capabilities.extensions["io.modelcontextprotocol/events"]`. */
final case class EventsCapability(listChanged: Option[Boolean] = None) derives WireCodec:
  def isListChangedEnabled: Boolean = listChanged.getOrElse(false)

/** Delivery modes an event type may support. */
enum EventDeliveryMode(val wire: String):
  case Poll    extends EventDeliveryMode("poll")
  case Push    extends EventDeliveryMode("push")
  case Webhook extends EventDeliveryMode("webhook")

object EventDeliveryMode:
  given Codec[EventDeliveryMode] = Codec.from(
    Decoder.decodeString.emap {
      case "poll"    => Right(Poll)
      case "push"    => Right(Push)
      case "webhook" => Right(Webhook)
      case other     => Left(s"unknown EventDeliveryMode: '$other'")
    },
    Encoder.encodeString.contramap(_.wire)
  )

/** HTTPS webhook callback URL (`^https://`, no userinfo `@` in authority). */
type WebhookUrlC = Match["^https://[^/@\\s?#]+(?:[/?#][^\\s]*)?$"]
type WebhookUrl  = String :| WebhookUrlC

object WebhookUrl:
  def parse(raw: String): Either[String, WebhookUrl] =
    raw.refineEither[WebhookUrlC].left.map(_ => s"webhook URL must be an https:// URI: '$raw'")

/** Standard Webhooks `webhook-id` header value (`^[A-Za-z0-9_-]+$`). */
type WebhookIdC = Match["^[A-Za-z0-9_-]+$"]
type WebhookId  = String :| WebhookIdC

object WebhookId:
  def parse(raw: String): Either[String, WebhookId] =
    raw.refineEither[WebhookIdC].left.map(_ => s"invalid webhook-id: '$raw'")

/** Standard Webhooks signing secret: `whsec_` followed by base64 of 24..64 random bytes.
  *
  * `toString` is redacted so secrets are never written to logs.
  */
final class WebhookSecret private (val value: String, private val bytes: Array[Byte]):

  def rawBytes: Array[Byte] = bytes.clone()

  override def equals(other: Any): Boolean = other match
    case that: WebhookSecret => HmacSha256.constantTimeEquals(this.bytes, that.bytes) && this.value == that.value
    case _                   => false

  override def hashCode(): Int = value.hashCode

  override def toString: String = "WebhookSecret(***)"

object WebhookSecret:
  private val Pattern = "^whsec_[A-Za-z0-9+/]{32,86}={0,2}$".r
  val MinBytes: Int   = 24
  val MaxBytes: Int   = 64

  def parse(raw: String): Either[String, WebhookSecret] =
    if !Pattern.matches(raw) then Left("webhook secret must match ^whsec_[A-Za-z0-9+/]{32,86}={0,2}$")
    else
      val payload = raw.stripPrefix("whsec_")
      Try(Base64.getDecoder.decode(payload)).toEither.left
        .map(err => s"webhook secret has invalid base64: ${err.getMessage}")
        .flatMap { decoded =>
          if decoded.length < MinBytes || decoded.length > MaxBytes then
            Left(s"webhook secret must decode to $MinBytes..$MaxBytes bytes, got ${decoded.length}")
          else Right(new WebhookSecret(raw, decoded))
        }

  def fromBytes(bytes: Array[Byte]): Either[String, WebhookSecret] =
    if bytes.length < MinBytes || bytes.length > MaxBytes then
      Left(s"webhook secret must be $MinBytes..$MaxBytes bytes, got ${bytes.length}")
    else
      val encoded = "whsec_" + Base64.getEncoder.encodeToString(bytes)
      Right(new WebhookSecret(encoded, bytes.clone()))

  given Encoder[WebhookSecret] = Encoder.encodeString.contramap(_.value)
  given Decoder[WebhookSecret] = Decoder.decodeString.emap(parse)

/** 3-state TTL specification on `events/subscribe`:
  *   - `Default`: `ttlMs` field omitted (use server default finite TTL)
  *   - `NoExpiry`: explicit `"ttlMs": null` (request no expiry)
  *   - `Millis(ms)`: positive integer `>= 1` (suggested finite TTL in ms)
  */
enum TtlSpec:
  case Default
  case NoExpiry
  case Millis(ms: PositiveLong)

/** Internal codec helpers enforcing SEP-3415 nullable-vs-absent cursor and required-null rules. */
private[events] object EventsCodec:

  /** Absent `cursor` MUST decode identically to `null` (`None`) on every type. */
  def decodeCursor(c: HCursor): Decoder.Result[Option[String]] =
    val field = c.downField("cursor")
    if !field.succeeded then Right(None)
    else field.as[Option[String]]

  def encodeNullableString(value: Option[String]): Json =
    value.fold(Json.Null)(Json.fromString)

  def encodeNullable[A: Encoder](value: Option[A]): Json =
    value.fold(Json.Null)(_.asJson)

  def decodeResultType(c: HCursor): Decoder.Result[ResultType] =
    c.get[Option[ResultType]]("resultType").map(_.getOrElse(ResultType.Complete))

  def decodeTtlSpec(c: HCursor): Decoder.Result[TtlSpec] =
    val field = c.downField("ttlMs")
    if !field.succeeded then Right(TtlSpec.Default)
    else
      field.focus match
        case Some(json) if json.isNull => Right(TtlSpec.NoExpiry)
        case _ =>
          field.as[PositiveLong].map(TtlSpec.Millis.apply)

  def addOpt[A: Encoder](obj: JsonObject, key: String, value: Option[A]): JsonObject =
    value.fold(obj)(v => obj.add(key, v.asJson))

/** An event type advertised by `events/list`. */
final case class EventType(
    name: NonEmptyString,
    description: String,
    delivery: NonEmptyList[EventDeliveryMode],
    inputSchema: ObjectSchema,
    payloadSchema: JsonObject,
    title: Option[NonEmptyString] = None,
    _meta: Option[MetaObject] = None
) derives WireCodec

/** One occurrence of an event. */
final case class EventOccurrence(
    eventId: NonEmptyString,
    name: NonEmptyString,
    timestamp: Iso8601Timestamp,
    data: JsonObject,
    cursor: Option[String] = None,
    _meta: Option[MetaObject] = None
):
  /** Copy without `cursor`, as required inside `PollEventsResult.events`. */
  def withoutCursor: EventOccurrence = copy(cursor = None)

object EventOccurrence:
  import MetaObject.given

  def fromPayload[P: Encoder.AsObject](
      eventId: NonEmptyString,
      name: NonEmptyString,
      timestamp: Iso8601Timestamp,
      payload: P,
      cursor: Option[String] = None,
      meta: Option[MetaObject] = None
  ): EventOccurrence =
    EventOccurrence(eventId, name, timestamp, Encoder.AsObject[P].encodeObject(payload), cursor, meta)

  given Encoder.AsObject[EventOccurrence] = Encoder.AsObject.instance { occ =>
    var obj = JsonObject(
      "eventId"   -> Json.fromString(occ.eventId),
      "name"      -> Json.fromString(occ.name),
      "timestamp" -> Json.fromString(occ.timestamp),
      "data"      -> Json.fromJsonObject(occ.data)
    )
    obj = EventsCodec.addOpt(obj, "cursor", occ.cursor)
    EventsCodec.addOpt(obj, "_meta", occ._meta)
  }

  given Decoder[EventOccurrence] = Decoder.instance { c =>
    for
      eventId   <- c.get[NonEmptyString]("eventId")
      name      <- c.get[NonEmptyString]("name")
      timestamp <- c.get[Iso8601Timestamp]("timestamp")
      data      <- c.get[JsonObject]("data")
      cursor    <- EventsCodec.decodeCursor(c)
      meta      <- c.get[Option[MetaObject]]("_meta")
    yield EventOccurrence(eventId, name, timestamp, data, cursor, meta)
  }

final case class ListEventsRequestParams(
    _meta: RequestMeta,
    cursor: Option[Cursor] = None
) derives WireCodec

final case class ListEventsResult(
    events: List[EventType],
    nextCursor: Option[Cursor] = None,
    resultType: ResultType = ResultType.Complete,
    _meta: Option[ResultMeta] = None
) derives WireCodec

final case class PollEventsRequestParams(
    name: NonEmptyString,
    _meta: RequestMeta,
    arguments: Option[JsonObject] = None,
    cursor: Option[String] = None,
    maxAgeMs: Option[NonNegativeLong] = None,
    maxEvents: Option[PositiveInt] = None
)

object PollEventsRequestParams:
  given Encoder.AsObject[PollEventsRequestParams] = WireCodec.encoder[PollEventsRequestParams]
  given Decoder[PollEventsRequestParams] = Decoder.instance { c =>
    for
      name      <- c.get[NonEmptyString]("name")
      meta      <- c.get[RequestMeta]("_meta")
      arguments <- c.get[Option[JsonObject]]("arguments")
      cursor    <- EventsCodec.decodeCursor(c)
      maxAgeMs  <- c.get[Option[NonNegativeLong]]("maxAgeMs")
      maxEvents <- c.get[Option[PositiveInt]]("maxEvents")
    yield PollEventsRequestParams(name, meta, arguments, cursor, maxAgeMs, maxEvents)
  }

final case class PollEventsResult(
    events: List[EventOccurrence],
    cursor: Option[String],
    truncated: Boolean,
    hasMore: Boolean,
    nextPollMs: NonNegativeLong,
    resultType: ResultType = ResultType.Complete,
    _meta: Option[ResultMeta] = None
)

object PollEventsResult:
  given Encoder.AsObject[PollEventsResult] = Encoder.AsObject.instance { r =>
    val base = JsonObject(
      "resultType" -> r.resultType.asJson,
      "events"     -> r.events.map(_.withoutCursor).asJson,
      "cursor"     -> EventsCodec.encodeNullableString(r.cursor),
      "truncated"  -> Json.fromBoolean(r.truncated),
      "hasMore"    -> Json.fromBoolean(r.hasMore),
      "nextPollMs" -> Json.fromLong(r.nextPollMs)
    )
    EventsCodec.addOpt(base, "_meta", r._meta)
  }

  given Decoder[PollEventsResult] = Decoder.instance { c =>
    for
      events     <- c.get[List[EventOccurrence]]("events")
      cursor     <- EventsCodec.decodeCursor(c)
      truncated  <- c.get[Boolean]("truncated")
      hasMore    <- c.get[Boolean]("hasMore")
      nextPollMs <- c.get[NonNegativeLong]("nextPollMs")
      resultType <- EventsCodec.decodeResultType(c)
      meta       <- c.get[Option[ResultMeta]]("_meta")
    yield PollEventsResult(events, cursor, truncated, hasMore, nextPollMs, resultType, meta)
  }

final case class StreamEventsRequestParams(
    name: NonEmptyString,
    _meta: RequestMeta,
    arguments: Option[JsonObject] = None,
    cursor: Option[String] = None,
    maxAgeMs: Option[NonNegativeLong] = None,
    heartbeatMs: Option[PositiveLong] = None
)

object StreamEventsRequestParams:
  given Encoder.AsObject[StreamEventsRequestParams] = WireCodec.encoder[StreamEventsRequestParams]
  given Decoder[StreamEventsRequestParams] = Decoder.instance { c =>
    for
      name        <- c.get[NonEmptyString]("name")
      meta        <- c.get[RequestMeta]("_meta")
      arguments   <- c.get[Option[JsonObject]]("arguments")
      cursor      <- EventsCodec.decodeCursor(c)
      maxAgeMs    <- c.get[Option[NonNegativeLong]]("maxAgeMs")
      heartbeatMs <- c.get[Option[PositiveLong]]("heartbeatMs")
    yield StreamEventsRequestParams(name, meta, arguments, cursor, maxAgeMs, heartbeatMs)
  }

/** Required `_meta` on every `events/stream` notification (`io.modelcontextprotocol/subscriptionId` required). */
final case class EventStreamMeta(
    subscriptionId: RequestId,
    extra: MetaObject = MetaObject.empty
)

object EventStreamMeta:
  import MetaObject.given

  given Encoder.AsObject[EventStreamMeta] = Encoder.AsObject.instance { meta =>
    val all = meta.extra.updated(ReservedMeta.SubscriptionId, meta.subscriptionId.asJson)
    JsonObject.fromMap(all.map((k, v) => (k: String) -> v))
  }

  given Decoder[EventStreamMeta] = Decoder.instance { c =>
    for
      all <- c.as[MetaObject]
      sub <- MetaObject.require[RequestId](all, ReservedMeta.SubscriptionId, c.history)
    yield EventStreamMeta(sub, all - ReservedMeta.SubscriptionId)
  }

/** Empty final frame of an `events/stream` request. Requires `_meta["io.modelcontextprotocol/subscriptionId"]`. */
final case class StreamEventsResult(
    subscriptionId: RequestId,
    serverInfo: Option[Implementation] = None,
    resultType: ResultType = ResultType.Complete,
    extraMeta: MetaObject = MetaObject.empty
)

object StreamEventsResult:
  given Encoder.AsObject[StreamEventsResult] = Encoder.AsObject.instance { r =>
    JsonObject(
      "resultType" -> r.resultType.asJson,
      "_meta" -> ResultMeta(
        serverInfo = r.serverInfo,
        subscriptionId = Some(r.subscriptionId),
        extra = r.extraMeta
      ).asJson
    )
  }

  given Decoder[StreamEventsResult] = Decoder.instance { c =>
    for
      meta       <- c.get[ResultMeta]("_meta")
      resultType <- EventsCodec.decodeResultType(c)
      id         <- meta.subscriptionId.toRight(DecodingFailure("events/stream result has no subscriptionId", c.history))
    yield StreamEventsResult(id, meta.serverInfo, resultType, meta.extra)
  }

/** `notifications/events/active` params (sent first to confirm, and again mid-stream on gap). */
final case class EventsActiveNotificationParams(
    cursor: Option[String],
    truncated: Boolean,
    heartbeatMs: PositiveLong,
    _meta: EventStreamMeta
)

object EventsActiveNotificationParams:
  given Encoder.AsObject[EventsActiveNotificationParams] = Encoder.AsObject.instance { p =>
    JsonObject(
      "cursor"      -> EventsCodec.encodeNullableString(p.cursor),
      "truncated"   -> Json.fromBoolean(p.truncated),
      "heartbeatMs" -> Json.fromLong(p.heartbeatMs),
      "_meta"       -> p._meta.asJson
    )
  }

  given Decoder[EventsActiveNotificationParams] = Decoder.instance { c =>
    for
      cursor      <- EventsCodec.decodeCursor(c)
      truncated   <- c.get[Boolean]("truncated")
      heartbeatMs <- c.get[PositiveLong]("heartbeatMs")
      meta        <- c.get[EventStreamMeta]("_meta")
    yield EventsActiveNotificationParams(cursor, truncated, heartbeatMs, meta)
  }

/** `notifications/events/event` params (EventOccurrence + required `EventStreamMeta`). */
final case class EventNotificationParams(
    eventId: NonEmptyString,
    name: NonEmptyString,
    timestamp: Iso8601Timestamp,
    data: JsonObject,
    _meta: EventStreamMeta,
    cursor: Option[String] = None
):
  def toOccurrence: EventOccurrence =
    EventOccurrence(
      eventId = eventId,
      name = name,
      timestamp = timestamp,
      data = data,
      cursor = cursor,
      _meta = Option.when(_meta.extra.nonEmpty)(_meta.extra)
    )

object EventNotificationParams:
  def fromOccurrence(occ: EventOccurrence, meta: EventStreamMeta): EventNotificationParams =
    val mergedExtra = occ._meta.fold(meta.extra)(_ ++ meta.extra) - ReservedMeta.SubscriptionId
    EventNotificationParams(
      eventId = occ.eventId,
      name = occ.name,
      timestamp = occ.timestamp,
      data = occ.data,
      _meta = meta.copy(extra = mergedExtra),
      cursor = occ.cursor
    )

  given Encoder.AsObject[EventNotificationParams] = Encoder.AsObject.instance { p =>
    val base = JsonObject(
      "eventId"   -> Json.fromString(p.eventId),
      "name"      -> Json.fromString(p.name),
      "timestamp" -> Json.fromString(p.timestamp),
      "data"      -> Json.fromJsonObject(p.data),
      "_meta"     -> p._meta.asJson
    )
    EventsCodec.addOpt(base, "cursor", p.cursor)
  }

  given Decoder[EventNotificationParams] = Decoder.instance { c =>
    for
      eventId   <- c.get[NonEmptyString]("eventId")
      name      <- c.get[NonEmptyString]("name")
      timestamp <- c.get[Iso8601Timestamp]("timestamp")
      data      <- c.get[JsonObject]("data")
      cursor    <- EventsCodec.decodeCursor(c)
      meta      <- c.get[EventStreamMeta]("_meta")
    yield EventNotificationParams(eventId, name, timestamp, data, meta, cursor)
  }

/** `notifications/events/heartbeat` params. */
final case class EventsHeartbeatNotificationParams(
    cursor: Option[String],
    _meta: EventStreamMeta
)

object EventsHeartbeatNotificationParams:
  given Encoder.AsObject[EventsHeartbeatNotificationParams] = Encoder.AsObject.instance { p =>
    JsonObject(
      "cursor" -> EventsCodec.encodeNullableString(p.cursor),
      "_meta"  -> p._meta.asJson
    )
  }

  given Decoder[EventsHeartbeatNotificationParams] = Decoder.instance { c =>
    for
      cursor <- EventsCodec.decodeCursor(c)
      meta   <- c.get[EventStreamMeta]("_meta")
    yield EventsHeartbeatNotificationParams(cursor, meta)
  }

/** Params for both `notifications/events/error` (recoverable) and `notifications/events/terminated` (terminal). */
final case class EventsErrorNotificationParams(
    error: JsonRpcError,
    _meta: EventStreamMeta
) derives WireCodec

/** Webhook callback configuration on `events/subscribe`. */
final case class WebhookDelivery(
    url: WebhookUrl,
    secret: WebhookSecret
)

object WebhookDelivery:
  given Encoder.AsObject[WebhookDelivery] = Encoder.AsObject.instance { d =>
    JsonObject(
      "mode"   -> Json.fromString("webhook"),
      "url"    -> Json.fromString(d.url),
      "secret" -> d.secret.asJson
    )
  }

  given Decoder[WebhookDelivery] = Decoder.instance { c =>
    for
      mode   <- c.get[String]("mode")
      _      <- Either.cond(mode == "webhook", (), DecodingFailure(s"expected delivery.mode 'webhook', got '$mode'", c.history))
      url    <- c.get[WebhookUrl]("url")
      secret <- c.get[WebhookSecret]("secret")
    yield WebhookDelivery(url, secret)
  }

/** Webhook target on `events/unsubscribe` (`url` only; no `mode`, no `secret`). */
final case class WebhookUnsubscribeDelivery(url: Uri) derives WireCodec

/** Fixed failure categories for webhook deliveries and `CallbackEndpointError.data.reason`. */
enum WebhookErrorCategory(val wire: String):
  case ConnectionRefused extends WebhookErrorCategory("connection_refused")
  case Timeout           extends WebhookErrorCategory("timeout")
  case TlsError          extends WebhookErrorCategory("tls_error")
  case Http4xx           extends WebhookErrorCategory("http_4xx")
  case Http5xx           extends WebhookErrorCategory("http_5xx")
  case ChallengeFailed   extends WebhookErrorCategory("challenge_failed")

object WebhookErrorCategory:
  given Codec[WebhookErrorCategory] = Codec.from(
    Decoder.decodeString.emap {
      case "connection_refused" => Right(ConnectionRefused)
      case "timeout"            => Right(Timeout)
      case "tls_error"          => Right(TlsError)
      case "http_4xx"           => Right(Http4xx)
      case "http_5xx"           => Right(Http5xx)
      case "challenge_failed"   => Right(ChallengeFailed)
      case other                => Left(s"unknown WebhookErrorCategory: '$other'")
    },
    Encoder.encodeString.contramap(_.wire)
  )

/** Health of webhook delivery, returned on a refresh. Always encodes `"lastError": null` when `None`. */
final case class DeliveryStatus(
    active: Boolean,
    lastError: Option[WebhookErrorCategory] = None,
    lastDeliveryAt: Option[Iso8601Timestamp] = None,
    failedSince: Option[Iso8601Timestamp] = None,
    throttled: Option[Boolean] = None,
    retryAfterMs: Option[NonNegativeLong] = None
)

object DeliveryStatus:
  given Encoder.AsObject[DeliveryStatus] = Encoder.AsObject.instance { s =>
    var obj = JsonObject(
      "active"    -> Json.fromBoolean(s.active),
      "lastError" -> EventsCodec.encodeNullable(s.lastError)
    )
    obj = EventsCodec.addOpt(obj, "lastDeliveryAt", s.lastDeliveryAt)
    obj = EventsCodec.addOpt(obj, "failedSince", s.failedSince)
    obj = EventsCodec.addOpt(obj, "throttled", s.throttled)
    EventsCodec.addOpt(obj, "retryAfterMs", s.retryAfterMs)
  }

  given Decoder[DeliveryStatus] = Decoder.instance { c =>
    for
      active         <- c.get[Boolean]("active")
      lastError      <- c.get[Option[WebhookErrorCategory]]("lastError")
      lastDeliveryAt <- c.get[Option[Iso8601Timestamp]]("lastDeliveryAt")
      failedSince    <- c.get[Option[Iso8601Timestamp]]("failedSince")
      throttled      <- c.get[Option[Boolean]]("throttled")
      retryAfterMs   <- c.get[Option[NonNegativeLong]]("retryAfterMs")
    yield DeliveryStatus(active, lastError, lastDeliveryAt, failedSince, throttled, retryAfterMs)
  }

final case class SubscribeEventsRequestParams(
    name: NonEmptyString,
    delivery: WebhookDelivery,
    _meta: RequestMeta,
    arguments: Option[JsonObject] = None,
    cursor: Option[String] = None,
    maxAgeMs: Option[NonNegativeLong] = None,
    ttlMs: TtlSpec = TtlSpec.Default
)

object SubscribeEventsRequestParams:
  given Encoder.AsObject[SubscribeEventsRequestParams] = Encoder.AsObject.instance { p =>
    var obj = JsonObject(
      "name"     -> Json.fromString(p.name),
      "delivery" -> p.delivery.asJson,
      "_meta"    -> p._meta.asJson
    )
    obj = EventsCodec.addOpt(obj, "arguments", p.arguments)
    obj = EventsCodec.addOpt(obj, "cursor", p.cursor)
    obj = EventsCodec.addOpt(obj, "maxAgeMs", p.maxAgeMs)
    p.ttlMs match
      case TtlSpec.Default    => obj
      case TtlSpec.NoExpiry   => obj.add("ttlMs", Json.Null)
      case TtlSpec.Millis(ms) => obj.add("ttlMs", Json.fromLong(ms))
  }

  given Decoder[SubscribeEventsRequestParams] = Decoder.instance { c =>
    for
      name      <- c.get[NonEmptyString]("name")
      delivery  <- c.get[WebhookDelivery]("delivery")
      meta      <- c.get[RequestMeta]("_meta")
      arguments <- c.get[Option[JsonObject]]("arguments")
      cursor    <- EventsCodec.decodeCursor(c)
      maxAgeMs  <- c.get[Option[NonNegativeLong]]("maxAgeMs")
      ttlMs     <- EventsCodec.decodeTtlSpec(c)
    yield SubscribeEventsRequestParams(name, delivery, meta, arguments, cursor, maxAgeMs, ttlMs)
  }

final case class SubscribeEventsResult(
    id: NonEmptyString,
    refreshBefore: Option[Iso8601Timestamp],
    cursor: Option[String],
    truncated: Boolean,
    deliveryStatus: Option[DeliveryStatus] = None,
    resultType: ResultType = ResultType.Complete,
    _meta: Option[ResultMeta] = None
)

object SubscribeEventsResult:
  given Encoder.AsObject[SubscribeEventsResult] = Encoder.AsObject.instance { r =>
    var obj = JsonObject(
      "resultType"    -> r.resultType.asJson,
      "id"            -> Json.fromString(r.id),
      "refreshBefore" -> EventsCodec.encodeNullable(r.refreshBefore),
      "cursor"        -> EventsCodec.encodeNullableString(r.cursor),
      "truncated"     -> Json.fromBoolean(r.truncated)
    )
    obj = EventsCodec.addOpt(obj, "deliveryStatus", r.deliveryStatus)
    EventsCodec.addOpt(obj, "_meta", r._meta)
  }

  given Decoder[SubscribeEventsResult] = Decoder.instance { c =>
    for
      id             <- c.get[NonEmptyString]("id")
      refreshBefore  <- c.get[Option[Iso8601Timestamp]]("refreshBefore")
      cursor         <- EventsCodec.decodeCursor(c)
      truncated      <- c.get[Boolean]("truncated")
      deliveryStatus <- c.get[Option[DeliveryStatus]]("deliveryStatus")
      resultType     <- EventsCodec.decodeResultType(c)
      meta           <- c.get[Option[ResultMeta]]("_meta")
    yield SubscribeEventsResult(id, refreshBefore, cursor, truncated, deliveryStatus, resultType, meta)
  }

final case class UnsubscribeEventsRequestParams(
    name: NonEmptyString,
    delivery: WebhookUnsubscribeDelivery,
    _meta: RequestMeta,
    arguments: Option[JsonObject] = None
) derives WireCodec

final case class UnsubscribeEventsResult(
    resultType: ResultType = ResultType.Complete,
    _meta: Option[ResultMeta] = None
) derives WireCodec

/** Webhook POST body: discriminated strictly by the presence of top-level `"type"`. */
enum WebhookBody:
  case Event(occurrence: EventOccurrence)
  case Gap(cursor: Option[String])
  case Terminated(error: JsonRpcError)
  case Verification(challenge: NonEmptyString)

object WebhookBody:
  given Encoder.AsObject[WebhookBody] = Encoder.AsObject.instance {
    case Event(occ) =>
      Encoder.AsObject[EventOccurrence].encodeObject(occ)
    case Gap(cursor) =>
      JsonObject("type" -> Json.fromString("gap"), "cursor" -> EventsCodec.encodeNullableString(cursor))
    case Terminated(error) =>
      JsonObject("type" -> Json.fromString("terminated"), "error" -> error.asJson)
    case Verification(challenge) =>
      JsonObject("type" -> Json.fromString("verification"), "challenge" -> Json.fromString(challenge))
  }

  given Decoder[WebhookBody] = Decoder.instance { c =>
    val typeField = c.downField("type")
    if !typeField.succeeded then c.as[EventOccurrence].map(Event.apply)
    else
      typeField.as[String].flatMap {
        case "gap"          => EventsCodec.decodeCursor(c).map(Gap.apply)
        case "terminated"   => c.get[JsonRpcError]("error").map(Terminated.apply)
        case "verification" => c.get[NonEmptyString]("challenge").map(Verification.apply)
        case other          => Left(DecodingFailure(s"unknown webhook envelope type: '$other'", c.history))
      }
  }

/** Document served at `https://<origin>/.well-known/mcp-webhook-receiver.json`. */
final case class WellKnownWebhookReceiver(receivers: List[String]) derives WireCodec:
  /** True when `path` is covered by at least one configured receiver path prefix
    * and contains no `".."` path-traversal segments.
    */
  def allowsPath(path: String): Boolean =
    path.startsWith("/") && !path.split("/", -1).contains("..") && receivers.exists { prefix =>
      prefix.startsWith("/") && !prefix.split("/", -1).contains("..") && (
        path == prefix ||
          (prefix.endsWith("/") && path.startsWith(prefix)) ||
          path.startsWith(prefix + "/")
      )
    }

/** Kind qualifier for `NotFound (-32023)` error `data.kind`. */
enum NotFoundKind(val wire: String):
  case Event        extends NotFoundKind("event")
  case Subscription extends NotFoundKind("subscription")

/** Typed constructors for SEP-3415 JSON-RPC errors. */
object EventsError:

  def notFound(kind: Option[NotFoundKind], message: NonEmptyString): JsonRpcError =
    JsonRpcError(
      ErrorCode.NotFound,
      message,
      kind.map(k => Json.obj("kind" -> Json.fromString(k.wire)))
    )

  def forbidden(message: NonEmptyString, data: Option[Json] = None): JsonRpcError =
    JsonRpcError(ErrorCode.Forbidden, message, data)

  def resourceExhausted(
      limit: NonEmptyString,
      max: Option[Int] = None,
      message: NonEmptyString = "resource limit exceeded"
  ): JsonRpcError =
    val fields = List("limit" -> Json.fromString(limit)) ++ max.map(m => "max" -> Json.fromInt(m))
    JsonRpcError(ErrorCode.ResourceExhausted, message, Some(Json.obj(fields*)))

  def unsupported(
      feature: NonEmptyString,
      value: Option[Json] = None,
      message: NonEmptyString = "unsupported feature"
  ): JsonRpcError =
    val fields = List("feature" -> Json.fromString(feature)) ++ value.map(v => "value" -> v)
    JsonRpcError(ErrorCode.Unsupported, message, Some(Json.obj(fields*)))

  def schemaChanged(
      schemaField: NonEmptyString,
      message: NonEmptyString = "event schema changed incompatibly"
  ): JsonRpcError =
    JsonRpcError(
      ErrorCode.Unsupported,
      message,
      Some(Json.obj("feature" -> Json.fromString(schemaField), "reason" -> Json.fromString("schema_changed")))
    )

  def callbackEndpointError(reason: WebhookErrorCategory, message: NonEmptyString): JsonRpcError =
    JsonRpcError(
      ErrorCode.CallbackEndpointError,
      message,
      Some(Json.obj("reason" -> Json.fromString(reason.wire)))
    )

/** Deterministic canonical JSON serialization (sorted keys recursively, compact) and pure-Scala SHA-256. */
object CanonicalJson:
  private val printer = Printer.noSpacesSortKeys

  def render(json: Json): String = printer.print(json)

  def render(obj: JsonObject): String = render(Json.fromJsonObject(obj))

  def normalize(json: Json): Json = json.fold(
    jsonNull = Json.Null,
    jsonBoolean = Json.fromBoolean,
    jsonNumber = Json.fromJsonNumber,
    jsonString = Json.fromString,
    jsonArray = arr => Json.fromValues(arr.map(normalize)),
    jsonObject = obj => Json.fromJsonObject(normalizeObject(obj))
  )

  def normalizeObject(obj: JsonObject): JsonObject =
    val sorted = obj.toList.sortBy(_._1).map((k, v) => k -> normalize(v))
    JsonObject.fromIterable(sorted)

  def sha256(bytes: Array[Byte]): Array[Byte] = HmacSha256.sha256(bytes)

  def sha256Hex(bytes: Array[Byte]): String =
    toHex(sha256(bytes))

  def sha256Hex(text: String): String =
    sha256Hex(text.getBytes(UTF_8))

  def toHex(bytes: Array[Byte]): String =
    val sb = new StringBuilder(bytes.length * 2)
    var i  = 0
    while i < bytes.length do
      val b = bytes(i) & 0xff
      sb.append(Character.forDigit(b >>> 4, 16))
      sb.append(Character.forDigit(b & 0x0f, 16))
      i += 1
    sb.toString

/** Compound webhook subscription identity: `(principal, url, name, canonicalArguments)`.
  *
  * Absent `arguments` is canonicalized to `{}` and object keys are recursively sorted,
  * so `equals`, `hashCode`, and `id` are invariant to JSON key ordering.
  */
final case class SubscriptionKey private (
    principal: String,
    url: String,
    name: String,
    arguments: JsonObject
):
  def canonicalJson: String =
    CanonicalJson.render(
      Json.obj(
        "arguments" -> Json.fromJsonObject(arguments),
        "name"      -> Json.fromString(name),
        "principal" -> Json.fromString(principal),
        "url"       -> Json.fromString(url)
      )
    )

  /** Deterministic routing handle: `"sub_" + hex(sha256(canonicalJson).take(8))`. */
  lazy val id: NonEmptyString =
    val prefix = CanonicalJson.toHex(CanonicalJson.sha256(canonicalJson.getBytes(UTF_8)).take(8))
    s"sub_$prefix".assume[Not[Empty]]

object SubscriptionKey:
  def apply(principal: String, url: String, name: String, arguments: Option[JsonObject]): SubscriptionKey =
    new SubscriptionKey(principal, url, name, CanonicalJson.normalizeObject(arguments.getOrElse(JsonObject.empty)))

  def of(principal: String, url: String, name: String, arguments: JsonObject = JsonObject.empty): SubscriptionKey =
    new SubscriptionKey(principal, url, name, CanonicalJson.normalizeObject(arguments))

  given Encoder.AsObject[SubscriptionKey] = Encoder.AsObject.instance { k =>
    JsonObject(
      "principal" -> Json.fromString(k.principal),
      "url"       -> Json.fromString(k.url),
      "name"      -> Json.fromString(k.name),
      "arguments" -> Json.fromJsonObject(k.arguments)
    )
  }

  given Decoder[SubscriptionKey] = Decoder.instance { c =>
    for
      principal <- c.get[String]("principal")
      url       <- c.get[String]("url")
      name      <- c.get[String]("name")
      arguments <- c.get[Option[JsonObject]]("arguments")
    yield SubscriptionKey(principal, url, name, arguments)
  }
