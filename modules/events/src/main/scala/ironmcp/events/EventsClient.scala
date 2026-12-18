package ironmcp
package events

import cats.effect.{Ref, Resource, Temporal}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.{Pull, Stream}
import io.circe.*
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.client.{ClientTransport, InputHandlers, McpClient, McpClientError}
import ironmcp.protocol.*
import ironmcp.server.ServerHandler

import java.util.Locale
import scala.concurrent.duration.*

/** Notifications emitted by an `events/stream` push subscription. */
enum EventStreamNotification:
  case Active(params: EventsActiveNotificationParams)
  case Event(params: EventNotificationParams)
  case Heartbeat(params: EventsHeartbeatNotificationParams)
  case Error(params: EventsErrorNotificationParams)
  case Terminated(params: EventsErrorNotificationParams)

  def subscriptionId: RequestId = this match
    case Active(p)     => p._meta.subscriptionId
    case Event(p)      => p._meta.subscriptionId
    case Heartbeat(p)  => p._meta.subscriptionId
    case Error(p)      => p._meta.subscriptionId
    case Terminated(p) => p._meta.subscriptionId

  def cursor: Option[String] = this match
    case Active(p)     => p.cursor
    case Event(p)      => p.cursor
    case Heartbeat(p)  => p.cursor
    case Error(_)      => None
    case Terminated(_) => None

/** Raised when an `events/stream` receives no message for `3 * heartbeatMs`
  * after `notifications/events/active` established the heartbeat interval.
  */
final case class StreamStalledException(
    subscriptionId: RequestId,
    heartbeatMs: PositiveLong
) extends RuntimeException(
      s"Event stream '$subscriptionId' stalled: no message received within ${3L * (heartbeatMs: Long)} ms"
    )

/** Bounded exponential backoff with jitter for [[EventsClient.streamResilient]]. */
final case class ReconnectPolicy(
    initialBackoff: FiniteDuration = 250.millis,
    maxBackoff: FiniteDuration = 30.seconds,
    backoffFactor: Double = 2.0,
    jitterRatio: Double = 0.25,
    maxReconnectAttempts: Option[Int] = None
)

/** An [[EventOccurrence]] whose `data` payload has been decoded as `Payload`. */
final case class TypedEventOccurrence[Payload](
    eventId: NonEmptyString,
    name: NonEmptyString,
    timestamp: Iso8601Timestamp,
    data: Payload,
    cursor: Option[String] = None,
    _meta: Option[MetaObject] = None
)

/** A [[PollEventsResult]] whose occurrences have been decoded as `Payload`. */
final case class TypedPollResult[Payload](
    events: List[TypedEventOccurrence[Payload]],
    cursor: Option[String],
    truncated: Boolean,
    hasMore: Boolean,
    nextPollMs: NonNegativeLong,
    _meta: Option[ResultMeta] = None
)

/** Typed variant of [[EventStreamNotification]] with decoded `Event` payloads. */
enum TypedEventStreamNotification[Payload]:
  case Active(params: EventsActiveNotificationParams)
  case Event(occurrence: TypedEventOccurrence[Payload], meta: EventStreamMeta)
  case Heartbeat(params: EventsHeartbeatNotificationParams)
  case Error(params: EventsErrorNotificationParams)
  case Terminated(params: EventsErrorNotificationParams)

  def payloadOption: Option[TypedEventOccurrence[Payload]] = this match
    case Event(occ, _) => Some(occ)
    case _             => None

/** Client wrapper implementing the MCP Events Extension (`io.modelcontextprotocol/events`, SEP-3415).
  *
  * Attaches `io.modelcontextprotocol/events` in `RequestMeta.clientCapabilities.extensions` on
  * every request, validates `x-mcp-header` annotations on `events/list`, supports stateless poll
  * loops (`poll` / `pollStream`), incremental push streams with a `3 * heartbeatMs` liveness
  * watchdog and clean cancellation (`stream` / `streamResilient`), and webhook subscription RPCs
  * (`subscribe` / `unsubscribe`).
  */
final class EventsClient[F[_]: Temporal] private (
    val client: McpClient[F],
    transport: ClientTransport[F],
    val info: Implementation,
    ids: Ref[F, Long],
    activeStreams: Ref[F, Map[RequestId, Queue[F, EventsClient.StreamSignal]]],
    onOtherNotification: JsonRpcMessage.Notification => F[Unit],
    sendCancelNotification: Boolean
):

  private val F: Temporal[F] = Temporal[F]

  val capabilities: ClientCapabilities =
    client.capabilities.copy(
      extensions = Some(
        client.capabilities.extensions.getOrElse(Map.empty) + (EventsExtension.Id -> EventsExtension.clientCapability)
      )
    )

  private val requestMeta: RequestMeta =
    RequestMeta(LatestProtocolVersion, capabilities, Some(info))

  private val metaJson: Json = requestMeta.asJson

  private def nextRequestId: F[RequestId] =
    ids.updateAndGet(_ + 1L).map(id => RequestId.Text(s"evt-$id".assume[Not[Empty]]))

  private def refineNonEmpty(value: String, label: String): F[NonEmptyString] =
    F.fromEither(
      value.refineEither[Not[Empty]].leftMap(_ => McpClientError.Malformed(s"empty $label"))
    )

  /** Whether the discovered server capabilities advertise `io.modelcontextprotocol/events`. */
  def supportsEvents(caps: ServerCapabilities): Boolean =
    EventsClient.supportsEvents(caps)

  /** Whether the discovered server capabilities advertise `events.listChanged = true`. */
  def supportsListChanged(caps: ServerCapabilities): Boolean =
    EventsClient.supportsListChanged(caps)

  /** Calls `server/discover` with the `io.modelcontextprotocol/events` client capability attached. */
  def discover: F[DiscoverResult] =
    request[DiscoverResult](Method.Discover.wire)

  /** Sends a JSON-RPC request with `io.modelcontextprotocol/events` declared in `_meta`. */
  def request[R: Decoder](method: String, params: JsonObject = JsonObject.empty): F[R] =
    for
      id         <- nextRequestId
      methodName <- refineNonEmpty(method, "method name")
      message     = new JsonRpcMessage.Request(id, methodName, Some(Json.fromJsonObject(params.add("_meta", metaJson))))
      result     <- sendRequest[R](message)
    yield result

  private def requestEncoded[P: Encoder.AsObject, R: Decoder](method: NonEmptyString, params: P): F[R] =
    for
      id     <- nextRequestId
      body    = Json.fromJsonObject(Encoder.AsObject[P].encodeObject(params))
      message = new JsonRpcMessage.Request(id, method, Some(body))
      result <- sendRequest[R](message)
    yield result

  private def sendRequest[R: Decoder](message: JsonRpcMessage.Request): F[R] =
    transport.request(message).flatMap {
      case JsonRpcMessage.Success(_, json) =>
        val normalized = json.mapObject(obj =>
          if obj.contains("resultType") then obj else obj.add("resultType", Json.fromString("complete"))
        )
        F.fromEither(
          normalized.as[R].leftMap(f => McpClientError.Malformed(s"${message.method: String}: ${f.getMessage}"))
        )
      case JsonRpcMessage.Failure(_, error) =>
        F.raiseError(McpClientError.Rpc(error))
      case other =>
        F.raiseError(McpClientError.Malformed(s"${message.method: String}: unexpected $other"))
    }

  private val notificationRouter: JsonRpcMessage.Notification => F[Unit] =
    EventsClient.makeRouter[F](activeStreams, onOtherNotification)

  /** Routes an incoming server notification to the matching active `events/stream`
    * subscription (by `_meta["io.modelcontextprotocol/subscriptionId"]`), or forwards
    * non-stream / unmatched notifications to the fallback callback.
    */
  def handleNotification(notification: JsonRpcMessage.Notification): F[Unit] =
    notificationRouter(notification)

  /** Calls `events/list` for a single page, validating `x-mcp-header` annotations on every
    * returned [[EventType]]. Event types with invalid annotations are excluded and reported
    * to `onInvalidEventType`.
    */
  def listEvents(
      cursor: Option[Cursor] = None,
      onInvalidEventType: (EventType, String) => F[Unit] = (_, _) => F.unit
  ): F[ListEventsResult] =
    requestEncoded[ListEventsRequestParams, ListEventsResult](
      EventsMethod.ListEvents,
      ListEventsRequestParams(requestMeta, cursor)
    ).flatMap { result =>
      result.events
        .foldLeftM(List.empty[EventType]) { (acc, eventType) =>
          EventsClient.validateEventTypeHeaders(eventType) match
            case Right(_) =>
              F.pure(eventType :: acc)
            case Left(reason) =>
              onInvalidEventType(eventType, reason).as(acc)
        }
        .map(valid => result.copy(events = valid.reverse))
    }

  /** Follows `events/list` pagination (`nextCursor`) to the end, filtering out any event types
    * with invalid `x-mcp-header` annotations.
    */
  def listAllEvents(
      onInvalidEventType: (EventType, String) => F[Unit] = (_, _) => F.unit
  ): F[List[EventType]] =
    F.tailRecM((Option.empty[Cursor], Set.empty[String], List.empty[EventType])) { (cursor, seen, acc) =>
      listEvents(cursor, onInvalidEventType).map { page =>
        val combined = acc ++ page.events
        page.nextCursor match
          case Some(next) if !seen.contains(next) =>
            Left((Some(next), seen + (next: String), combined))
          case _ =>
            Right(combined)
      }
    }

  /** Executes a single `events/poll` request. */
  def poll(
      name: String,
      arguments: Option[JsonObject] = None,
      cursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      maxEvents: Option[PositiveInt] = None
  ): F[PollEventsResult] =
    refineNonEmpty(name, "event name").flatMap { validName =>
      requestEncoded[PollEventsRequestParams, PollEventsResult](
        EventsMethod.Poll,
        PollEventsRequestParams(
          name = validName,
          _meta = requestMeta,
          arguments = arguments,
          cursor = cursor,
          maxAgeMs = maxAgeMs,
          maxEvents = maxEvents
        )
      )
    }

  /** Continuously polls an event type as an [[fs2.Stream]] of [[EventOccurrence]].
    *
    *   - Bootstraps with `initialCursor`.
    *   - When `result.truncated` is `true`, invokes `onTruncated(result.cursor)` without stopping.
    *   - Advances cursor on every poll.
    *   - When `result.hasMore` is `true`, re-polls immediately ignoring `nextPollMs`.
    *   - When `result.hasMore` is `false`, sleeps `math.max(result.nextPollMs, minPollFloorMs)` ms.
    */
  def pollStream(
      name: String,
      arguments: Option[JsonObject] = None,
      initialCursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      maxEvents: Option[PositiveInt] = None,
      minPollFloorMs: Long = EventsExtension.DefaultMinPollFloorMs,
      onTruncated: Option[String] => F[Unit] = _ => F.unit
  ): Stream[F, EventOccurrence] =
    val floor = math.max(0L, minPollFloorMs)
    def loop(currentCursor: Option[String]): Stream[F, EventOccurrence] =
      Stream.eval(poll(name, arguments, currentCursor, maxAgeMs, maxEvents)).flatMap { result =>
        val notifyGap = if result.truncated then Stream.exec(onTruncated(result.cursor)) else Stream.empty
        val emitItems = Stream.emits(result.events)
        val waitNext =
          if result.hasMore then Stream.empty
          else
            val waitMs = math.max(result.nextPollMs: Long, floor)
            if waitMs > 0L then Stream.exec(F.sleep(waitMs.millis)) else Stream.empty
        notifyGap ++ emitItems ++ waitNext ++ loop(result.cursor)
      }
    loop(initialCursor)

  /** Opens an `events/stream` push subscription and yields notifications incrementally as they arrive.
    *
    *   - Matches notifications by `_meta["io.modelcontextprotocol/subscriptionId"] == requestId`.
    *   - Once `Active` arrives with `heartbeatMs`, enforces a liveness watchdog of `3 * heartbeatMs`,
    *     failing with [[StreamStalledException]] if silence exceeds that window.
    *   - On early consumer cancellation or stall, cancels the in-flight request fiber and emits
    *     `notifications/cancelled` when appropriate so stdio servers release immediately.
    */
  def stream(
      name: String,
      arguments: Option[JsonObject] = None,
      cursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      heartbeatMs: Option[PositiveLong] = None
  ): Stream[F, EventStreamNotification] =
    Stream.eval(refineNonEmpty(name, "event name")).flatMap { validName =>
      val acquire =
        for
          requestId         <- nextRequestId
          queue             <- Queue.unbounded[F, EventsClient.StreamSignal]
          completedNormally <- Ref.of[F, Boolean](false)
          _                 <- activeStreams.update(_.updated(requestId, queue))
          params = StreamEventsRequestParams(
                     name = validName,
                     _meta = requestMeta,
                     arguments = arguments,
                     cursor = cursor,
                     maxAgeMs = maxAgeMs,
                     heartbeatMs = heartbeatMs
                   )
          req = new JsonRpcMessage.Request(
                  requestId,
                  EventsMethod.Stream,
                  Some(Json.fromJsonObject(Encoder.AsObject[StreamEventsRequestParams].encodeObject(params)))
                )
          fiber <- F.start(
                     transport
                       .request(req)
                       .attempt
                       .flatMap(outcome => queue.offer(EventsClient.StreamSignal.RequestDone(outcome)))
                   )
        yield (requestId, queue, completedNormally, fiber)

      Stream
        .bracketCase(acquire) { case ((requestId, _, completedNormally, fiber), _) =>
          activeStreams.update(_ - requestId) *>
            completedNormally.get.flatMap { done =>
              if done then fiber.cancel
              else
                val notifyCancel =
                  if sendCancelNotification then
                    val cancelMsg = new JsonRpcMessage.Notification(
                      "notifications/cancelled",
                      Some(CancelledParams(requestId, Some("cancelled by client")).asJson)
                    )
                    transport.notify(cancelMsg).attempt.void
                  else F.unit
                fiber.cancel *> notifyCancel
            }
        }
        .flatMap { case (requestId, queue, completedNormally, _) =>
          def pullNext(watchdogMs: Option[PositiveLong]): Pull[F, EventStreamNotification, Unit] =
            val nextSignal: F[Either[StreamStalledException, EventsClient.StreamSignal]] = watchdogMs match
              case None =>
                queue.take.map(Right(_))
              case Some(hbMs) =>
                val limit = (3L * (hbMs: Long)).millis
                F.timeoutTo(
                  queue.take.map(Right(_)),
                  limit,
                  F.pure(Left(StreamStalledException(requestId, hbMs)))
                )

            Pull.eval(nextSignal).flatMap {
              case Left(stalled) =>
                Pull.raiseError[F](stalled)
              case Right(EventsClient.StreamSignal.Item(notif)) =>
                notif match
                  case active @ EventStreamNotification.Active(p) =>
                    Pull.output1(active) >> pullNext(Some(p.heartbeatMs))
                  case term @ EventStreamNotification.Terminated(_) =>
                    Pull.eval(completedNormally.set(true)) >> Pull.output1(term)
                  case other =>
                    Pull.output1(other) >> pullNext(watchdogMs)
              case Right(EventsClient.StreamSignal.Failed(err)) =>
                Pull.eval(completedNormally.set(true)) >> Pull.raiseError[F](err)
              case Right(EventsClient.StreamSignal.RequestDone(outcome)) =>
                Pull.eval(completedNormally.set(true)) >> (outcome match
                  case Right(JsonRpcMessage.Success(_, _)) =>
                    Pull.done
                  case Right(JsonRpcMessage.Failure(_, error)) =>
                    Pull.raiseError[F](McpClientError.Rpc(error))
                  case Right(other) =>
                    Pull.raiseError[F](McpClientError.Malformed(s"${EventsMethod.Stream: String}: unexpected $other"))
                  case Left(err) =>
                    Pull.raiseError[F](err)
                )
            }

          pullNext(None).stream
        }
    }

  /** Resilient push stream that reconnects with bounded exponential backoff + jitter using the
    * latest observed cursor after [[StreamStalledException]] or transient transport/server errors.
    *
    * Stops cleanly on [[EventStreamNotification.Terminated]] or clean server close, and fails
    * immediately on non-retryable JSON-RPC errors (`NotFound`, `Forbidden`, `InvalidParams`, `Unsupported`, etc.).
    */
  def streamResilient(
      name: String,
      arguments: Option[JsonObject] = None,
      cursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      heartbeatMs: Option[PositiveLong] = None,
      policy: ReconnectPolicy = ReconnectPolicy()
  ): Stream[F, EventStreamNotification] =
    Stream.eval((Ref.of[F, Option[String]](cursor), Ref.of[F, Int](0)).tupled).flatMap { (cursorRef, attemptsRef) =>
      def connect: Stream[F, EventStreamNotification] =
        Stream.eval(cursorRef.get).flatMap { currentCursor =>
          stream(name, arguments, currentCursor, maxAgeMs, heartbeatMs)
            .evalTap { notif =>
              val updateCursor = notif.cursor.traverse_(c => cursorRef.set(Some(c)))
              val resetAttempts = notif match
                case EventStreamNotification.Active(_) => attemptsRef.set(0)
                case _                                 => F.unit
              updateCursor *> resetAttempts
            }
            .handleErrorWith { err =>
              if !EventsClient.isRetryable(err) then Stream.raiseError[F](err)
              else
                Stream.eval(attemptsRef.getAndUpdate(_ + 1)).flatMap { attempt =>
                  policy.maxReconnectAttempts match
                    case Some(max) if attempt >= max =>
                      Stream.raiseError[F](err)
                    case _ =>
                      Stream.eval(computeBackoff(policy, attempt)).flatMap { delay =>
                        val pause = if delay > Duration.Zero then Stream.exec(F.sleep(delay)) else Stream.empty
                        pause ++ connect
                      }
                }
            }
        }
      connect
    }

  private def computeBackoff(policy: ReconnectPolicy, attempt: Int): F[FiniteDuration] =
    val initMs    = math.max(0L, policy.initialBackoff.toMillis)
    val maxMs     = math.max(initMs, policy.maxBackoff.toMillis)
    val factor    = if policy.backoffFactor >= 1.0 then policy.backoffFactor else 1.0
    val rawMs     = initMs.toDouble * math.pow(factor, math.min(attempt, 30).toDouble)
    val boundedMs = math.min(rawMs, maxMs.toDouble)
    val jitter    = math.max(0.0, math.min(1.0, policy.jitterRatio))
    if jitter == 0.0 || boundedMs <= 0.0 then F.pure(boundedMs.toLong.millis)
    else
      F.monotonic.map { now =>
        // Mix monotonic nanos and attempt index into a unit value in [-1.0, 1.0] without needing Random[F].
        val mixed  = now.toNanos ^ (attempt.toLong * 0x9e3779b97f4a7c15L)
        val unit   = ((mixed & 0x7fffffffL).toDouble / Int.MaxValue.toDouble) * 2.0 - 1.0
        val offset = boundedMs * jitter * unit
        val finalMs = math.max(0L, math.min(maxMs, math.round(boundedMs + offset)))
        finalMs.millis
      }

  /** Registers or refreshes a webhook subscription (`events/subscribe`). */
  def subscribe(
      name: String,
      arguments: Option[JsonObject] = None,
      delivery: WebhookDelivery,
      cursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      ttl: TtlSpec = TtlSpec.Default
  ): F[SubscribeEventsResult] =
    refineNonEmpty(name, "event name").flatMap { validName =>
      requestEncoded[SubscribeEventsRequestParams, SubscribeEventsResult](
        EventsMethod.Subscribe,
        SubscribeEventsRequestParams(
          name = validName,
          delivery = delivery,
          _meta = requestMeta,
          arguments = arguments,
          cursor = cursor,
          maxAgeMs = maxAgeMs,
          ttlMs = ttl
        )
      )
    }

  /** Removes a webhook subscription (`events/unsubscribe`). */
  def unsubscribe(
      name: String,
      arguments: Option[JsonObject] = None,
      url: String
  ): F[UnsubscribeEventsResult] =
    for
      validName <- refineNonEmpty(name, "event name")
      validUrl  <- refineNonEmpty(url, "webhook url")
      res <- requestEncoded[UnsubscribeEventsRequestParams, UnsubscribeEventsResult](
               EventsMethod.Unsubscribe,
               UnsubscribeEventsRequestParams(
                 name = validName,
                 delivery = WebhookUnsubscribeDelivery(validUrl),
                 _meta = requestMeta,
                 arguments = arguments
               )
             )
    yield res

  /** Typed convenience wrapper over [[poll]] encoding `In` and decoding each occurrence's `data` as `Payload`. */
  def pollTyped[In: Encoder.AsObject, Payload: Decoder](
      name: String,
      arguments: In,
      cursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      maxEvents: Option[PositiveInt] = None
  ): F[TypedPollResult[Payload]] =
    val encodedArgs = Encoder.AsObject[In].encodeObject(arguments)
    poll(name, Some(encodedArgs), cursor, maxAgeMs, maxEvents).flatMap { res =>
      res.events
        .traverse(decodeOccurrence[Payload])
        .map { typedEvents =>
          TypedPollResult(
            events = typedEvents,
            cursor = res.cursor,
            truncated = res.truncated,
            hasMore = res.hasMore,
            nextPollMs = res.nextPollMs,
            _meta = res._meta
          )
        }
    }

  /** Typed convenience wrapper over [[pollStream]] encoding `In` and decoding each occurrence's `data` as `Payload`. */
  def pollStreamTyped[In: Encoder.AsObject, Payload: Decoder](
      name: String,
      arguments: In,
      initialCursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      maxEvents: Option[PositiveInt] = None,
      minPollFloorMs: Long = EventsExtension.DefaultMinPollFloorMs,
      onTruncated: Option[String] => F[Unit] = _ => F.unit
  ): Stream[F, TypedEventOccurrence[Payload]] =
    val encodedArgs = Encoder.AsObject[In].encodeObject(arguments)
    pollStream(name, Some(encodedArgs), initialCursor, maxAgeMs, maxEvents, minPollFloorMs, onTruncated)
      .evalMap(decodeOccurrence[Payload])

  /** Typed convenience wrapper over [[stream]] encoding `In` and decoding `Event` payloads as `Payload`. */
  def streamTyped[In: Encoder.AsObject, Payload: Decoder](
      name: String,
      arguments: In,
      cursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      heartbeatMs: Option[PositiveLong] = None
  ): Stream[F, TypedEventStreamNotification[Payload]] =
    val encodedArgs = Encoder.AsObject[In].encodeObject(arguments)
    stream(name, Some(encodedArgs), cursor, maxAgeMs, heartbeatMs).evalMap(decodeStreamItem[Payload])

  /** Typed convenience wrapper over [[streamResilient]] encoding `In` and decoding `Event` payloads as `Payload`. */
  def streamResilientTyped[In: Encoder.AsObject, Payload: Decoder](
      name: String,
      arguments: In,
      cursor: Option[String] = None,
      maxAgeMs: Option[NonNegativeLong] = None,
      heartbeatMs: Option[PositiveLong] = None,
      policy: ReconnectPolicy = ReconnectPolicy()
  ): Stream[F, TypedEventStreamNotification[Payload]] =
    val encodedArgs = Encoder.AsObject[In].encodeObject(arguments)
    streamResilient(name, Some(encodedArgs), cursor, maxAgeMs, heartbeatMs, policy).evalMap(decodeStreamItem[Payload])

  private def decodeOccurrence[Payload: Decoder](occ: EventOccurrence): F[TypedEventOccurrence[Payload]] =
    F.fromEither(
      Decoder[Payload]
        .decodeJson(Json.fromJsonObject(occ.data))
        .leftMap(err => McpClientError.Malformed(s"event '${occ.name: String}' (${occ.eventId: String}): ${err.getMessage}"))
        .map { payload =>
          TypedEventOccurrence(
            eventId = occ.eventId,
            name = occ.name,
            timestamp = occ.timestamp,
            data = payload,
            cursor = occ.cursor,
            _meta = occ._meta
          )
        }
    )

  private def decodeStreamItem[Payload: Decoder](notif: EventStreamNotification): F[TypedEventStreamNotification[Payload]] =
    notif match
      case EventStreamNotification.Active(p)     => F.pure(TypedEventStreamNotification.Active(p))
      case EventStreamNotification.Heartbeat(p)  => F.pure(TypedEventStreamNotification.Heartbeat(p))
      case EventStreamNotification.Error(p)      => F.pure(TypedEventStreamNotification.Error(p))
      case EventStreamNotification.Terminated(p) => F.pure(TypedEventStreamNotification.Terminated(p))
      case EventStreamNotification.Event(p) =>
        decodeOccurrence[Payload](p.toOccurrence).map(occ => TypedEventStreamNotification.Event(occ, p._meta))

object EventsClient:

  private[events] enum StreamSignal:
    case Item(notification: EventStreamNotification)
    case Failed(error: Throwable)
    case RequestDone(outcome: Either[Throwable, JsonRpcMessage])

  private[events] val StreamNotificationMethods: Set[String] = Set(
    EventsMethod.Active: String,
    EventsMethod.Event: String,
    EventsMethod.Heartbeat: String,
    EventsMethod.Error: String,
    EventsMethod.Terminated: String
  )

  private val ParamAnnotation: String = "x-mcp-header"
  private val ParamPrefixLower: String = "mcp-param-"

  private val ReservedHeaderSuffixesLower: Set[String] = Set(
    "mcp-protocol-version",
    "mcp-method",
    "mcp-name",
    "mcp-session-id",
    "mcp-param"
  )

  private val ScalarSchemaTypes: Set[String] = Set("string", "integer", "number", "boolean")

  private val NonRetryableErrorCodes: Set[ErrorCode] = Set(
    ErrorCode.NotFound,
    ErrorCode.Forbidden,
    ErrorCode.InvalidParams,
    ErrorCode.Unsupported,
    ErrorCode.MethodNotFound,
    ErrorCode.InvalidRequest,
    ErrorCode.ParseError,
    ErrorCode.HeaderMismatch,
    ErrorCode.MissingRequiredClientCapability,
    ErrorCode.UnsupportedProtocolVersion,
    ErrorCode.CallbackEndpointError
  )

  val DefaultInfo: Implementation = Implementation(name = "iron-mcp-events-client", version = "1.0.0")

  /** Whether `capabilities` advertises `io.modelcontextprotocol/events`. */
  def supportsEvents(capabilities: ServerCapabilities): Boolean =
    EventsExtension.serverSupports(capabilities)

  /** Whether `capabilities` advertises `io.modelcontextprotocol/events` with `listChanged: true`. */
  def supportsListChanged(capabilities: ServerCapabilities): Boolean =
    EventsExtension.serverSupportsListChanged(capabilities)

  /** Whether an error during `events/stream` is transient and eligible for resilient reconnection. */
  def isRetryable(err: Throwable): Boolean = err match
    case _: StreamStalledException        => true
    case _: McpClientError.Closed         => true
    case McpClientError.Rpc(rpcErr)       => !NonRetryableErrorCodes.contains(rpcErr.code)
    case McpClientError.Http(code, _, _)  => code >= 500 || code == 408 || code == 429
    case _: McpClientError.Malformed      => false
    case _: McpClientError.TooLarge       => false
    case _                                => true

  private def isTokenChar(c: Char): Boolean =
    (c >= 'a' && c <= 'z') ||
      (c >= 'A' && c <= 'Z') ||
      (c >= '0' && c <= '9') ||
      "!#$%&'*+-.^_`|~".indexOf(c) >= 0

  private def validateHeaderSuffix(suffix: String): Either[String, String] =
    val lower = suffix.toLowerCase(Locale.ROOT)
    if suffix.isEmpty then Left(s"$ParamAnnotation must not be empty")
    else if !suffix.forall(isTokenChar) then Left(s"$ParamAnnotation '$suffix' is not a valid HTTP header token")
    else if ReservedHeaderSuffixesLower.contains(lower) || lower.startsWith(ParamPrefixLower) then
      Left(s"$ParamAnnotation '$suffix' is reserved")
    else Right(suffix)

  private def checkScalarType(propName: String, propObj: JsonObject): Either[String, Unit] =
    propObj("type") match
      case None => Right(())
      case Some(tpe) =>
        tpe.asString match
          case Some(s) if ScalarSchemaTypes.contains(s) => Right(())
          case Some(other) =>
            Left(s"property '$propName' has $ParamAnnotation on non-scalar type '$other'")
          case None =>
            tpe.asArray match
              case Some(arr) =>
                val names = arr.flatMap(_.asString)
                if names.length != arr.length then Left(s"property '$propName' has invalid type array")
                else
                  val nonNull = names.filterNot(_ == "null")
                  if nonNull.nonEmpty && nonNull.forall(ScalarSchemaTypes.contains) then Right(())
                  else Left(s"property '$propName' has $ParamAnnotation on non-scalar type")
              case None =>
                Left(s"property '$propName' has invalid type declaration")

  /** Validates all top-level `x-mcp-header` annotations on an [[ObjectSchema]] per SEP-3415 §6.
    *
    * Returns `Right(Map[propertyName, headerSuffix])` when valid, or `Left(reason)` if any
    * annotation is non-string, uses invalid RFC 9110 token chars, reuses a reserved MCP header
    * suffix, duplicates another property's suffix case-insensitively, or targets a non-scalar type.
    */
  def extractHeaderParams(inputSchema: ObjectSchema): Either[String, Map[String, String]] =
    inputSchema.properties.toList
      .foldLeft[Either[String, (Map[String, String], Set[String])]](Right((Map.empty, Set.empty))) {
        case (left @ Left(_), _) => left
        case (Right((acc, seen)), (propName, propJson)) =>
          propJson.asObject.flatMap(_(ParamAnnotation)) match
            case None => Right((acc, seen))
            case Some(rawAnnotation) =>
              for
                suffix <- rawAnnotation.asString.toRight(s"property '$propName' has non-string $ParamAnnotation")
                valid  <- validateHeaderSuffix(suffix)
                lower   = valid.toLowerCase(Locale.ROOT)
                _      <- Either.cond(!seen.contains(lower), (), s"duplicate $ParamAnnotation suffix '$valid'")
                _      <- propJson.asObject.fold(Right(()))(checkScalarType(propName, _))
              yield (acc.updated(propName, valid), seen + lower)
      }
      .map(_._1)

  /** Validates `eventType.inputSchema` `x-mcp-header` annotations per SEP-3415 §6. */
  def validateEventTypeHeaders(eventType: EventType): Either[String, Map[String, String]] =
    extractHeaderParams(eventType.inputSchema)

  private[events] def decodeStreamNotification(
      method: String,
      params: Option[Json]
  ): Either[String, EventStreamNotification] =
    val json = params.getOrElse(Json.obj())
    method match
      case m if m == (EventsMethod.Active: String) =>
        json.as[EventsActiveNotificationParams].map(EventStreamNotification.Active.apply).leftMap(_.getMessage)
      case m if m == (EventsMethod.Event: String) =>
        json.as[EventNotificationParams].map(EventStreamNotification.Event.apply).leftMap(_.getMessage)
      case m if m == (EventsMethod.Heartbeat: String) =>
        json.as[EventsHeartbeatNotificationParams].map(EventStreamNotification.Heartbeat.apply).leftMap(_.getMessage)
      case m if m == (EventsMethod.Error: String) =>
        json.as[EventsErrorNotificationParams].map(EventStreamNotification.Error.apply).leftMap(_.getMessage)
      case m if m == (EventsMethod.Terminated: String) =>
        json.as[EventsErrorNotificationParams].map(EventStreamNotification.Terminated.apply).leftMap(_.getMessage)
      case other =>
        Left(s"unexpected event stream notification method '$other'")

  /** Builds an [[EventsClient]] over an existing [[ClientTransport]].
    *
    * For push streaming (`stream` / `streamResilient`), wire the transport's notification callback
    * to [[EventsClient.handleNotification]], or use [[withTransport]], [[withTransportResource]],
    * [[inProcess]], or [[lines]].
    */
  def apply[F[_]: Temporal](
      transport: ClientTransport[F],
      info: Implementation = DefaultInfo,
      handlers: InputHandlers[F] = InputHandlers.none[F],
      onNotification: Option[JsonRpcMessage.Notification => F[Unit]] = None,
      sendCancelNotification: Boolean = false
  ): F[EventsClient[F]] =
    val fallback = onNotification.getOrElse((_: JsonRpcMessage.Notification) => Temporal[F].unit)
    for
      client  <- McpClient[F](transport, info, handlers)
      ids     <- Ref.of[F, Long](0L)
      streams <- Ref.of[F, Map[RequestId, Queue[F, StreamSignal]]](Map.empty)
    yield new EventsClient[F](client, transport, info, ids, streams, fallback, sendCancelNotification)

  /** Builds an [[EventsClient]] whose transport receives the client's notification router directly
    * (ideal for `McpHttpClient.transport` and `ClientTransport.inProcess`).
    *
    * `sendCancelNotification` defaults to `false`, matching Streamable HTTP where cancelling an
    * `events/stream` aborts the HTTP stream without an extra `notifications/cancelled` POST.
    */
  def withTransport[F[_]: Temporal](
      makeTransport: (JsonRpcMessage.Notification => F[Unit]) => ClientTransport[F],
      info: Implementation = DefaultInfo,
      handlers: InputHandlers[F] = InputHandlers.none[F],
      onNotification: Option[JsonRpcMessage.Notification => F[Unit]] = None,
      sendCancelNotification: Boolean = false
  ): F[EventsClient[F]] =
    val fallback = onNotification.getOrElse((_: JsonRpcMessage.Notification) => Temporal[F].unit)
    for
      ids       <- Ref.of[F, Long](0L)
      streams   <- Ref.of[F, Map[RequestId, Queue[F, StreamSignal]]](Map.empty)
      router     = makeRouter[F](streams, fallback)
      transport  = makeTransport(router)
      client    <- McpClient[F](transport, info, handlers)
    yield new EventsClient[F](client, transport, info, ids, streams, fallback, sendCancelNotification)

  /** Builds an [[EventsClient]] over a resource-managed [[ClientTransport]] (ideal for
    * `ClientTransport.lines` or resource-backed HTTP/stdio transports).
    */
  def withTransportResource[F[_]: Temporal](
      makeTransport: (JsonRpcMessage.Notification => F[Unit]) => Resource[F, ClientTransport[F]],
      info: Implementation = DefaultInfo,
      handlers: InputHandlers[F] = InputHandlers.none[F],
      onNotification: Option[JsonRpcMessage.Notification => F[Unit]] = None,
      sendCancelNotification: Boolean = false
  ): Resource[F, EventsClient[F]] =
    val fallback = onNotification.getOrElse((_: JsonRpcMessage.Notification) => Temporal[F].unit)
    for
      ids       <- Resource.eval(Ref.of[F, Long](0L))
      streams   <- Resource.eval(Ref.of[F, Map[RequestId, Queue[F, StreamSignal]]](Map.empty))
      router     = makeRouter[F](streams, fallback)
      transport <- makeTransport(router)
      client    <- Resource.eval(McpClient[F](transport, info, handlers))
    yield new EventsClient[F](client, transport, info, ids, streams, fallback, sendCancelNotification)

  /** Connects directly to an in-process [[ServerHandler]] with full incremental streaming support. */
  def inProcess[F[_]: Temporal](
      server: ServerHandler[F],
      info: Implementation = DefaultInfo,
      handlers: InputHandlers[F] = InputHandlers.none[F],
      onNotification: Option[JsonRpcMessage.Notification => F[Unit]] = None
  ): F[EventsClient[F]] =
    withTransport[F](
      router => ClientTransport.inProcess[F](server, router),
      info = info,
      handlers = handlers,
      onNotification = onNotification,
      sendCancelNotification = true
    )

  /** Connects over newline-delimited JSON-RPC streams (such as [[ironmcp.transport.Stdio.pipe]]).
    *
    * Uses `sendCancelNotification = false` because [[ClientTransport.lines]] already sends
    * `notifications/cancelled` automatically when an in-flight request fiber is cancelled.
    */
  def lines[F[_]: Temporal](
      incoming: Stream[F, String],
      send: String => F[Unit],
      info: Implementation = DefaultInfo,
      handlers: InputHandlers[F] = InputHandlers.none[F],
      onNotification: Option[JsonRpcMessage.Notification => F[Unit]] = None
  ): Resource[F, EventsClient[F]] =
    withTransportResource[F](
      router => ClientTransport.lines[F](incoming, send, router),
      info = info,
      handlers = handlers,
      onNotification = onNotification,
      sendCancelNotification = false
    )

  private def makeRouter[F[_]: Temporal](
      activeStreams: Ref[F, Map[RequestId, Queue[F, StreamSignal]]],
      onOtherNotification: JsonRpcMessage.Notification => F[Unit]
  ): JsonRpcMessage.Notification => F[Unit] = notification =>
    val method: String = notification.method
    if !StreamNotificationMethods.contains(method) then
      onOtherNotification(notification)
    else
      val subIdOpt = notification.params.flatMap(
        _.hcursor.downField("_meta").get[RequestId](EventsExtension.SubscriptionIdMetaKey).toOption
      )
      subIdOpt match
        case None =>
          onOtherNotification(notification)
        case Some(subId) =>
          activeStreams.get.flatMap(_.get(subId) match
            case None =>
              onOtherNotification(notification)
            case Some(queue) =>
              decodeStreamNotification(method, notification.params) match
                case Right(parsed) =>
                  queue.offer(StreamSignal.Item(parsed))
                case Left(reason) =>
                  queue.offer(StreamSignal.Failed(McpClientError.Malformed(s"$method: $reason")))
          )
