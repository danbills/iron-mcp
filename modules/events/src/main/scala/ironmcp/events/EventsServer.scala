package ironmcp
package events

import cats.ApplicativeThrow
import cats.effect.{Concurrent, Deferred, Ref, Resource, Temporal}
import cats.effect.std.Queue
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.Stream
import io.circe.{Decoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.{McpException, McpServer, NotificationSink, OnUnhandled, ServerHandler}

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.*

/** Server wrapper implementing the MCP Events Extension (`io.modelcontextprotocol/events`, SEP-3415).
  *
  * Wraps an underlying [[ServerHandler]], advertises `io.modelcontextprotocol/events`
  * in `server/discover`, intercepts `subscriptions/listen` for `eventsListChanged`,
  * and serves `events/list`, `events/poll`, `events/stream`, `events/subscribe`, and
  * `events/unsubscribe`.
  *
  * For multi-tenant or authenticated servers (and mandatory for webhook delivery),
  * bind the authenticated caller per request via [[forPrincipal]], e.g. from
  * `McpHttp.routesFor` or `McpAuthServer`.
  */
final class EventsServer[F[_]] private (
    val underlying: ServerHandler[F],
    val provider: EventProvider[F],
    val webhookDispatcher: Option[WebhookDispatcher[F]],
    val principal: Option[String],
    val config: EventsServer.Config[F],
    streamLimiter: EventsServer.StreamLimiter[F]
)(using F: Temporal[F])
    extends ServerHandler[F]:

  import EventsServer.*

  private val hook: OnUnhandled[F] = config.onUnhandled.getOrElse(OnUnhandled.noop[F])

  /** Returns a lightweight per-request view bound to `newPrincipal`, sharing stream concurrency limits. */
  def forPrincipal(newPrincipal: Option[String]): EventsServer[F] =
    new EventsServer[F](underlying, provider, webhookDispatcher, newPrincipal, config, streamLimiter)

  /** Returns a view wrapping a different underlying handler (e.g. a per-request scoped `McpServer`). */
  def withUnderlying(newUnderlying: ServerHandler[F]): EventsServer[F] =
    new EventsServer[F](newUnderlying, provider, webhookDispatcher, principal, config, streamLimiter)

  /** Returns a lightweight per-request view backed by `newProvider` (e.g. a caller-scoped
    * filtered [[EventProvider]]), preserving the shared stream concurrency limiter,
    * underlying handler, webhook dispatcher, principal, and configuration.
    */
  def withProvider(newProvider: EventProvider[F]): EventsServer[F] =
    new EventsServer[F](underlying, newProvider, webhookDispatcher, principal, config, streamLimiter)

  def handle(message: JsonRpcMessage): F[Option[JsonRpcMessage]] =
    handleEmitting(message, NotificationSink.discard[F])

  override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[F]): F[Option[JsonRpcMessage]] =
    message match
      case req @ JsonRpcMessage.Request(id, method, params) =>
        (method: String) match
          case m if m == Method.Discover.wire            => handleDiscover(req)
          case m if m == Method.SubscriptionsListen.wire => handleSubscriptionsListen(req, emit)
          case m if m == (EventsMethod.ListEvents: String)  => handleList(id, params)
          case m if m == (EventsMethod.Poll: String)        => handlePoll(id, params)
          case m if m == (EventsMethod.Stream: String)      => handleStream(id, params, emit)
          case m if m == (EventsMethod.Subscribe: String)   => handleSubscribe(id, params)
          case m if m == (EventsMethod.Unsubscribe: String) => handleUnsubscribe(id, params)
          case _                                            => underlying.handleEmitting(req, emit)
      case other =>
        underlying.handleEmitting(other, emit)

  def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[F]): F[Option[JsonRpcMessage]] =
    handleEmittingRecovering(message, NotificationSink.discard[F])

  override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[F])(using
      ApplicativeThrow[F]
  ): F[Option[JsonRpcMessage]] =
    OnUnhandled.recover(message, hook)(handleEmitting(message, emit))

  private def handleDiscover(req: JsonRpcMessage.Request): F[Option[JsonRpcMessage]] =
    underlying.handle(req).map {
      case Some(JsonRpcMessage.Success(id, json)) =>
        val capability       = EventsCapability(listChanged = if provider.supportsListChanged then Some(true) else None)
        val (extKey, extObj) = EventsExtension.serverExtension(capability)
        val updated = json.hcursor
          .downField("capabilities")
          .withFocus(_.mapObject { capabilities =>
            val extensions = capabilities("extensions").flatMap(_.asObject).getOrElse(JsonObject.empty)
            capabilities.add("extensions", Json.fromJsonObject(extensions.add(extKey, Json.fromJsonObject(extObj))))
          })
          .top
          .getOrElse(json)
        Some(JsonRpcMessage.Success(id, updated))
      case other => other
    }

  private def handleSubscriptionsListen(
      req: JsonRpcMessage.Request,
      emit: NotificationSink[F]
  ): F[Option[JsonRpcMessage]] =
    if !provider.supportsListChanged then
      // Never echo eventsListChanged when the provider does not support it.
      val strippedEmit: NotificationSink[F] = n =>
        if (n.method: String) == Method.SubscriptionsAcknowledged.wire then
          emit(n.copy(params = setEventsListChanged(n.params, enabled = false)))
        else emit(n)
      underlying.handleEmitting(req, strippedEmit)
    else
      McpServer
        .withParams[F, SubscriptionsListenParams](req.params) { p =>
          McpServer.checkVersion(p._meta) match
            case Left(err) => F.pure(Left(err))
            case Right(_) =>
              if !p.notifications.eventsListChanged.contains(true) then
                F.pure(Right(Json.Null)) // sentinel handled below via direct delegation
              else F.pure(Right(Json.True))
        }
        .flatMap {
          case Left(err) =>
            F.pure(Some(JsonRpcMessage.Failure(Some(req.id), err)))
          case Right(json) if json.isNull =>
            underlying.handleEmitting(req, emit)
          case Right(_) =>
            runEventsListChangedListen(req, emit)
        }

  private def runEventsListChangedListen(
      req: JsonRpcMessage.Request,
      emit: NotificationSink[F]
  ): F[Option[JsonRpcMessage]] =
    val changesResource: Resource[F, Stream[F, Unit]] = provider.subscribeListChanged

    val listChangedNotif: JsonRpcMessage.Notification = JsonRpcMessage.Notification(
      EventsMethod.ListChanged,
      Some(ListChangedParams(Some(NotificationMeta(subscriptionId = Some(req.id)))).asJson)
    )
    val defaultAckNotif: JsonRpcMessage.Notification = JsonRpcMessage.Notification(
      Method.SubscriptionsAcknowledged.wire.assume[Not[Empty]],
      Some(
        SubscriptionsAcknowledgedParams(
          notifications = SubscriptionFilter(eventsListChanged = Some(true)),
          _meta = Some(NotificationMeta(subscriptionId = Some(req.id)))
        ).asJson
      )
    )

    changesResource.use { changes =>
      for
        ackedRef <- Ref.of[F, Boolean](false)
        ackGate  <- Deferred[F, Unit]
        interceptEmit: NotificationSink[F] = n =>
          if (n.method: String) == Method.SubscriptionsAcknowledged.wire then
            val augmented = n.copy(params = setEventsListChanged(n.params, enabled = true))
            emit(augmented) *> ackedRef.set(true) *> ackGate.complete(()).void
          else emit(n)
        result <- F.bracketCase(
                    F.start(ackGate.get *> changes.evalMap(_ => emit(listChangedNotif)).compile.drain)
                  ) { changesFiber =>
                    underlying.handleEmitting(req, interceptEmit).flatMap {
                      case Some(JsonRpcMessage.Failure(_, err)) if err.code == ErrorCode.MethodNotFound =>
                        // Underlying server has no SubscriptionProvider; EventsServer owns the stream.
                        emit(defaultAckNotif) *>
                          ackGate.complete(()).void *>
                          changesFiber.joinWithNever.as(
                            Some(JsonRpcMessage.Success(req.id, SubscriptionsListenResult(req.id).asJson))
                          )
                      case Some(success @ JsonRpcMessage.Success(_, _)) =>
                        ackedRef.get.flatMap {
                          case true =>
                            // Underlying ran its own acknowledged stream and finished.
                            changesFiber.cancel.as(Some(success))
                          case false =>
                            // Underlying answered immediately (stateless provider) without emitting acknowledged.
                            emit(defaultAckNotif) *>
                              ackGate.complete(()).void *>
                              changesFiber.joinWithNever.as(Some(success))
                        }
                      case other =>
                        changesFiber.cancel.as(other)
                    }
                  } { (changesFiber, _) =>
                    changesFiber.cancel
                  }
      yield result
    }

  private def handleList(id: RequestId, params: Option[Json]): F[Option[JsonRpcMessage]] =
    withEventParams[ListEventsRequestParams](id, params)(_._meta) { p =>
      provider.list(p.cursor).map(res => Right(res.asJson))
    }

  private def handlePoll(id: RequestId, params: Option[Json]): F[Option[JsonRpcMessage]] =
    withEventParams[PollEventsRequestParams](id, params)(_._meta) { p =>
      provider.find(p.name).flatMap {
        case None =>
          F.pure(Left(EventsError.notFound(Some(NotFoundKind.Event), s"event '${p.name}' not found".assume[Not[Empty]])))
        case Some(event) =>
          if !event.supports(EventDeliveryMode.Poll) then
            F.pure(Left(unsupportedMode(p.name, EventDeliveryMode.Poll)))
          else
            event.pollHandler match
              case None =>
                F.pure(Left(unsupportedMode(p.name, EventDeliveryMode.Poll)))
              case Some(pollFn) =>
                val rawArgs = p.arguments.getOrElse(JsonObject.empty)
                authorizeAndValidate(event, rawArgs).flatMap {
                  case Left(err) => F.pure(Left(err))
                  case Right(validArgs) =>
                    pollFn(principal, validArgs, p.cursor, p.maxAgeMs, p.maxEvents).map { outcome =>
                      val result = PollEventsResult(
                        events = outcome.events.map(_.withoutCursor),
                        cursor = outcome.cursor,
                        truncated = outcome.truncated,
                        hasMore = outcome.hasMore,
                        nextPollMs = outcome.nextPollMs
                      )
                      Right(result.asJson)
                    }
                }
      }
    }

  private def handleStream(
      id: RequestId,
      params: Option[Json],
      emit: NotificationSink[F]
  ): F[Option[JsonRpcMessage]] =
    withEventParams[StreamEventsRequestParams](id, params)(_._meta) { p =>
      provider.find(p.name).flatMap {
        case None =>
          F.pure(Left(EventsError.notFound(Some(NotFoundKind.Event), s"event '${p.name}' not found".assume[Not[Empty]])))
        case Some(event) =>
          if !event.supports(EventDeliveryMode.Push) then
            F.pure(Left(unsupportedMode(p.name, EventDeliveryMode.Push)))
          else
            event.streamHandler match
              case None =>
                F.pure(Left(unsupportedMode(p.name, EventDeliveryMode.Push)))
              case Some(streamFn) =>
                val rawArgs = p.arguments.getOrElse(JsonObject.empty)
                authorizeAndValidate(event, rawArgs).flatMap {
                  case Left(err) => F.pure(Left(err))
                  case Right(validArgs) =>
                    withStreamSlot {
                      streamFn(principal, validArgs, p.cursor, p.maxAgeMs).flatMap { start =>
                        val heartbeatMs = computeHeartbeatMs(p.heartbeatMs)
                        val streamMeta  = EventStreamMeta(id)
                        runPushStream(start, heartbeatMs, streamMeta, emit).as(
                          Right(StreamEventsResult(id).asJson)
                        )
                      }
                    }
                }
      }
    }

  private def handleSubscribe(id: RequestId, params: Option[Json]): F[Option[JsonRpcMessage]] =
    withEventParams[SubscribeEventsRequestParams](id, params)(_._meta) { p =>
      principal match
        case None =>
          F.pure(Left(EventsError.forbidden("webhook subscriptions require an authenticated principal")))
        case Some(caller) =>
          provider.find(p.name).flatMap {
            case None =>
              F.pure(Left(EventsError.notFound(Some(NotFoundKind.Event), s"event '${p.name}' not found".assume[Not[Empty]])))
            case Some(event) =>
              webhookDispatcher match
                case None =>
                  F.pure(Left(unsupportedMode(p.name, EventDeliveryMode.Webhook)))
                case Some(dispatcher) =>
                  if !event.supports(EventDeliveryMode.Webhook) || event.webhookSource.isEmpty then
                    F.pure(Left(unsupportedMode(p.name, EventDeliveryMode.Webhook)))
                  else
                    val rawArgs = p.arguments.getOrElse(JsonObject.empty)
                    authorizeAndValidate(event, rawArgs).flatMap {
                      case Left(err) => F.pure(Left(err))
                      case Right(_) =>
                        dispatcher
                          .subscribe(caller, event, p.arguments, p.delivery, p.cursor, p.maxAgeMs, p.ttlMs)
                          .map(_.map(_.asJson))
                    }
          }
    }

  private def handleUnsubscribe(id: RequestId, params: Option[Json]): F[Option[JsonRpcMessage]] =
    withEventParams[UnsubscribeEventsRequestParams](id, params)(_._meta) { p =>
      principal match
        case None =>
          F.pure(Left(EventsError.forbidden("webhook subscriptions require an authenticated principal")))
        case Some(caller) =>
          webhookDispatcher match
            case None =>
              F.pure(Left(unsupportedMode(p.name, EventDeliveryMode.Webhook)))
            case Some(dispatcher) =>
              dispatcher.unsubscribe(caller, p.name, p.arguments, p.delivery.url).map(_.map(_.asJson))
    }

  private def runPushStream(
      start: StreamStart[F],
      heartbeatMs: PositiveLong,
      streamMeta: EventStreamMeta,
      emit: NotificationSink[F]
  ): F[Unit] =
    val activeParams = EventsActiveNotificationParams(
      cursor = start.cursor,
      truncated = start.truncated,
      heartbeatMs = heartbeatMs,
      _meta = streamMeta
    )
    val heartbeatDuration = (heartbeatMs: Long).millis

    for
      _     <- emit(JsonRpcMessage.Notification(EventsMethod.Active, Some(activeParams.asJson)))
      queue <- Queue.bounded[F, Either[Throwable, Option[EventStreamItem]]](MaxQueuedItems)
      _ <- F.bracketCase(
             F.start(
               start.stream
                 .evalMap(item => queue.offer(Right(Some(item))))
                 .compile
                 .drain
                 .attempt
                 .flatMap {
                   case Right(_)  => queue.offer(Right(None))
                   case Left(err) => queue.offer(Left(err))
                 }
             )
           ) { _ =>
             def loop(lastCursor: Option[String]): F[Unit] =
               F.race(F.sleep(heartbeatDuration), queue.take).flatMap {
                 case Left(_) =>
                   val hb = EventsHeartbeatNotificationParams(lastCursor, streamMeta)
                   emit(JsonRpcMessage.Notification(EventsMethod.Heartbeat, Some(hb.asJson))) *>
                     loop(lastCursor)

                 case Right(Left(err)) =>
                   F.raiseError(err)

                 case Right(Right(None)) =>
                   F.unit

                 case Right(Right(Some(item))) =>
                   item match
                     case EventStreamItem.Event(occ) =>
                       val notif      = EventNotificationParams.fromOccurrence(occ, streamMeta)
                       val nextCursor = occ.cursor.orElse(lastCursor)
                       emit(JsonRpcMessage.Notification(EventsMethod.Event, Some(notif.asJson))) *>
                         loop(nextCursor)

                     case EventStreamItem.Gap(gapCursor) =>
                       val midActive = EventsActiveNotificationParams(
                         cursor = gapCursor,
                         truncated = true,
                         heartbeatMs = heartbeatMs,
                         _meta = streamMeta
                       )
                       emit(JsonRpcMessage.Notification(EventsMethod.Active, Some(midActive.asJson))) *>
                         loop(gapCursor)

                     case EventStreamItem.Error(err) =>
                       val errParams = EventsErrorNotificationParams(err, streamMeta)
                       emit(JsonRpcMessage.Notification(EventsMethod.Error, Some(errParams.asJson))) *>
                         loop(lastCursor)

                     case EventStreamItem.Terminated(err) =>
                       val termParams = EventsErrorNotificationParams(err, streamMeta)
                       emit(JsonRpcMessage.Notification(EventsMethod.Terminated, Some(termParams.asJson)))
               }

             loop(start.cursor)
           } { (producerFiber, _) =>
             producerFiber.cancel
           }
    yield ()

  private def withStreamSlot(run: F[Either[JsonRpcError, Json]]): F[Either[JsonRpcError, Json]] =
    config.maxConcurrentStreamsPerPrincipal match
      case None => run
      case Some(limit) =>
        val key = principal
        F.uncancelable { poll =>
          streamLimiter.tryAcquire(key, limit).flatMap {
            case false =>
              F.pure(
                Left(
                  EventsError.resourceExhausted(
                    "streams",
                    Some(limit),
                    "maximum concurrent event streams reached for principal"
                  )
                )
              )
            case true =>
              poll(run).guarantee(streamLimiter.release(key))
          }
        }

  private[events] def computeHeartbeatMs(requested: Option[PositiveLong]): PositiveLong =
    EventsServer.computeHeartbeatMs(config.defaultHeartbeatMs, config.minHeartbeatMs, config.maxHeartbeatMs, requested)

  private def authorizeAndValidate(event: McpEvent[F], rawArgs: JsonObject): F[Either[JsonRpcError, JsonObject]] =
    event.validateArgs(rawArgs) match
      case Left(msg) =>
        val nonEmpty: NonEmptyString = if msg.isEmpty then "invalid event arguments" else msg.assume[Not[Empty]]
        F.pure(Left(JsonRpcError(ErrorCode.InvalidParams, nonEmpty)))
      case Right(validArgs) =>
        event.authorize(principal, validArgs).attempt.flatMap {
          case Left(McpException(err)) => F.pure(Left(err))
          case Left(other)             => F.raiseError(other)
          case Right(false) =>
            F.pure(Left(EventsError.forbidden(s"not authorized for event '${event.name}'".assume[Not[Empty]])))
          case Right(true) =>
            F.pure(Right(validArgs))
        }

  private def withEventParams[P: Decoder](id: RequestId, params: Option[Json])(metaOf: P => RequestMeta)(
      run: P => F[Either[JsonRpcError, Json]]
  ): F[Option[JsonRpcMessage]] =
    McpServer
      .withParams[F, P](params) { decoded =>
        McpServer.checkVersion(metaOf(decoded)) match
          case Left(err) => F.pure(Left(err))
          case Right(_)  => run(decoded)
      }
      .map {
        case Right(res) => Some(JsonRpcMessage.Success(id, res))
        case Left(err)  => Some(JsonRpcMessage.Failure(Some(id), err))
      }

  private def unsupportedMode(name: NonEmptyString, mode: EventDeliveryMode): JsonRpcError =
    EventsError.unsupported(
      feature = "deliveryMode",
      value = Some(mode.asJson),
      message = s"event '$name' does not support ${mode.wire} delivery".assume[Not[Empty]]
    )

object EventsServer:

  /** Per stream, before its source has to wait; `ReplayBuffer` then reports a gap. */
  private val MaxQueuedItems: Int = 64

  /** Configuration for [[EventsServer]]. */
  final case class Config[F[_]](
      defaultHeartbeatMs: Long = 30000L,
      minHeartbeatMs: Long = 1000L,
      maxHeartbeatMs: Long = 300000L,
      maxConcurrentStreamsPerPrincipal: Option[Int] = None,
      onUnhandled: Option[OnUnhandled[F]] = None
  )

  /** Constructs an [[EventsServer]] synchronously, mirroring [[ironmcp.tasks.TaskServer.apply]]. */
  def apply[F[_]: Temporal](
      underlying: ServerHandler[F],
      provider: EventProvider[F],
      webhookDispatcher: Option[WebhookDispatcher[F]] = None,
      principal: Option[String] = None,
      config: Config[F] = Config[F]()
  ): EventsServer[F] =
    new EventsServer[F](underlying, provider, webhookDispatcher, principal, config, StreamLimiter.atomic[F])

  /** Constructs an [[EventsServer]] with a pure `Ref`-backed concurrent-stream limiter. */
  def create[F[_]: Temporal](
      underlying: ServerHandler[F],
      provider: EventProvider[F],
      webhookDispatcher: Option[WebhookDispatcher[F]] = None,
      principal: Option[String] = None,
      config: Config[F] = Config[F]()
  ): F[EventsServer[F]] =
    Ref.of[F, Map[Option[String], Int]](Map.empty).map { ref =>
      new EventsServer[F](underlying, provider, webhookDispatcher, principal, config, StreamLimiter.fromRef(ref))
    }

  private[events] def computeHeartbeatMs(
      defaultHeartbeatMs: Long,
      minHeartbeatMs: Long,
      maxHeartbeatMs: Long,
      requested: Option[PositiveLong]
  ): PositiveLong =
    val minHb   = math.max(1L, minHeartbeatMs)
    val maxHb   = math.max(minHb, maxHeartbeatMs)
    val base    = requested.fold(defaultHeartbeatMs)(v => v: Long)
    val clamped = math.max(minHb, math.min(maxHb, base))
    clamped.assume[PositiveLongC]

  private[events] trait StreamLimiter[F[_]]:
    def tryAcquire(principalKey: Option[String], limit: Int): F[Boolean]
    def release(principalKey: Option[String]): F[Unit]

  private[events] object StreamLimiter:
    def fromRef[F[_]](ref: Ref[F, Map[Option[String], Int]]): StreamLimiter[F] =
      new StreamLimiter[F]:
        def tryAcquire(principalKey: Option[String], limit: Int): F[Boolean] =
          ref.modify { current =>
            val count = current.getOrElse(principalKey, 0)
            if count >= limit then (current, false)
            else (current.updated(principalKey, count + 1), true)
          }

        def release(principalKey: Option[String]): F[Unit] =
          ref.update { current =>
            val count = current.getOrElse(principalKey, 0)
            if count <= 1 then current - principalKey else current.updated(principalKey, count - 1)
          }

    def atomic[F[_]](using F: Concurrent[F]): StreamLimiter[F] =
      val state = new AtomicReference[Map[Option[String], Int]](Map.empty)
      new StreamLimiter[F]:
        def tryAcquire(principalKey: Option[String], limit: Int): F[Boolean] =
          F.unit.map { _ =>
            var acquired = false
            var done     = false
            while !done do
              val cur   = state.get()
              val count = cur.getOrElse(principalKey, 0)
              if count >= limit then
                acquired = false
                done = true
              else
                val next = cur.updated(principalKey, count + 1)
                if state.compareAndSet(cur, next) then
                  acquired = true
                  done = true
            acquired
          }

        def release(principalKey: Option[String]): F[Unit] =
          F.unit.map { _ =>
            var done = false
            while !done do
              val cur   = state.get()
              val count = cur.getOrElse(principalKey, 0)
              val next  = if count <= 1 then cur - principalKey else cur.updated(principalKey, count - 1)
              if state.compareAndSet(cur, next) then done = true
          }

  private def setEventsListChanged(params: Option[Json], enabled: Boolean): Option[Json] =
    params.map { json =>
      json.hcursor
        .downField("notifications")
        .withFocus(_.mapObject { obj =>
          if enabled then obj.add("eventsListChanged", Json.fromBoolean(true))
          else obj.remove("eventsListChanged")
        })
        .top
        .getOrElse(json)
    }
