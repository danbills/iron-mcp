package ironmcp
package events

import cats.effect.{Async, Clock, Concurrent, Ref, Resource, Temporal}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.Stream
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.eventlog.EventLog
import ironmcp.protocol.*

/** Initial position and live stream returned when subscribing to a push/webhook source. */
final case class StreamStart[F[_]](
    cursor: Option[String],
    truncated: Boolean,
    stream: Stream[F, EventStreamItem]
)

/** Bounded replay buffer and live fan-out hub for one event stream `(eventName, canonicalArgs)`.
  *
  * Supports poll (stateless cursor replay + `maxAgeMs` + `maxEvents`/`hasMore`),
  * push (`events/stream`), and webhook delivery, with gap detection on bounded retention
  * or slow-consumer overflow.
  */
trait ReplayBuffer[F[_]]:

  /** Records a new occurrence, assigning its cursor (when replayable) and waking live subscribers. */
  def publish(occurrence: EventOccurrence): F[EventOccurrence]

  /** Current stream position (`None` for non-replayable buffers). */
  def currentCursor: F[Option[String]]

  /** Polls events after `cursor`, respecting `maxAgeMs` and `maxEvents`. */
  def poll(
      cursor: Option[String],
      maxAgeMs: Option[Long],
      maxEvents: Option[Int],
      defaultNextPollMs: NonNegativeLong = 1000L
  ): F[PollOutcome]

  /** Atomically snapshots replayable backlog after `cursor` and attaches a live stream. */
  def subscribe(cursor: Option[String], maxAgeMs: Option[Long]): F[StreamStart[F]]

  /** Broadcasts a recoverable stream error to all currently attached live subscribers. */
  def emitError(error: JsonRpcError): F[Unit]

  /** Broadcasts a terminal error and closes all currently attached live subscribers. */
  def terminate(error: JsonRpcError): F[Unit]

object ReplayBuffer:

  private final case class Subscriber[F[_]](
      id: Long,
      queue: Queue[F, Option[EventStreamItem]],
      closed: Ref[F, Boolean]
  )

  private final case class HubState[F[_]](
      replay: ReplayState,
      nextSubscriberId: Long,
      subscribers: Map[Long, Subscriber[F]]
  )

  /** Bounded in-memory replay buffer with monotonic numeric cursors and live subscriber fan-out. */
  def inMemory[F[_]](
      maxRetained: Int = 1024,
      maxRetentionMs: Option[Long] = None,
      maxSubscriberQueue: Int = 256
  )(using F: Temporal[F]): F[ReplayBuffer[F]] =
    Ref.of[F, HubState[F]](HubState(ReplayState.empty, 1L, Map.empty)).map { stateRef =>
      new ReplayBuffer[F]:
        private val queueCap = math.max(1, maxSubscriberQueue)

        def currentCursor: F[Option[String]] =
          stateRef.get.map(s => Some(s.replay.headCursor))

        def publish(occurrence: EventOccurrence): F[EventOccurrence] =
          for
            now <- F.realTime
            (entry, subs) <- stateRef.modify { s =>
              val (nextReplay, buffered) = s.replay.append(occurrence, now.toMillis, maxRetained, maxRetentionMs)
              (s.copy(replay = nextReplay), (buffered, s.subscribers.values.toList))
            }
            item = EventStreamItem.Event(entry.occurrence)
            _ <- subs.traverse_ { sub =>
              sub.closed.get.flatMap { isClosed =>
                if isClosed then F.unit
                else
                  sub.queue.tryOffer(Some(item)).flatMap {
                    case true => F.unit
                    case false =>
                      // Slow subscriber overflow: drop one queued item and push a Gap signal.
                      sub.queue.tryTake *> sub.queue.tryOffer(Some(EventStreamItem.Gap(Some(entry.seq.toString)))).void
                  }
              }
            }
          yield entry.occurrence

        def poll(
            cursor: Option[String],
            maxAgeMs: Option[Long],
            maxEvents: Option[Int],
            defaultNextPollMs: NonNegativeLong
        ): F[PollOutcome] =
          for
            now   <- F.realTime
            state <- stateRef.get
          yield
            val (available, startCursor, truncated) =
              state.replay.replayFrom(cursor, maxAgeMs, now.toMillis, maxRetentionMs)
            val (taken, hasMore) = maxEvents match
              case Some(limit) if available.size > limit => (available.take(limit), true)
              case _                                     => (available, false)
            val resultCursor = taken.lastOption.map(_.seq.toString).getOrElse(startCursor)
            PollOutcome(
              events = taken.map(_.occurrence.withoutCursor).toList,
              cursor = Some(resultCursor),
              truncated = truncated,
              hasMore = hasMore,
              nextPollMs = defaultNextPollMs
            )

        def subscribe(cursor: Option[String], maxAgeMs: Option[Long]): F[StreamStart[F]] =
          for
            now    <- F.realTime
            queue  <- Queue.bounded[F, Option[EventStreamItem]](queueCap)
            closed <- Ref.of[F, Boolean](false)
            (subId, backlog, startCursor, truncated) <- stateRef.modify { s =>
              val (events, startPos, isTruncated) = s.replay.replayFrom(cursor, maxAgeMs, now.toMillis, maxRetentionMs)
              val id                              = s.nextSubscriberId
              val sub                             = Subscriber(id, queue, closed)
              val next                            = s.copy(nextSubscriberId = id + 1L, subscribers = s.subscribers.updated(id, sub))
              (next, (id, events, startPos, isTruncated))
            }
            live = Stream
              .emits(backlog.map(e => EventStreamItem.Event(e.occurrence)))
              .append(Stream.fromQueueNoneTerminated(queue))
              .onFinalize(closed.set(true) *> stateRef.update(s => s.copy(subscribers = s.subscribers - subId)))
          yield StreamStart(Some(startCursor), truncated, live)

        def emitError(error: JsonRpcError): F[Unit] =
          stateRef.get.flatMap { s =>
            s.subscribers.values.toList.traverse_ { sub =>
              sub.closed.get.flatMap { isClosed =>
                if isClosed then F.unit else sub.queue.tryOffer(Some(EventStreamItem.Error(error))).void
              }
            }
          }

        def terminate(error: JsonRpcError): F[Unit] =
          stateRef.modify(s => (s.copy(subscribers = Map.empty), s.subscribers.values.toList)).flatMap { subs =>
            subs.traverse_ { sub =>
              sub.closed.set(true) *>
                sub.queue.tryOffer(Some(EventStreamItem.Terminated(error))).void *>
                sub.queue.tryOffer(None).void
            }
          }
    }

  /** Non-replayable live-only buffer: always reports `cursor = None` and `truncated = false`,
    * ignores `maxAgeMs`, and delivers only live occurrences published while subscribed.
    */
  def nonReplayable[F[_]](maxSubscriberQueue: Int = 256)(using F: Concurrent[F]): F[ReplayBuffer[F]] =
    final case class LiveState(nextId: Long, subscribers: Map[Long, Subscriber[F]])
    Ref.of[F, LiveState](LiveState(1L, Map.empty)).map { stateRef =>
      new ReplayBuffer[F]:
        private val queueCap = math.max(1, maxSubscriberQueue)

        def currentCursor: F[Option[String]] = F.pure(None)

        def publish(occurrence: EventOccurrence): F[EventOccurrence] =
          val stripped = occurrence.withoutCursor
          val item     = EventStreamItem.Event(stripped)
          stateRef.get.flatMap { s =>
            s.subscribers.values.toList.traverse_ { sub =>
              sub.closed.get.flatMap { isClosed =>
                if isClosed then F.unit
                else
                  sub.queue.tryOffer(Some(item)).flatMap {
                    case true => F.unit
                    case false =>
                      sub.queue.tryTake *> sub.queue.tryOffer(Some(EventStreamItem.Gap(None))).void
                  }
              }
            }
          }.as(stripped)

        def poll(
            cursor: Option[String],
            maxAgeMs: Option[Long],
            maxEvents: Option[Int],
            defaultNextPollMs: NonNegativeLong
        ): F[PollOutcome] =
          F.pure(PollOutcome(Nil, None, truncated = false, hasMore = false, nextPollMs = defaultNextPollMs))

        def subscribe(cursor: Option[String], maxAgeMs: Option[Long]): F[StreamStart[F]] =
          for
            queue  <- Queue.bounded[F, Option[EventStreamItem]](queueCap)
            closed <- Ref.of[F, Boolean](false)
            subId <- stateRef.modify { s =>
              val id  = s.nextId
              val sub = Subscriber(id, queue, closed)
              (LiveState(id + 1L, s.subscribers.updated(id, sub)), id)
            }
            live = Stream
              .fromQueueNoneTerminated(queue)
              .onFinalize(closed.set(true) *> stateRef.update(s => s.copy(subscribers = s.subscribers - subId)))
          yield StreamStart(None, truncated = false, live)

        def emitError(error: JsonRpcError): F[Unit] =
          stateRef.get.flatMap { s =>
            s.subscribers.values.toList.traverse_ { sub =>
              sub.closed.get.flatMap { isClosed =>
                if isClosed then F.unit else sub.queue.tryOffer(Some(EventStreamItem.Error(error))).void
              }
            }
          }

        def terminate(error: JsonRpcError): F[Unit] =
          stateRef.modify(s => (s.copy(subscribers = Map.empty), s.subscribers.values.toList)).flatMap { subs =>
            subs.traverse_ { sub =>
              sub.closed.set(true) *>
                sub.queue.tryOffer(Some(EventStreamItem.Terminated(error))).void *>
                sub.queue.tryOffer(None).void
            }
          }
    }

/** Event-sourced store for webhook subscriptions and per-`(principal, url)` endpoint verification cache. */
trait WebhookStore[F[_]]:

  /** Idempotent upsert for `events/subscribe`.
    *
    * On refresh of a live subscription:
    *   - Rotates `secret`, retaining the previous secret for `rotationGraceMs` if changed
    *   - Updates `refreshBeforeMs` and `schemaEpoch`
    *   - Reactivates `deliveryStatus.active = true` (returning the previous status in `UpsertOutcome.previousStatus`)
    *   - Keeps the live watermark cursor if already present unless `replaceCursor = true`
    */
  def upsert(
      key: SubscriptionKey,
      secret: WebhookSecret,
      refreshBeforeMs: Option[Long],
      cursor: Option[String],
      schemaEpoch: String = "",
      rotationGraceMs: Long = 60000L,
      replaceCursor: Boolean = false
  ): F[UpsertOutcome]

  def remove(key: SubscriptionKey): F[Option[WebhookSubscription]]
  def removeById(id: String): F[Option[WebhookSubscription]]
  def get(key: SubscriptionKey): F[Option[WebhookSubscription]]
  def getById(id: String): F[Option[WebhookSubscription]]
  def listActive: F[List[WebhookSubscription]]
  def listForPrincipal(principal: String): F[List[WebhookSubscription]]
  def advanceCursor(id: String, cursor: Option[String]): F[Unit]
  def recordDeliveryStatus(id: String, status: DeliveryStatus): F[Unit]
  def isEndpointVerified(principal: String, url: String): F[Boolean]
  def markEndpointVerified(principal: String, url: String, ttlMs: Option[Long] = None): F[Unit]
  def purgeExpired: F[List[String]]

object WebhookStore:

  /** In-memory webhook store for single-node servers and tests. */
  def inMemory[F[_]: Temporal]: F[WebhookStore[F]] =
    EventLog.inMemory[F, WebhookStoreEvent, WebhookStoreState](WebhookStoreState.empty).map(Store(_))

  /** Durable webhook store backed by an `iron-mcp-eventlog` [[WebhookJournal]] (LMAX single-writer with group commit). */
  def journaled[F[_]: Async](
      journal: WebhookJournal[F],
      maxBatch: Int = 1024
  ): Resource[F, WebhookStore[F]] =
    EventLog.journaled[F, WebhookStoreEvent, WebhookStoreState](journal, maxBatch).map(Store(_))

  private final class Store[F[_]](
      log: EventLog[F, WebhookStoreEvent, WebhookStoreState]
  )(using F: Concurrent[F], clock: Clock[F])
      extends WebhookStore[F]:

    def upsert(
        key: SubscriptionKey,
        secret: WebhookSecret,
        refreshBeforeMs: Option[Long],
        cursor: Option[String],
        schemaEpoch: String,
        rotationGraceMs: Long,
        replaceCursor: Boolean
    ): F[UpsertOutcome] =
      log
        .submit { (s, nowMs) =>
          val expired   = s.expiredSubscriptionIds(nowMs)
          val purgeEvt  = if expired.isEmpty then Nil else List(WebhookStoreEvent.ExpiredPurged(expired, nowMs))
          val idStr     = key.id: String
          val liveMatch = s.subscriptions.get(idStr).filterNot(_.isExpired(nowMs))
          val (isRefresh, prevStatus, prevSecret, effectiveCursor) = liveMatch match
            case Some(existing) =>
              val rotated =
                if existing.secret != secret && rotationGraceMs > 0L then
                  Some(PreviousSecret(existing.secret, nowMs + rotationGraceMs))
                else
                  existing.previousSecret.filter(_.graceUntilMs > nowMs)
              val nextCursor = if replaceCursor then cursor else existing.cursor.orElse(cursor)
              (true, Some(existing.deliveryStatus), rotated, nextCursor)
            case None =>
              (false, None, None, cursor)

          val subEvt = WebhookStoreEvent.Subscribed(
            key = key,
            id = key.id,
            secret = secret,
            previousSecret = prevSecret,
            refreshBeforeMs = refreshBeforeMs,
            cursor = effectiveCursor,
            schemaEpoch = schemaEpoch,
            atMs = nowMs
          )
          val events = purgeEvt :+ subEvt
          val after  = events.foldLeft(s)((acc, e) => acc(e))
          val saved  = after.subscriptions.getOrElse(
            idStr,
            WebhookSubscription(
              key = key,
              id = key.id,
              secret = secret,
              previousSecret = prevSecret,
              refreshBeforeMs = refreshBeforeMs,
              cursor = effectiveCursor,
              schemaEpoch = schemaEpoch,
              createdAtMs = nowMs,
              updatedAtMs = nowMs
            )
          )
          (events, UpsertOutcome(saved, isRefresh, prevStatus))
        }
        .map(_._2)

    def remove(key: SubscriptionKey): F[Option[WebhookSubscription]] =
      removeById(key.id)

    def removeById(id: String): F[Option[WebhookSubscription]] =
      id.refineOption[Not[Empty]] match
        case None => F.pure(None)
        case Some(nonEmptyId) =>
          log
            .submit { (s, nowMs) =>
              s.subscriptions.get(id).filterNot(_.isExpired(nowMs)) match
                case Some(sub) => (List(WebhookStoreEvent.Unsubscribed(nonEmptyId, nowMs)), Some(sub))
                case None      => (Nil, None)
            }
            .map(_._2)

    def get(key: SubscriptionKey): F[Option[WebhookSubscription]] =
      getById(key.id)

    def getById(id: String): F[Option[WebhookSubscription]] =
      (log.state, clock.realTime).mapN { (s, now) =>
        s.subscriptions.get(id).filterNot(_.isExpired(now.toMillis))
      }

    def listActive: F[List[WebhookSubscription]] =
      (log.state, clock.realTime).mapN { (s, now) =>
        val nowMs = now.toMillis
        s.subscriptions.valuesIterator.filterNot(_.isExpired(nowMs)).toList
      }

    def listForPrincipal(principal: String): F[List[WebhookSubscription]] =
      listActive.map(_.filter(_.key.principal == principal))

    def advanceCursor(id: String, cursor: Option[String]): F[Unit] =
      id.refineOption[Not[Empty]].traverse_ { nonEmptyId =>
        log
          .submit { (s, nowMs) =>
            s.subscriptions.get(id).filterNot(_.isExpired(nowMs)) match
              case Some(_) => (List(WebhookStoreEvent.CursorAdvanced(nonEmptyId, cursor, nowMs)), ())
              case None    => (Nil, ())
          }
          .void
      }

    def recordDeliveryStatus(id: String, status: DeliveryStatus): F[Unit] =
      id.refineOption[Not[Empty]].traverse_ { nonEmptyId =>
        log
          .submit { (s, nowMs) =>
            s.subscriptions.get(id).filterNot(_.isExpired(nowMs)) match
              case Some(_) => (List(WebhookStoreEvent.DeliveryRecorded(nonEmptyId, status, nowMs)), ())
              case None    => (Nil, ())
          }
          .void
      }

    def isEndpointVerified(principal: String, url: String): F[Boolean] =
      (log.state, clock.realTime).mapN { (s, now) =>
        s.verifiedFor(principal, url, now.toMillis)
      }

    def markEndpointVerified(principal: String, url: String, ttlMs: Option[Long]): F[Unit] =
      log
        .submit { (_, nowMs) =>
          val expiresAt = ttlMs.filter(_ > 0L).map(nowMs + _)
          (List(WebhookStoreEvent.EndpointVerified(principal, url, nowMs, expiresAt)), ())
        }
        .void

    def purgeExpired: F[List[String]] =
      log
        .submit { (s, nowMs) =>
          val expired = s.expiredSubscriptionIds(nowMs)
          if expired.isEmpty then (Nil, Nil)
          else (List(WebhookStoreEvent.ExpiredPurged(expired, nowMs)), expired)
        }
        .map(_._2)
