package ironmcp
package events

import io.circe.*
import io.circe.derivation.{ConfiguredDecoder, ConfiguredEncoder}
import io.github.iltotore.iron.circe.given
import ironmcp.eventlog.{EventJournal, Evolve, JournalFailed}
import ironmcp.protocol.*

/** One item delivered by an event stream (`events/stream` or webhook source). */
enum EventStreamItem:
  case Event(occurrence: EventOccurrence)
  case Gap(cursor: Option[String])
  case Error(error: JsonRpcError)
  case Terminated(error: JsonRpcError)

/** Result of a single poll operation against an event source. */
final case class PollOutcome(
    events: List[EventOccurrence],
    cursor: Option[String],
    truncated: Boolean,
    hasMore: Boolean,
    nextPollMs: NonNegativeLong
)

/** One buffered event occurrence with its monotonic sequence number and ingest timestamp. */
final case class BufferedEvent(
    seq: Long,
    storedAtMs: Long,
    occurrence: EventOccurrence
)

/** Pure bounded replay buffer state with monotonic numeric cursors (`"0"`, `"1"`, ...).
  *
  * `floorSeq` is the highest sequence number that has been pruned from the front of `entries`
  * (so any cursor `< floorSeq` experienced a gap, while `cursor == floorSeq` is still contiguous
  * with `entries.head` whose `seq == floorSeq + 1`).
  */
final case class ReplayState(
    nextSeq: Long,
    floorSeq: Long,
    entries: Vector[BufferedEvent]
):
  def headSeq: Long = nextSeq - 1L

  def headCursor: String = headSeq.toString

  def prune(nowMs: Long, maxRetentionMs: Option[Long]): ReplayState =
    maxRetentionMs match
      case None => this
      case Some(ttlMs) =>
        val cutoff             = nowMs - ttlMs
        val (dropped, kept)    = entries.span(_.storedAtMs < cutoff)
        val updatedFloor: Long = dropped.lastOption.fold(floorSeq)(e => math.max(floorSeq, e.seq))
        copy(floorSeq = updatedFloor, entries = kept)

  def append(
      occurrence: EventOccurrence,
      nowMs: Long,
      maxRetained: Int,
      maxRetentionMs: Option[Long]
  ): (ReplayState, BufferedEvent) =
    val pruned    = prune(nowMs, maxRetentionMs)
    val seq       = pruned.nextSeq
    val stamped   = occurrence.copy(cursor = Some(seq.toString))
    val entry     = BufferedEvent(seq, nowMs, stamped)
    val combined  = pruned.entries :+ entry
    val limit     = math.max(1, maxRetained)
    val overflow  = combined.size - limit
    val (dropped, kept) =
      if overflow > 0 then combined.splitAt(overflow)
      else (Vector.empty[BufferedEvent], combined)
    val updatedFloor = dropped.lastOption.fold(pruned.floorSeq)(e => math.max(pruned.floorSeq, e.seq))
    (ReplayState(seq + 1L, updatedFloor, kept), entry)

  /** Computes the replayable slice starting after `cursor`, applying `maxAgeMs` and `maxRetentionMs`.
    *
    * Returns `(eventsToReplay, startPositionCursor, truncated)`.
    *   - `cursor = None` bootstraps from now (`events = empty`, `startPositionCursor = headCursor`, `truncated = false`).
    *   - `cursor = Some(c)` replays events strictly after `c`; if `c` is invalid, older than `floorSeq`,
    *     or `maxAgeMs` skips events after `c`, sets `truncated = true`.
    */
  def replayFrom(
      cursor: Option[String],
      maxAgeMs: Option[Long],
      nowMs: Long,
      maxRetentionMs: Option[Long]
  ): (Vector[BufferedEvent], String, Boolean) =
    val pruned = prune(nowMs, maxRetentionMs)
    cursor match
      case None =>
        (Vector.empty, pruned.headCursor, false)
      case Some(raw) =>
        val (afterCursor, gapFromCursor) = raw.toLongOption match
          case Some(reqSeq) if reqSeq >= pruned.floorSeq && reqSeq <= pruned.headSeq =>
            (pruned.entries.filter(_.seq > reqSeq), false)
          case Some(reqSeq) if reqSeq > pruned.headSeq =>
            (Vector.empty[BufferedEvent], true)
          case _ =>
            (pruned.entries, true)

        val (filtered, gapFromAge) = maxAgeMs match
          case None => (afterCursor, false)
          case Some(ageMs) =>
            val cutoff = nowMs - ageMs
            val kept   = afterCursor.dropWhile(_.storedAtMs < cutoff)
            (kept, kept.size < afterCursor.size)

        val truncated   = gapFromCursor || gapFromAge
        val startCursor = filtered.headOption.map(e => (e.seq - 1L).toString).getOrElse(pruned.headCursor)
        (filtered, startCursor, truncated)

object ReplayState:
  val empty: ReplayState = ReplayState(nextSeq = 1L, floorSeq = 0L, entries = Vector.empty)

/** Previous webhook secret retained during a secret-rotation dual-signing grace window. */
final case class PreviousSecret(secret: WebhookSecret, graceUntilMs: Long) derives WireCodec

/** Persistent state of one webhook subscription. */
final case class WebhookSubscription(
    key: SubscriptionKey,
    id: NonEmptyString,
    secret: WebhookSecret,
    previousSecret: Option[PreviousSecret] = None,
    refreshBeforeMs: Option[Long] = None,
    cursor: Option[String] = None,
    schemaEpoch: String = "",
    deliveryStatus: DeliveryStatus = DeliveryStatus(active = true, lastError = None),
    createdAtMs: Long,
    updatedAtMs: Long
) derives WireCodec:

  def isExpired(nowMs: Long): Boolean =
    refreshBeforeMs.exists(_ <= nowMs)

  /** Current secret plus any previous secret whose rotation grace window is still open. */
  def activeSecrets(nowMs: Long): List[WebhookSecret] =
    secret :: previousSecret.filter(_.graceUntilMs > nowMs).map(_.secret).toList

  def refreshBeforeTimestamp: Option[Iso8601Timestamp] =
    refreshBeforeMs.map(Iso8601Timestamp.fromEpochMillis)

  def toSubscribeResult(truncated: Boolean, statusOnRefresh: Option[DeliveryStatus] = None): SubscribeEventsResult =
    SubscribeEventsResult(
      id = id,
      refreshBefore = refreshBeforeTimestamp,
      cursor = cursor,
      truncated = truncated,
      deliveryStatus = statusOnRefresh
    )

/** Cached per-`(principal, url)` endpoint verification record. */
final case class VerifiedEndpoint(
    principal: String,
    url: String,
    verifiedAtMs: Long,
    expiresAtMs: Option[Long] = None
) derives WireCodec:
  def isExpired(nowMs: Long): Boolean = expiresAtMs.exists(_ <= nowMs)

/** Result of an idempotent upsert on `events/subscribe`. */
final case class UpsertOutcome(
    subscription: WebhookSubscription,
    isRefresh: Boolean,
    previousStatus: Option[DeliveryStatus]
)

/** Domain events persisted by [[WebhookStore]] via `iron-mcp-eventlog`. */
enum WebhookStoreEvent:
  case Subscribed(
      key: SubscriptionKey,
      id: NonEmptyString,
      secret: WebhookSecret,
      previousSecret: Option[PreviousSecret],
      refreshBeforeMs: Option[Long],
      cursor: Option[String],
      schemaEpoch: String,
      atMs: Long
  )
  case Unsubscribed(id: NonEmptyString, atMs: Long)
  case CursorAdvanced(id: NonEmptyString, cursor: Option[String], atMs: Long)
  case DeliveryRecorded(id: NonEmptyString, status: DeliveryStatus, atMs: Long)
  case EndpointVerified(principal: String, url: String, verifiedAtMs: Long, expiresAtMs: Option[Long])
  case ExpiredPurged(ids: List[String], atMs: Long)

object WebhookStoreEvent:
  given Codec.AsObject[WebhookStoreEvent] = Codec.AsObject.from(
    ConfiguredDecoder.derived[WebhookStoreEvent](using WireCodec.defaultConfiguration),
    ConfiguredEncoder.derived[WebhookStoreEvent](using WireCodec.defaultConfiguration)
  )

/** Immutable event-sourced state of all webhook subscriptions and endpoint verifications. */
final case class WebhookStoreState(
    subscriptions: Map[String, WebhookSubscription] = Map.empty,
    verifiedEndpoints: Map[String, VerifiedEndpoint] = Map.empty
) derives WireCodec:

  def apply(event: WebhookStoreEvent): WebhookStoreState = event match
    case WebhookStoreEvent.Subscribed(key, id, secret, prevSecret, refreshBeforeMs, cursor, schemaEpoch, atMs) =>
      val idStr = id: String
      val updated = subscriptions.get(idStr) match
        case Some(existing) =>
          existing.copy(
            secret = secret,
            previousSecret = prevSecret,
            refreshBeforeMs = refreshBeforeMs,
            cursor = cursor,
            schemaEpoch = schemaEpoch,
            deliveryStatus = existing.deliveryStatus.copy(active = true),
            updatedAtMs = atMs
          )
        case None =>
          WebhookSubscription(
            key = key,
            id = id,
            secret = secret,
            previousSecret = prevSecret,
            refreshBeforeMs = refreshBeforeMs,
            cursor = cursor,
            schemaEpoch = schemaEpoch,
            deliveryStatus = DeliveryStatus(active = true, lastError = None),
            createdAtMs = atMs,
            updatedAtMs = atMs
          )
      copy(subscriptions = subscriptions.updated(idStr, updated))

    case WebhookStoreEvent.Unsubscribed(id, _) =>
      copy(subscriptions = subscriptions - (id: String))

    case WebhookStoreEvent.CursorAdvanced(id, cursor, atMs) =>
      val idStr = id: String
      subscriptions.get(idStr).fold(this) { sub =>
        copy(subscriptions = subscriptions.updated(idStr, sub.copy(cursor = cursor, updatedAtMs = atMs)))
      }

    case WebhookStoreEvent.DeliveryRecorded(id, status, atMs) =>
      val idStr = id: String
      subscriptions.get(idStr).fold(this) { sub =>
        copy(subscriptions = subscriptions.updated(idStr, sub.copy(deliveryStatus = status, updatedAtMs = atMs)))
      }

    case WebhookStoreEvent.EndpointVerified(principal, url, verifiedAtMs, expiresAtMs) =>
      val cacheKey = WebhookStoreState.endpointCacheKey(principal, url)
      copy(
        verifiedEndpoints = verifiedEndpoints.updated(
          cacheKey,
          VerifiedEndpoint(principal, url, verifiedAtMs, expiresAtMs)
        )
      )

    case WebhookStoreEvent.ExpiredPurged(ids, _) =>
      copy(subscriptions = subscriptions -- ids)

  def expiredSubscriptionIds(nowMs: Long): List[String] =
    subscriptions.valuesIterator.filter(_.isExpired(nowMs)).map(s => s.id: String).toList

  def verifiedFor(principal: String, url: String, nowMs: Long): Boolean =
    verifiedEndpoints.get(WebhookStoreState.endpointCacheKey(principal, url)).exists(!_.isExpired(nowMs))

object WebhookStoreState:
  val empty: WebhookStoreState = WebhookStoreState()

  /** Length-prefixed injective cache key for `(principal, url)` so arbitrary delimiters (including `\u0000`) cannot collide. */
  def endpointCacheKey(principal: String, url: String): String =
    s"${principal.length}:$principal:${url.length}:$url"

  given Evolve[WebhookStoreState, WebhookStoreEvent] with
    def initial: WebhookStoreState                                          = empty
    def apply(state: WebhookStoreState, event: WebhookStoreEvent): WebhookStoreState = state(event)

/** Durable journal for webhook subscriptions and endpoint verifications. */
type WebhookJournal[F[_]] = EventJournal[F, WebhookStoreEvent, WebhookStoreState]

/** Raised when the underlying webhook journal fails and stops taking writes. */
type WebhookJournalFailed = JournalFailed
val WebhookJournalFailed: JournalFailed.type = JournalFailed
