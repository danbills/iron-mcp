package ironmcp
package events

import cats.{Applicative, ApplicativeThrow, Functor, MonadThrow}
import cats.data.NonEmptyList
import cats.effect.{Concurrent, Ref, Resource}
import cats.syntax.all.*
import fs2.Stream
import fs2.concurrent.SignallingRef
import io.circe.{Decoder, Encoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.McpException

import scala.collection.immutable.ListMap

/** A typed MCP event definition whose `inputSchema` and `payloadSchema` are derived at
  * compile time via [[ironmcp.schema.JsonSchemaOf]] (zero reflection).
  */
final case class McpEvent[F[_]](
    definition: EventType,
    schemaEpoch: String,
    validateArgs: JsonObject => Either[String, JsonObject],
    authorize: (Option[String], JsonObject) => F[Boolean],
    pollHandler: Option[(Option[String], JsonObject, Option[String], Option[NonNegativeLong], Option[PositiveInt]) => F[PollOutcome]],
    streamHandler: Option[(Option[String], JsonObject, Option[String], Option[NonNegativeLong]) => F[StreamStart[F]]],
    webhookSource: Option[(Option[String], JsonObject, Option[String], Option[NonNegativeLong]) => F[StreamStart[F]]]
):

  def name: NonEmptyString = definition.name

  def supports(mode: EventDeliveryMode): Boolean =
    definition.delivery.toList.contains(mode)

  /** Top-level `x-mcp-header` annotations declared on `definition.inputSchema.properties`. */
  def headerParams: Map[String, String] =
    definition.inputSchema.properties.flatMap { (prop, schema) =>
      schema.hcursor.get[String]("x-mcp-header").toOption.map(prop -> _)
    }

  /** Merges `"x-mcp-header": "<HeaderSuffix>"` onto matching top-level properties of `inputSchema`. */
  def withHeaderParams(mapping: Map[String, String]): McpEvent[F] =
    val merged = McpEvent.mergeHeaderParams(definition.inputSchema, mapping)
    val nextDef = definition.copy(inputSchema = merged)
    copy(definition = nextDef, schemaEpoch = McpEvent.defaultSchemaEpoch(nextDef.inputSchema, nextDef.payloadSchema))

  def withAuthorize(check: (Option[String], JsonObject) => F[Boolean]): McpEvent[F] =
    copy(authorize = check)

  def withSchemaEpoch(epoch: String): McpEvent[F] =
    copy(schemaEpoch = epoch)

object McpEvent:

  /** Starts building a typed event definition:
    * `McpEvent[In, Payload](name, description, delivery).build[IO](...)` or `.fromBuffer[IO](...)`.
    *
    * Uses a `Builder` class rather than two type-parameter clauses with named/default arguments.
    */
  def apply[In, Payload](
      name: NonEmptyString,
      description: NonEmptyString,
      delivery: NonEmptyList[EventDeliveryMode],
      title: Option[NonEmptyString] = None,
      headerParams: Map[String, String] = Map.empty,
      meta: Option[MetaObject] = None,
      schemaEpoch: Option[String] = None
  ): Builder[In, Payload] =
    Builder(name, description, delivery, title, headerParams, meta, schemaEpoch)

  final class Builder[In, Payload] private[McpEvent] (
      name: NonEmptyString,
      description: NonEmptyString,
      delivery: NonEmptyList[EventDeliveryMode],
      title: Option[NonEmptyString],
      headerParams: Map[String, String],
      meta: Option[MetaObject],
      schemaEpoch: Option[String]
  ):

    /** Derives the [[EventType]] wire descriptor without attaching handlers. */
    def eventType(using inSchema: JsonSchemaOf[In], payloadSchema: JsonSchemaOf[Payload]): EventType =
      val rawInput = inSchema.schema.as[ObjectSchema].getOrElse(ObjectSchema.empty)
      val input    = mergeHeaderParams(rawInput, headerParams)
      val payload  = payloadSchema.schema.asObject.getOrElse(JsonObject.empty)
      EventType(
        name = name,
        description = description,
        delivery = delivery,
        inputSchema = input,
        payloadSchema = payload,
        title = title,
        _meta = meta
      )

    /** Builds a typed [[EventOccurrence]] for this event's `Payload` type. */
    def occurrence(
        eventId: NonEmptyString,
        timestamp: Iso8601Timestamp,
        payload: Payload,
        cursor: Option[String] = None,
        occurrenceMeta: Option[MetaObject] = None
    )(using Encoder.AsObject[Payload]): EventOccurrence =
      EventOccurrence.fromPayload(eventId, name, timestamp, payload, cursor, occurrenceMeta)

    /** Builds an [[McpEvent]] with explicit typed poll, stream, and/or webhook handlers. */
    def build[F[_]](
        poll: Option[(Option[String], In, Option[String], Option[NonNegativeLong], Option[PositiveInt]) => F[PollOutcome]] = None,
        stream: Option[(Option[String], In, Option[String], Option[NonNegativeLong]) => F[StreamStart[F]]] = None,
        webhook: Option[(Option[String], In, Option[String], Option[NonNegativeLong]) => F[StreamStart[F]]] = None,
        authorize: Option[(Option[String], In) => F[Boolean]] = None
    )(using
        F: ApplicativeThrow[F],
        dec: Decoder[In],
        inSchema: JsonSchemaOf[In],
        payloadSchema: JsonSchemaOf[Payload]
    ): McpEvent[F] =
      val defn  = eventType
      val epoch = schemaEpoch.getOrElse(defaultSchemaEpoch(defn.inputSchema, defn.payloadSchema))

      def decodeIn(raw: JsonObject): Either[String, In] =
        dec.decodeJson(Json.fromJsonObject(raw)).left.map(_.message)

      def invalidParamsError(msg: String): McpException =
        val nonEmpty: NonEmptyString = if msg.isEmpty then "invalid arguments" else msg.assume[Not[Empty]]
        McpException(JsonRpcError(ErrorCode.InvalidParams, nonEmpty))

      val validate: JsonObject => Either[String, JsonObject] = raw => decodeIn(raw).as(raw)

      val authFn: (Option[String], JsonObject) => F[Boolean] = authorize match
        case None => (_, _) => F.pure(true)
        case Some(check) =>
          (principal, raw) =>
            decodeIn(raw) match
              case Right(in) => check(principal, in)
              case Left(err) => F.raiseError(invalidParamsError(err))

      val pollFn = poll.map { h =>
        (principal: Option[String], raw: JsonObject, cursor: Option[String], maxAgeMs: Option[NonNegativeLong], maxEvents: Option[PositiveInt]) =>
          decodeIn(raw) match
            case Right(in) => h(principal, in, cursor, maxAgeMs, maxEvents)
            case Left(err) => F.raiseError[PollOutcome](invalidParamsError(err))
      }

      val streamFn = stream.map { h =>
        (principal: Option[String], raw: JsonObject, cursor: Option[String], maxAgeMs: Option[NonNegativeLong]) =>
          decodeIn(raw) match
            case Right(in) => h(principal, in, cursor, maxAgeMs)
            case Left(err) => F.raiseError[StreamStart[F]](invalidParamsError(err))
      }

      val webhookFn = webhook.map { h =>
        (principal: Option[String], raw: JsonObject, cursor: Option[String], maxAgeMs: Option[NonNegativeLong]) =>
          decodeIn(raw) match
            case Right(in) => h(principal, in, cursor, maxAgeMs)
            case Left(err) => F.raiseError[StreamStart[F]](invalidParamsError(err))
      }

      McpEvent(defn, epoch, validate, authFn, pollFn, streamFn, webhookFn)

    /** Builds an [[McpEvent]] backed by a [[ReplayBuffer]] per subscription argument value `In`,
      * wiring poll, push, and webhook handlers for whichever modes `delivery` declares.
      */
    def fromBuffer[F[_]](
        bufferFor: In => F[ReplayBuffer[F]],
        defaultNextPollMs: NonNegativeLong = 1000L,
        authorize: Option[(Option[String], In) => F[Boolean]] = None
    )(using
        F: MonadThrow[F],
        dec: Decoder[In],
        inSchema: JsonSchemaOf[In],
        payloadSchema: JsonSchemaOf[Payload]
    ): McpEvent[F] =
      val modes = delivery.toList.toSet
      val poll = Option.when(modes.contains(EventDeliveryMode.Poll)) {
        (_: Option[String], in: In, cursor: Option[String], maxAgeMs: Option[NonNegativeLong], maxEvents: Option[PositiveInt]) =>
          bufferFor(in).flatMap(_.poll(cursor, maxAgeMs.map(v => v: Long), maxEvents.map(v => v: Int), defaultNextPollMs))
      }
      val stream = Option.when(modes.contains(EventDeliveryMode.Push)) {
        (_: Option[String], in: In, cursor: Option[String], maxAgeMs: Option[NonNegativeLong]) =>
          bufferFor(in).flatMap(_.subscribe(cursor, maxAgeMs.map(v => v: Long)))
      }
      val webhook = Option.when(modes.contains(EventDeliveryMode.Webhook)) {
        (_: Option[String], in: In, cursor: Option[String], maxAgeMs: Option[NonNegativeLong]) =>
          bufferFor(in).flatMap(_.subscribe(cursor, maxAgeMs.map(v => v: Long)))
      }
      build[F](poll = poll, stream = stream, webhook = webhook, authorize = authorize)

  private[events] def mergeHeaderParams(schema: ObjectSchema, mapping: Map[String, String]): ObjectSchema =
    if mapping.isEmpty then schema
    else
      val unknown = mapping.keySet.diff(schema.properties.keySet)
      require(unknown.isEmpty, s"x-mcp-header references unknown inputSchema properties: ${unknown.toList.sorted.mkString(", ")}")
      val updated = ListMap.from(
        schema.properties.toList.map { (k, v) =>
          mapping.get(k) match
            case Some(headerName) => k -> v.mapObject(_.add("x-mcp-header", Json.fromString(headerName)))
            case None             => k -> v
        }
      )
      schema.copy(properties = updated)

  private[events] def defaultSchemaEpoch(input: ObjectSchema, payload: JsonObject): String =
    val combined = s"${CanonicalJson.render(input.asJson)}:${CanonicalJson.render(payload)}"
    CanonicalJson.sha256Hex(combined).take(16)

/** Registry of event types exposed by an MCP server. */
trait EventProvider[F[_]]:
  def list(cursor: Option[Cursor]): F[ListEventsResult]
  def find(name: String): F[Option[McpEvent[F]]]
  def allEvents: F[List[McpEvent[F]]]
  def supportsListChanged: Boolean = false
  def listChanged: Stream[F, Unit] = Stream.empty
  def subscribeListChanged: Resource[F, Stream[F, Unit]] = Resource.pure(listChanged)
  protected[events] def pageSizeHint: Int = 50

  /** Returns a filtered view exposing only event types matching `predicate` across
    * `list`, `find`, and `allEvents` (re-paginating after filtering so hidden event
    * names are never leaked in `nextCursor`).
    */
  def filter(predicate: EventType => Boolean)(using Functor[F]): EventProvider[F] =
    EventProvider.filter(this)(predicate)

object EventProvider:
  private final class Filtered[F[_]](
      underlying: EventProvider[F],
      predicate: EventType => Boolean
  )(using F: Functor[F])
      extends EventProvider[F]:

    override def supportsListChanged: Boolean = underlying.supportsListChanged

    override def listChanged: Stream[F, Unit] = underlying.listChanged

    override def subscribeListChanged: Resource[F, Stream[F, Unit]] = underlying.subscribeListChanged

    override protected[events] def pageSizeHint: Int = underlying.pageSizeHint

    def list(cursor: Option[Cursor]): F[ListEventsResult] =
      allEvents.map(EventSet.paginate(_, cursor, pageSizeHint))

    def find(name: String): F[Option[McpEvent[F]]] =
      underlying.find(name).map(_.filter(e => predicate(e.definition)))

    def allEvents: F[List[McpEvent[F]]] =
      underlying.allEvents.map(_.filter(e => predicate(e.definition)))

  /** Returns a view of `provider` exposing only event types matching `predicate`. */
  def filter[F[_]: Functor](provider: EventProvider[F])(predicate: EventType => Boolean): EventProvider[F] =
    new Filtered[F](provider, predicate)

/** Immutable [[EventProvider]] over a fixed list of event definitions with optional pagination.
  * Duplicate event names are deduplicated keeping the last definition.
  */
final class EventSet[F[_]](
    rawEvents: List[McpEvent[F]],
    val pageSize: Int = 50
)(using F: Applicative[F])
    extends EventProvider[F]:

  val events: List[McpEvent[F]] = EventSet.deduplicate(rawEvents)

  override protected[events] def pageSizeHint: Int = pageSize

  private val byName: Map[String, McpEvent[F]] =
    events.map(e => (e.name: String) -> e).toMap

  def list(cursor: Option[Cursor]): F[ListEventsResult] =
    F.pure(EventSet.paginate(events, cursor, pageSize))

  def find(name: String): F[Option[McpEvent[F]]] =
    F.pure(byName.get(name))

  def allEvents: F[List[McpEvent[F]]] =
    F.pure(events)

/** Mutable [[EventProvider]] emitting `listChanged`. Changes a subscriber has not
  * read yet reach it as one notification, so a slow subscriber never delays a change.
  */
final class DynamicEventSet[F[_]] private[events] (
    ref: Ref[F, List[McpEvent[F]]],
    changes: SignallingRef[F, Long],
    val pageSize: Int
)(using F: Concurrent[F])
    extends EventProvider[F]:

  override val supportsListChanged: Boolean = true

  override def listChanged: Stream[F, Unit] =
    Stream.resource(subscribeListChanged).flatten

  override protected[events] def pageSizeHint: Int = pageSize

  /** Subscribes to list-change notifications, guaranteeing registration before the resource yields. */
  override def subscribeListChanged: Resource[F, Stream[F, Unit]] =
    changes.getAndDiscreteUpdates.map(_._2.void)

  def list(cursor: Option[Cursor]): F[ListEventsResult] =
    ref.get.map(EventSet.paginate(_, cursor, pageSize))

  def find(name: String): F[Option[McpEvent[F]]] =
    ref.get.map(_.find(e => (e.name: String) == name))

  def allEvents: F[List[McpEvent[F]]] =
    ref.get

  /** Registers a new event type or replaces an existing one with the same name, notifying subscribers. */
  def register(event: McpEvent[F]): F[Unit] =
    ref.update { current =>
      val idx = current.indexWhere(e => (e.name: String) == (event.name: String))
      if idx >= 0 then current.updated(idx, event) else current :+ event
    } *> changes.update(_ + 1)

  /** Removes an event type by name, notifying subscribers if it existed. */
  def remove(name: String): F[Boolean] =
    ref
      .modify { current =>
        val filtered = current.filterNot(e => (e.name: String) == name)
        (filtered, filtered.size < current.size)
      }
      .flatTap(removed => changes.update(_ + 1).whenA(removed))

  /** Atomically replaces the entire catalog and notifies subscribers. */
  def replaceAll(events: List[McpEvent[F]]): F[Unit] =
    ref.set(EventSet.deduplicate(events)) *> changes.update(_ + 1)

object EventSet:

  def of[F[_]: Applicative](events: McpEvent[F]*): EventSet[F] =
    new EventSet[F](events.toList)

  def dynamic[F[_]: Concurrent](initial: List[McpEvent[F]] = Nil, pageSize: Int = 50): F[DynamicEventSet[F]] =
    (Ref.of[F, List[McpEvent[F]]](deduplicate(initial)), SignallingRef.of[F, Long](0L)).mapN((ref, changes) =>
      new DynamicEventSet[F](ref, changes, pageSize)
    )

  /** Deduplicates event definitions by name, keeping the last definition for each name
    * while preserving first-appearance order (matching [[DynamicEventSet.register]]).
    */
  private[events] def deduplicate[F[_]](events: List[McpEvent[F]]): List[McpEvent[F]] =
    val lastByName = events.map(e => (e.name: String) -> e).toMap
    val seen       = scala.collection.mutable.HashSet.empty[String]
    val out        = List.newBuilder[McpEvent[F]]
    events.foreach { e =>
      val k = e.name: String
      if seen.add(k) then lastByName.get(k).foreach(out += _)
    }
    out.result()

  private[events] def paginate[F[_]](events: List[McpEvent[F]], cursor: Option[Cursor], pageSize: Int): ListEventsResult =
    val size = math.max(1, pageSize)
    val start = cursor match
      case None => 0
      case Some(c) =>
        val idx = events.indexWhere(e => (e.name: String) == (c: String))
        if idx >= 0 then idx + 1 else events.size
    val page = events.slice(start, start + size)
    val next = Option.when(start + page.size < events.size)(page.last.name)
    ListEventsResult(events = page.map(_.definition), nextCursor = next)
