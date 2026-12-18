package ironmcp
package events
package http

import cats.{Applicative, Functor}
import cats.effect.{Async, Resource, Sync}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import ironmcp.http.{McpHeaders, McpHttp}

import java.util.concurrent.atomic.AtomicReference

/** Bridge between `iron-mcp-events` (`EventType` / `EventProvider`) and `iron-mcp-http`
  * (`McpHeaders`, `McpHttp`, `McpHttpClient`) for `Mcp-Param-*` header mirroring on the
  * 4 named event methods (`events/poll`, `events/stream`, `events/subscribe`, `events/unsubscribe`).
  */
object EventsHttp:

  /** Extracts validated `"x-mcp-header"` mappings from an [[EventType]]'s `inputSchema`. */
  def extractEventParamHeaders(eventType: EventType): Either[String, Map[String, String]] =
    val obj = eventType.inputSchema.asJson.asObject.getOrElse(JsonObject.empty)
    McpHeaders.extractParamHeaders(obj)

  /** Partitions `eventTypes` into valid event types (whose `x-mcp-header` annotations satisfy
    * Streamable HTTP constraints) and rejected `(eventType, reason)` pairs.
    */
  def partitionValidEventTypes(eventTypes: List[EventType]): (List[EventType], List[(EventType, String)]) =
    eventTypes.foldRight((List.empty[EventType], List.empty[(EventType, String)])) {
      case (et, (valid, invalid)) =>
        extractEventParamHeaders(et) match
          case Right(_)     => (et :: valid, invalid)
          case Left(reason) => (valid, (et -> reason) :: invalid)
    }

  /** Builds a `(method, params) => Map[argProperty, headerSuffix]` lookup function for
    * [[McpHttp.Config.paramHeaders]] and [[ironmcp.http.McpHttpClient.transport]].
    *
    * Applies only to the 4 named event methods (`events/poll`, `events/stream`,
    * `events/subscribe`, `events/unsubscribe`) and never to `events/list`. Event types
    * whose `x-mcp-header` annotations violate transport constraints are ignored.
    */
  def paramHeaders(eventTypes: List[EventType]): (String, Option[Json]) => Map[String, String] =
    val byName: Map[String, Map[String, String]] = eventTypes.flatMap { et =>
      extractEventParamHeaders(et).toOption.filter(_.nonEmpty).map(m => (et.name: String) -> m)
    }.toMap
    (method, params) =>
      if !EventsMethod.NamedRequests.contains(method) then Map.empty
      else
        params
          .flatMap(_.hcursor.get[String]("name").toOption)
          .flatMap(byName.get)
          .getOrElse(Map.empty)

  /** Builds a `paramHeaders` lookup function from all event definitions registered in `provider`. */
  def paramHeadersForProvider[F[_]: Functor](
      provider: EventProvider[F]
  ): F[(String, Option[Json]) => Map[String, String]] =
    provider.allEvents.map(events => paramHeaders(events.map(_.definition)))

  /** Attaches event `Mcp-Param-*` header validation for `eventTypes` to an [[McpHttp.Config]],
    * preserving any existing non-event `paramHeaders` mappings on `config`.
    */
  def withEventParamHeaders(config: McpHttp.Config, eventTypes: List[EventType]): McpHttp.Config =
    val existing = config.paramHeaders
    val events   = paramHeaders(eventTypes)
    config.copy(paramHeaders = (method, params) =>
      val fromEvents = events(method, params)
      if fromEvents.nonEmpty then fromEvents else existing(method, params)
    )

  /** Attaches event `Mcp-Param-*` header validation from `provider` to an [[McpHttp.Config]]. */
  def withEventParamHeadersForProvider[F[_]: Functor](
      config: McpHttp.Config,
      provider: EventProvider[F]
  ): F[McpHttp.Config] =
    provider.allEvents.map(events => withEventParamHeaders(config, events.map(_.definition)))

  /** Effectful `Mcp-Param-*` lookup backed directly by `provider.find`, for use with
    * [[McpHttp.routes]] / [[McpHttp.routesFor]] when event definitions change at runtime
    * (e.g. [[DynamicEventSet]]).
    *
    * Queries `provider` only on the 4 named event methods (`events/poll`, `events/stream`,
    * `events/subscribe`, `events/unsubscribe`), seeing registrations, replacements, and
    * removals immediately with no background refresh lag.
    */
  def paramHeadersF[F[_]](
      provider: EventProvider[F]
  )(using F: Applicative[F]): (String, Option[Json]) => F[Map[String, String]] =
    (method, params) =>
      if !EventsMethod.NamedRequests.contains(method) then F.pure(Map.empty)
      else
        params.flatMap(_.hcursor.get[String]("name").toOption) match
          case None => F.pure(Map.empty)
          case Some(name) =>
            provider.find(name).map {
              case Some(event) => extractEventParamHeaders(event.definition).getOrElse(Map.empty)
              case None        => Map.empty
            }

  /** Builds a live synchronous `paramHeaders` lookup backed by an `AtomicReference` and kept in
    * sync with `provider.subscribeListChanged`.
    *
    * Works directly with [[McpHttp.Config.paramHeaders]], `McpAuthServer.Config`, `OtelHttp`,
    * and [[ironmcp.http.McpHttpClient.transport]] with no signature changes. Release the
    * `Resource` to stop the background refresh fiber.
    */
  def liveParamHeaders[F[_]: Async](
      provider: EventProvider[F]
  ): Resource[F, (String, Option[Json]) => Map[String, String]] =
    for
      changes <- provider.subscribeListChanged
      initial <- Resource.eval(provider.allEvents.map(events => paramHeaders(events.map(_.definition))))
      ref     <- Resource.eval(Sync[F].delay(new AtomicReference[(String, Option[Json]) => Map[String, String]](initial)))
      refresh  = provider.allEvents.flatMap(events => Sync[F].delay(ref.set(paramHeaders(events.map(_.definition)))))
      _       <-
        if provider.supportsListChanged then
          changes.evalMap(_ => refresh.attempt.void).compile.drain.background.void
        else Resource.unit[F]
    yield (method, params) => ref.get()(method, params)

  /** Attaches live event `Mcp-Param-*` header validation from `provider` to an [[McpHttp.Config]],
    * preserving any existing non-event `paramHeaders` mappings on `config`.
    */
  def withLiveEventParamHeaders[F[_]: Async](
      config: McpHttp.Config,
      provider: EventProvider[F]
  ): Resource[F, McpHttp.Config] =
    val existing = config.paramHeaders
    liveParamHeaders(provider).map { live =>
      config.copy(paramHeaders = (method, params) =>
        val fromEvents = live(method, params)
        if fromEvents.nonEmpty then fromEvents else existing(method, params)
      )
    }
