package ironmcp
package events
package http

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref, Resource}
import cats.effect.std.{Queue, SecureRandom}
import cats.syntax.all.*
import fs2.Stream
import io.circe.{Codec, Json, JsonObject, parser}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.client.McpClientError
import ironmcp.http.{McpHeaders, McpHttp, McpHttpClient}
import ironmcp.protocol.{Method as McpMethod, Uri as _, *}
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{McpServer, ServerHandler}
import ironmcp.transport.{Stdio, Wire}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.typelevel.ci.CIString

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class EventsEndToEndSuite extends CatsEffectSuite:

  private final case class OrderFilter(
      region: String :| Not[Empty],
      priority: Option[Int] = None,
      urgent: Option[Boolean] = None
  ) derives Codec.AsObject,
        JsonSchemaOf

  private final case class EmptyFilter()
      derives Codec.AsObject,
        JsonSchemaOf

  private final case class OrderPayload(orderId: String, amount: Int)
      derives Codec.AsObject,
        JsonSchemaOf

  private final case class AuditPayload(action: String)
      derives Codec.AsObject,
        JsonSchemaOf

  private val endpoint: Uri                = uri"http://localhost/mcp"
  private val serverInfo: Implementation   = Implementation("iron-mcp-e2e-server", "1.0.0")
  private val sampleTs: Iso8601Timestamp   = "2026-12-18T12:00:00Z"
  private val hookUrl: WebhookUrl          = "https://receiver.example.com/webhooks/mcp"
  private val baseMcp: McpServer[IO]       = McpServer[IO](serverInfo)

  private val secret1: WebhookSecret =
    WebhookSecret.fromBytes(Array.tabulate[Byte](32)(i => (i + 1).toByte)).fold(fail(_), identity)

  private val secret2: WebhookSecret =
    WebhookSecret.fromBytes(Array.tabulate[Byte](32)(i => (i + 65).toByte)).fold(fail(_), identity)

  /** Non-draining in-memory http4s Client over an HttpApp so infinite SSE streams
    * cancel immediately on consumer abort without blocking on HTTP/1.1 body drain.
    */
  private def streamingClient(app: HttpApp[IO]): Client[IO] =
    Client[IO] { req =>
      val withHost =
        if req.headers.get(CIString("Host")).isDefined then req
        else req.uri.host.fold(req)(h => req.putHeaders(Header.Raw(CIString("Host"), h.value)))
      Resource.eval(app.run(withHost))
    }

  private def httpEventsClient(
      app: HttpApp[IO],
      headers: IO[Headers] = IO.pure(Headers.empty),
      paramHeaders: (String, Option[Json]) => Map[String, String] = (_, _) => Map.empty,
      onNotification: Option[JsonRpcMessage.Notification => IO[Unit]] = None,
      sendCancelNotification: Boolean = false
  ): IO[EventsClient[IO]] =
    val client = streamingClient(app)
    EventsClient.withTransport[IO](
      makeTransport = router => McpHttpClient.transport[IO](client, endpoint, headers, router, paramHeaders),
      onNotification = onNotification,
      sendCancelNotification = sendCancelNotification
    )

  private def stdioEventsClient(
      server: ServerHandler[IO],
      onWireSent: String => IO[Unit]
  ): Resource[IO, EventsClient[IO]] =
    for
      clientToServer <- Resource.eval(Queue.unbounded[IO, Option[String]])
      _              <- Resource.onFinalize(clientToServer.offer(None))
      serverOut       = Stream.fromQueueNoneTerminated(clientToServer).through(Stdio.pipe(server))
      sendLine        = (line: String) => onWireSent(line) *> clientToServer.offer(Some(line))
      client         <- EventsClient.lines[IO](serverOut, sendLine)
    yield client

  private def orderOccurrence(n: Int, cursor: Option[String] = None): EventOccurrence =
    EventOccurrence.fromPayload(
      eventId = s"evt-$n".assume[Not[Empty]],
      name = "order.created",
      timestamp = sampleTs,
      payload = OrderPayload(s"ord-$n", n * 10),
      cursor = cursor
    )

  private def awaitCondition(check: IO[Boolean], timeout: FiniteDuration = 3.seconds): IO[Unit] =
    def loop(deadline: FiniteDuration): IO[Unit] =
      check.flatMap {
        case true => IO.unit
        case false =>
          IO.monotonic.flatMap { now =>
            if now >= deadline then IO.raiseError(new AssertionError(s"condition not met within $timeout"))
            else IO.sleep(10.millis) *> loop(deadline)
          }
      }
    IO.monotonic.flatMap(now => loop(now + timeout))

  private def withTempDir[A](f: Path => IO[A]): IO[A] =
    IO.blocking(Files.createTempDirectory("iron-mcp-events-e2e-")).bracket(f) { dir =>
      IO.blocking {
        val walk = Files.walk(dir)
        try walk.iterator.asScala.toList.sortBy(_.toString.length).reverse.foreach { p =>
          val _ = Files.deleteIfExists(p)
        }
        finally walk.close()
      }
    }

  private def bearerHeaders(principal: String): IO[Headers] =
    IO.pure(Headers(Header.Raw(CIString("Authorization"), s"Bearer $principal")))

  private def principalFromRequest(req: Request[IO]): Option[String] =
    req.headers
      .get(CIString("Authorization"))
      .map(_.head.value.trim)
      .filter(_.startsWith("Bearer "))
      .map(_.stripPrefix("Bearer ").trim)
      .filter(_.nonEmpty)

  // ---------------------------------------------------------------------------
  // Scenario 1: Discovery & list_changed over HTTP & in-process
  // ---------------------------------------------------------------------------

  test("Scenario 1: discovery, typed schemas with x-mcp-header, and subscriptions/listen list_changed over HTTP and in-process"):
    val orderEvent = McpEvent[OrderFilter, OrderPayload](
      name = "order.created",
      description = "Emitted when an order is created",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push, EventDeliveryMode.Webhook),
      title = Some("Order Created"),
      headerParams = Map("region" -> "Region", "priority" -> "Priority", "urgent" -> "Urgent")
    ).build[IO]()

    val alertEvent = McpEvent[EmptyFilter, AuditPayload](
      name = "system.alert",
      description = "System alert notification",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll)
    ).build[IO]()

    val dynamicEvent = McpEvent[EmptyFilter, AuditPayload](
      name = "audit.logged",
      description = "Dynamically registered audit event",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push)
    ).build[IO]()

    val secondDynamicEvent = McpEvent[EmptyFilter, AuditPayload](
      name = "audit.archived",
      description = "Second dynamically registered event",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll)
    ).build[IO]()

    for
      // pageSize = 1 exercises real pagination in listAllEvents
      dynSet <- EventSet.dynamic[IO](List(orderEvent, alertEvent), pageSize = 1)
      server <- EventsServer.create[IO](baseMcp, dynSet)
      app     = McpHttp.routes(server).orNotFound

      // Track notifications arriving over HTTP SSE
      httpNotifs    <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      httpAcked     <- Deferred[IO, SubscriptionsAcknowledgedParams]
      httpListChg   <- Deferred[IO, JsonRpcMessage.Notification]
      onHttpNotif: (JsonRpcMessage.Notification => IO[Unit]) = n =>
        httpNotifs.update(_ :+ n) *> ((n.method: String) match
          case m if m == McpMethod.SubscriptionsAcknowledged.wire =>
            n.params
              .flatMap(_.as[SubscriptionsAcknowledgedParams].toOption)
              .traverse_(httpAcked.complete(_).void)
          case m if m == (EventsMethod.ListChanged: String) =>
            httpListChg.complete(n).void
          case _ => IO.unit
        )

      httpClient <- httpEventsClient(app, onNotification = Some(onHttpNotif))

      // 1a. Discover & listAllEvents over Streamable HTTP
      discovered <- httpClient.discover
      _           = assert(httpClient.supportsEvents(discovered.capabilities))
      _           = assert(httpClient.supportsListChanged(discovered.capabilities))
      listed     <- httpClient.listAllEvents()
      _           = assertEquals(listed.map(_.name: String), List("order.created", "system.alert"))
      orderDef    = listed.find(e => (e.name: String) == "order.created").getOrElse(fail("missing order.created"))
      _           = assertEquals(
                      EventsClient.validateEventTypeHeaders(orderDef),
                      Right(Map("region" -> "Region", "priority" -> "Priority", "urgent" -> "Urgent"))
                    )
      _           = assertEquals(orderDef.title.map(t => t: String), Some("Order Created"))
      _           = assert(orderDef.payloadSchema.contains("properties"))

      // 1b. subscriptions/listen with eventsListChanged=true over HTTP SSE
      listenParams = JsonObject("notifications" -> SubscriptionFilter(eventsListChanged = Some(true)).asJson)
      httpListenFiber <- httpClient
                           .request[SubscriptionsListenResult](McpMethod.SubscriptionsListen.wire, listenParams)
                           .start
      ackHttp <- httpAcked.get.timeout(3.seconds)
      _        = assertEquals(ackHttp.notifications.eventsListChanged, Some(true))
      _        = assert(ackHttp._meta.flatMap(_.subscriptionId).isDefined)

      _       <- dynSet.register(dynamicEvent)
      chgHttp <- httpListChg.get.timeout(3.seconds)
      _        = assertEquals(chgHttp.method: String, EventsMethod.ListChanged: String)
      _       <- httpListenFiber.cancel

      afterRegister <- httpClient.listAllEvents()
      _              = assertEquals(afterRegister.map(_.name: String), List("order.created", "system.alert", "audit.logged"))

      // 1c. Same discovery & list_changed verification over in-process transport
      inProcAcked   <- Deferred[IO, SubscriptionsAcknowledgedParams]
      inProcListChg <- Deferred[IO, JsonRpcMessage.Notification]
      onInProcNotif: (JsonRpcMessage.Notification => IO[Unit]) = n =>
        (n.method: String) match
          case m if m == McpMethod.SubscriptionsAcknowledged.wire =>
            n.params
              .flatMap(_.as[SubscriptionsAcknowledgedParams].toOption)
              .traverse_(inProcAcked.complete(_).void)
          case m if m == (EventsMethod.ListChanged: String) =>
            inProcListChg.complete(n).void
          case _ => IO.unit
      inProcClient <- EventsClient.inProcess[IO](server, onNotification = Some(onInProcNotif))
      inProcDisc   <- inProcClient.discover
      _             = assert(inProcClient.supportsEvents(inProcDisc.capabilities))
      _             = assert(inProcClient.supportsListChanged(inProcDisc.capabilities))
      inProcFiber  <- inProcClient
                        .request[SubscriptionsListenResult](McpMethod.SubscriptionsListen.wire, listenParams)
                        .start
      ackInProc    <- inProcAcked.get.timeout(3.seconds)
      _             = assertEquals(ackInProc.notifications.eventsListChanged, Some(true))
      _            <- dynSet.register(secondDynamicEvent)
      chgInProc    <- inProcListChg.get.timeout(3.seconds)
      _             = assertEquals(chgInProc.method: String, EventsMethod.ListChanged: String)
      _            <- inProcFiber.cancel
      inProcListed <- inProcClient.listAllEvents()
    yield assertEquals(
      inProcListed.map(_.name: String),
      List("order.created", "system.alert", "audit.logged", "audit.archived")
    )

  // ---------------------------------------------------------------------------
  // Scenario 2: Poll over Streamable HTTP with Mcp-Name & Mcp-Param-*
  // ---------------------------------------------------------------------------

  test("Scenario 2: poll and pollStream over HTTP enforce Mcp-Name/Mcp-Param-*, hasMore immediate re-poll, maxAgeMs truncation, and cursor omission"):
    for
      buffer <- ReplayBuffer.inMemory[IO](maxRetained = 64)
      orderEvent = McpEvent[OrderFilter, OrderPayload](
                     name = "order.created",
                     description = "Order created events",
                     delivery = NonEmptyList.of(EventDeliveryMode.Poll),
                     headerParams = Map("region" -> "Region", "priority" -> "Priority", "urgent" -> "Urgent")
                   ).fromBuffer[IO](
                     bufferFor = _ => IO.pure(buffer),
                     defaultNextPollMs = 10000L // large delay proves hasMore ignores nextPollMs
                   )
      provider     = EventSet.of[IO](orderEvent)
      server      <- EventsServer.create[IO](baseMcp, provider)
      httpConfig  <- EventsHttp.withEventParamHeadersForProvider(McpHttp.Config(), provider)
      clientParams <- EventsHttp.paramHeadersForProvider(provider)

      capturedReqs <- Ref.of[IO, List[Headers]](Nil)
      capturedRaw  <- Ref.of[IO, List[Json]](Nil)
      baseApp       = McpHttp.routes(server, httpConfig).orNotFound
      recordingApp = HttpApp[IO] { req =>
                       capturedReqs.update(_ :+ req.headers) *>
                         baseApp.run(req).flatMap { resp =>
                           resp.body.compile.to(Array).flatMap { bytes =>
                             val parsed = parser.parse(new String(bytes, UTF_8)).toOption
                             parsed.traverse_(j => capturedRaw.update(_ :+ j)).as(resp.withEntity(bytes))
                           }
                         }
                     }

      client <- httpEventsClient(recordingApp, paramHeaders = clientParams)
      args    = OrderFilter("東京", priority = Some(3), urgent = Some(true)).asJsonObject

      // Publish 5 events into ReplayBuffer
      _ <- (1 to 5).toList.traverse_(i => buffer.publish(orderOccurrence(i)))

      // 2a. Single poll: verifies Mcp-Name, Mcp-Param-* (including base64 non-ASCII), and cursor omission
      pollRes <- client.poll("order.created", arguments = Some(args), cursor = Some("0"), maxEvents = Some(2))
      _        = assertEquals(pollRes.events.map(_.eventId: String), List("evt-1", "evt-2"))
      _        = assert(pollRes.events.forall(_.cursor.isEmpty), "poll items must omit per-event cursor")
      _        = assertEquals(pollRes.cursor, Some("2"))
      _        = assertEquals(pollRes.hasMore, true)
      _        = assertEquals(pollRes.truncated, false)

      seenHeaders <- capturedReqs.get
      firstHdrs    = seenHeaders.headOption.getOrElse(fail("missing recorded poll request headers"))
      _            = assertEquals(firstHdrs.get(McpHeaders.Method).map(_.head.value), Some("events/poll"))
      _            = assertEquals(firstHdrs.get(McpHeaders.Name).map(_.head.value), Some("order.created"))
      _            = assertEquals(firstHdrs.get(McpHeaders.paramHeader("Region")).map(_.head.value), Some(McpHeaders.encode("東京")))
      _            = assertEquals(firstHdrs.get(McpHeaders.paramHeader("Priority")).map(_.head.value), Some("3"))
      _            = assertEquals(firstHdrs.get(McpHeaders.paramHeader("Urgent")).map(_.head.value), Some("true"))

      // Confirm raw wire JSON omits "cursor" field on each occurrence inside result.events
      rawResponses <- capturedRaw.get
      firstRaw      = rawResponses.headOption.getOrElse(fail("missing raw poll JSON"))
      rawItems      = firstRaw.hcursor.downField("result").downField("events").as[List[JsonObject]].fold(fail("bad events json", _), identity)
      _             = assertEquals(rawItems.size, 2)
      _             = assert(rawItems.forall(obj => !obj.contains("cursor")), s"raw poll items must omit cursor: $rawItems")

      // 2b. Mismatched Mcp-Param-* and Mcp-Name -> HTTP 400 + JSON-RPC -32020
      pollBodyJson = Json.obj(
                       "jsonrpc" -> Json.fromString("2.0"),
                       "id"      -> Json.fromInt(99),
                       "method"  -> Json.fromString("events/poll"),
                       "params" -> Json.obj(
                         "name"      -> Json.fromString("order.created"),
                         "arguments" -> Json.fromJsonObject(args),
                         "_meta" -> Json.obj(
                           ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
                           ReservedMeta.ClientCapabilities -> Json.obj()
                         )
                       )
                     )
      badParamReq = Request[IO](Method.POST, uri"/mcp")
                      .withEntity(pollBodyJson.noSpaces)
                      .withContentType(`Content-Type`(MediaType.application.json))
                      .putHeaders(
                        Header.Raw(CIString("Host"), "localhost"),
                        Header.Raw(McpHeaders.ProtocolVersion, LatestProtocolVersion),
                        Header.Raw(McpHeaders.Method, "events/poll"),
                        Header.Raw(McpHeaders.Name, "order.created"),
                        Header.Raw(McpHeaders.paramHeader("Region"), "wrong-region"),
                        Header.Raw(McpHeaders.paramHeader("Priority"), "3"),
                        Header.Raw(McpHeaders.paramHeader("Urgent"), "true")
                      )
      badParamResp <- baseApp.run(badParamReq)
      badParamText <- badParamResp.as[String]
      badParamErr   = parser.parse(badParamText).fold(fail("bad json", _), identity).hcursor.downField("error").get[Int]("code").toOption
      _             = assertEquals(badParamResp.status, Status.BadRequest)
      _             = assertEquals(badParamErr, Some(ErrorCode.HeaderMismatch.code))

      badNameReq = badParamReq.putHeaders(
                     Header.Raw(McpHeaders.Name, "wrong.event"),
                     Header.Raw(McpHeaders.paramHeader("Region"), McpHeaders.encode("東京"))
                   )
      badNameResp <- baseApp.run(badNameReq)
      badNameText <- badNameResp.as[String]
      badNameErr   = parser.parse(badNameText).fold(fail("bad json", _), identity).hcursor.downField("error").get[Int]("code").toOption
      _            = assertEquals(badNameResp.status, Status.BadRequest)
      _            = assertEquals(badNameErr, Some(ErrorCode.HeaderMismatch.code))

      // Client wired without paramHeaders also receives -32020 HeaderMismatch
      unwiredClient <- httpEventsClient(baseApp)
      unwiredErr    <- unwiredClient.poll("order.created", arguments = Some(args)).attempt
      _ = unwiredErr match
            case Left(McpClientError.Rpc(rpcErr)) => assertEquals(rpcErr.code, ErrorCode.HeaderMismatch)
            case other                            => fail(s"expected HeaderMismatch RPC error, got $other")

      // 2c. pollStream with hasMore=true re-polls immediately ignoring 10s nextPollMs & 10s minPollFloorMs
      startTime <- IO.monotonic
      streamed <- client
                    .pollStream(
                      name = "order.created",
                      arguments = Some(args),
                      initialCursor = Some("0"),
                      maxEvents = Some(2),
                      minPollFloorMs = 10000L
                    )
                    .take(5)
                    .compile
                    .toList
                    .timeout(3.seconds)
      elapsed <- IO.monotonic.map(_ - startTime)
      _        = assertEquals(streamed.map(_.eventId: String), List("evt-1", "evt-2", "evt-3", "evt-4", "evt-5"))
      _        = assert(streamed.forall(_.cursor.isEmpty))
      _        = assert(elapsed < 2.seconds, s"hasMore=true should re-poll immediately, took $elapsed")

      // 2d. maxAgeMs truncation (both poll and pollStream onTruncated)
      _         <- IO.sleep(45.millis)
      _         <- buffer.publish(orderOccurrence(6))
      truncPoll <- client.poll("order.created", arguments = Some(args), cursor = Some("0"), maxAgeMs = Some(20L))
      _          = assertEquals(truncPoll.truncated, true)
      _          = assertEquals(truncPoll.events.map(_.eventId: String), List("evt-6"))
      _          = assert(truncPoll.events.forall(_.cursor.isEmpty))

      truncSeen <- Ref.of[IO, List[Option[String]]](Nil)
      fromTrunc <- client
                     .pollStream(
                       name = "order.created",
                       arguments = Some(args),
                       initialCursor = Some("0"),
                       maxAgeMs = Some(20L),
                       minPollFloorMs = 10L,
                       onTruncated = c => truncSeen.update(_ :+ c)
                     )
                     .take(1)
                     .compile
                     .toList
                     .timeout(3.seconds)
      recordedTrunc <- truncSeen.get
    yield
      assertEquals(fromTrunc.map(_.eventId: String), List("evt-6"))
      assertEquals(recordedTrunc, List(Some("6")))

  // ---------------------------------------------------------------------------
  // Scenario 3a: Push (events/stream) over Streamable HTTP SSE
  // ---------------------------------------------------------------------------

  test("Scenario 3a: push events/stream over HTTP SSE returns immediate JSON error before SSE, streams full lifecycle, and cancels server on client abort"):
    for
      itemQueue       <- Queue.unbounded[IO, Option[EventStreamItem]]
      serverCancelled <- Deferred[IO, Unit]

      lifecycleEvent = McpEvent[OrderFilter, OrderPayload](
                         name = "order.stream",
                         description = "Lifecycle stream event",
                         delivery = NonEmptyList.of(EventDeliveryMode.Push),
                         headerParams = Map("region" -> "Region")
                       ).build[IO](
                         stream = Some { (_, _, _, _) =>
                           IO.pure(StreamStart(Some("0"), truncated = false, Stream.fromQueueNoneTerminated(itemQueue)))
                         }
                       )

      infiniteEvent = McpEvent[EmptyFilter, OrderPayload](
                        name = "order.infinite",
                        description = "Infinite stream to test HTTP abort cancellation",
                        delivery = NonEmptyList.of(EventDeliveryMode.Push)
                      ).build[IO](
                        stream = Some { (_, _, _, _) =>
                          val stream = Stream.never[IO].onFinalize(serverCancelled.complete(()).void)
                          IO.pure(StreamStart(Some("0"), truncated = false, stream))
                        }
                      )

      provider      = EventSet.of[IO](lifecycleEvent, infiniteEvent)
      eventsServer <- EventsServer.create[IO](
                        baseMcp,
                        provider,
                        config = EventsServer.Config[IO](minHeartbeatMs = 40L, defaultHeartbeatMs = 80L)
                      )
      httpConfig   <- EventsHttp.withEventParamHeadersForProvider(McpHttp.Config(), provider)
      clientParams <- EventsHttp.paramHeadersForProvider(provider)
      baseApp       = McpHttp.routes(eventsServer, httpConfig).orNotFound

      responseTypes <- Ref.of[IO, List[(Status, Option[MediaType])]](Nil)
      inspectApp = HttpApp[IO] { req =>
                     baseApp.run(req).flatTap(resp => responseTypes.update(_ :+ (resp.status, resp.contentType.map(_.mediaType))))
                   }

      client <- httpEventsClient(inspectApp, paramHeaders = clientParams, sendCancelNotification = false)

      // 3a.1 Invalid event name returns immediate JSON error before SSE opens
      badResult <- client.stream("does.not.exist").compile.toList.attempt
      _ = badResult match
            case Left(McpClientError.Rpc(err)) => assertEquals(err.code, ErrorCode.NotFound)
            case other                         => fail(s"expected NotFound RPC error, got $other")
      firstResp <- responseTypes.get.map(_.headOption.getOrElse(fail("missing recorded response")))
      _          = assertEquals(firstResp, (Status.Ok, Some(MediaType.application.json)))

      // 3a.2 Full SSE lifecycle: Active -> Event -> Heartbeat -> Gap(Active truncated=true) -> Error (stays open) -> Event -> Terminated
      gotActive    <- Deferred[IO, Unit]
      gotEvent1    <- Deferred[IO, Unit]
      gotHeartbeat <- Deferred[IO, Unit]
      gotGap       <- Deferred[IO, Unit]
      gotError     <- Deferred[IO, Unit]
      args          = OrderFilter("us-east1").asJsonObject

      collectedFiber <- client
                          .stream("order.stream", arguments = Some(args), heartbeatMs = Some(80L))
                          .evalTap {
                            case EventStreamNotification.Active(p) if !p.truncated => gotActive.complete(()).void
                            case EventStreamNotification.Active(p) if p.truncated  => gotGap.complete(()).void
                            case EventStreamNotification.Event(e) if (e.eventId: String) == "evt-1" =>
                              gotEvent1.complete(()).void
                            case EventStreamNotification.Heartbeat(_) => gotHeartbeat.complete(()).void
                            case EventStreamNotification.Error(_)     => gotError.complete(()).void
                            case _                                    => IO.unit
                          }
                          .compile
                          .toList
                          .start

      _ <- gotActive.get.timeout(3.seconds)
      _ <- itemQueue.offer(Some(EventStreamItem.Event(orderOccurrence(1, cursor = Some("1")))))
      _ <- gotEvent1.get.timeout(3.seconds)
      // Wait for silence-driven heartbeat (80ms)
      _ <- gotHeartbeat.get.timeout(3.seconds)
      // Mid-stream Gap -> Active(truncated = true)
      _ <- itemQueue.offer(Some(EventStreamItem.Gap(Some("10"))))
      _ <- gotGap.get.timeout(3.seconds)
      // Recoverable Error -> stream MUST stay open
      _ <- itemQueue.offer(Some(EventStreamItem.Error(JsonRpcError(ErrorCode.InternalError, "transient upstream hiccup"))))
      _ <- gotError.get.timeout(3.seconds)
      // Subsequent event proves stream remained open after Error
      _ <- itemQueue.offer(Some(EventStreamItem.Event(orderOccurrence(2, cursor = Some("11")))))
      // Terminal error ends stream cleanly
      _ <- itemQueue.offer(Some(EventStreamItem.Terminated(JsonRpcError(ErrorCode.Forbidden, "subscription revoked"))))
      _ <- itemQueue.offer(None)

      items <- collectedFiber.joinWithNever.timeout(3.seconds)
      // Filter out any extra timing-dependent heartbeats while preserving order of all distinct phases
      nonExtraHb = items.foldLeft(List.empty[EventStreamNotification]) { (acc, item) =>
                     (acc.lastOption, item) match
                       case (Some(_: EventStreamNotification.Heartbeat), _: EventStreamNotification.Heartbeat) => acc
                       case _                                                                                  => acc :+ item
                   }
      _ = nonExtraHb match
            case List(
                  EventStreamNotification.Active(a0),
                  EventStreamNotification.Event(e1),
                  EventStreamNotification.Heartbeat(hb),
                  EventStreamNotification.Active(gap),
                  EventStreamNotification.Error(err),
                  EventStreamNotification.Event(e2),
                  EventStreamNotification.Terminated(term)
                ) =>
              assertEquals(a0.truncated, false)
              assertEquals(a0.cursor, Some("0"))
              assertEquals(a0.heartbeatMs: Long, 80L)
              assertEquals(e1.eventId: String, "evt-1")
              assertEquals(hb.cursor, Some("1"))
              assertEquals(gap.truncated, true)
              assertEquals(gap.cursor, Some("10"))
              assertEquals(err.error.code, ErrorCode.InternalError)
              assertEquals(e2.eventId: String, "evt-2")
              assertEquals(term.error.code, ErrorCode.Forbidden)
            case other =>
              fail(s"unexpected SSE lifecycle sequence: $other")

      // Confirm SSE Content-Type was used for valid stream
      types <- responseTypes.get
      _      = assertEquals(types.lift(1), Some((Status.Ok, Some(MediaType.`text/event-stream`))))

      // 3a.3 Clean client abort cancels server-side infinite stream
      aborted <- client.stream("order.infinite").take(1).compile.toList.timeout(3.seconds)
      _        = assertEquals(aborted.size, 1)
      _        = assert(aborted.headOption.exists(_.isInstanceOf[EventStreamNotification.Active]))
      _       <- serverCancelled.get.timeout(3.seconds)
    yield ()

  // ---------------------------------------------------------------------------
  // Scenario 3b: Push (events/stream) over Stdio.pipe (EventsClient.lines)
  // ---------------------------------------------------------------------------

  test("Scenario 3b: push events/stream over Stdio.pipe supports concurrent requests and sends notifications/cancelled on consumer abort"):
    for
      buffer          <- ReplayBuffer.inMemory[IO](maxRetained = 64)
      serverCancelled <- Deferred[IO, Unit]
      wireSent        <- Ref.of[IO, List[String]](Nil)

      orderEvent = McpEvent[OrderFilter, OrderPayload](
                     name = "order.created",
                     description = "Order events over stdio",
                     delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push)
                   ).build[IO](
                     poll = Some((_, _, cursor, maxAgeMs, maxEvents) =>
                       buffer.poll(cursor, maxAgeMs.map(v => v: Long), maxEvents.map(v => v: Int), 100L)
                     ),
                     stream = Some((_, _, cursor, maxAgeMs) =>
                       buffer.subscribe(cursor, maxAgeMs.map(v => v: Long)).map { start =>
                         start.copy(stream = start.stream.onFinalize(serverCancelled.complete(()).void))
                       }
                     )
                   )
      server <- EventsServer.create[IO](baseMcp, EventSet.of[IO](orderEvent))
      args    = OrderFilter("eu-west1").asJsonObject

      _ <- stdioEventsClient(server, onWireSent = line => wireSent.update(_ :+ line)).use { client =>
             for
               gotActive <- Deferred[IO, RequestId]
               gotEvent1 <- Deferred[IO, EventNotificationParams]
               gotEvent2 <- Deferred[IO, EventNotificationParams]

               streamFiber <- client
                                .stream("order.created", arguments = Some(args))
                                .evalTap {
                                  case EventStreamNotification.Active(p) =>
                                    gotActive.complete(p._meta.subscriptionId).void
                                  case EventStreamNotification.Event(e) if (e.eventId: String) == "evt-1" =>
                                    gotEvent1.complete(e).void
                                  case EventStreamNotification.Event(e) if (e.eventId: String) == "evt-2" =>
                                    gotEvent2.complete(e).void
                                  case _ => IO.unit
                                }
                                .compile
                                .drain
                                .start

               subId <- gotActive.get.timeout(3.seconds)
               _     <- buffer.publish(orderOccurrence(1))
               ev1   <- gotEvent1.get.timeout(3.seconds)
               _      = assertEquals(ev1.eventId: String, "evt-1")

               // Issue concurrent requests over the SAME Stdio.pipe while the push stream is open
               (disc, listed, polled) <- (
                                           client.discover,
                                           client.listAllEvents(),
                                           client.poll("order.created", arguments = Some(args), cursor = Some("0"))
                                         ).parTupled.timeout(3.seconds)
               _ = assert(client.supportsEvents(disc.capabilities))
               _ = assertEquals(listed.map(_.name: String), List("order.created"))
               _ = assertEquals(polled.events.map(_.eventId: String), List("evt-1"))

               // Push stream still delivers live occurrences after concurrent requests
               _   <- buffer.publish(orderOccurrence(2))
               ev2 <- gotEvent2.get.timeout(3.seconds)
               _    = assertEquals(ev2.eventId: String, "evt-2")

               // Cancel consumer stream -> client sends notifications/cancelled -> server fiber finalizes cleanly
               _ <- streamFiber.cancel
               _ <- serverCancelled.get.timeout(3.seconds)

               sentLines <- wireSent.get
               cancelledIds = sentLines.flatMap(Wire.decode(_).toOption).collect {
                                case JsonRpcMessage.Notification(m, Some(params)) if (m: String) == McpMethod.Cancelled.wire =>
                                  params.as[CancelledParams].toOption.map(_.requestId)
                              }.flatten
             yield assert(
               cancelledIds.contains(subId),
               s"expected notifications/cancelled for $subId on Stdio.pipe, got $cancelledIds"
             )
           }
    yield ()

  // ---------------------------------------------------------------------------
  // Scenario 4: Webhook Subscribe / Verification Handshake / Unsubscribe over HTTP
  // ---------------------------------------------------------------------------

  test("Scenario 4: webhook subscribe, verification handshake, cached verification, dual-sign rotation, TTL modes, and unsubscribe over HTTP"):
    for
      random      <- SecureRandom.javaSecuritySecureRandom[IO]
      store       <- WebhookStore.inMemory[IO]
      lookup      <- SecretLookup.inMemory[IO]
      buffer      <- ReplayBuffer.inMemory[IO]()
      boundEvents <- Ref.of[IO, List[(String, WebhookSecret)]](Nil)
      delivered   <- Ref.of[IO, List[ReceivedWebhook]](Nil)
      verifCount  <- Ref.of[IO, Int](0)
      sigHeaders  <- Ref.of[IO, List[String]](Nil)

      receiverConfig = WebhookReceiverRoutes.Config[IO](
                         onVerificationBound = Some((subId, sec) =>
                           boundEvents.update(_ :+ (subId, sec)) *> lookup.bind(subId, sec)
                         )
                       )
      receiverBase = WebhookReceiverRoutes.routes[IO](lookup, receiverConfig)(w => delivered.update(_ :+ w)).orNotFound
      receiverSpy = HttpApp[IO] { req =>
                      req.body.compile.to(Array).flatMap { bytes =>
                        val isVerif = parser
                          .decode[WebhookBody](new String(bytes, UTF_8))
                          .toOption
                          .exists(_.isInstanceOf[WebhookBody.Verification])
                        val sigOpt = req.headers.get(CIString(WebhookSigning.WebhookSignatureHeader)).map(_.head.value)
                        val track =
                          if isVerif then verifCount.update(_ + 1)
                          else sigOpt.traverse_(s => sigHeaders.update(_ :+ s))
                        track *> receiverBase.run(req.withEntity(bytes))
                      }
                    }

      transport = HttpWebhookTransport.fromHttpApp[IO](receiverSpy)
      dispConfig = WebhookDispatcher.Config[IO](
                     defaultTtlMs = 600000L,
                     minTtlMs = 60000L,
                     allowNoExpiry = true,
                     dualSignGraceMs = 300000L,
                     initialBackoffMs = 15L,
                     maxBackoffMs = 40L
                   )

      _ <- WebhookDispatcher.resource[IO](store, transport, random, dispConfig).use { dispatcher =>
             val orderEvent = McpEvent[OrderFilter, OrderPayload](
               name = "order.created",
               description = "Webhook order event",
               delivery = NonEmptyList.of(EventDeliveryMode.Webhook),
               headerParams = Map("region" -> "Region")
             ).fromBuffer[IO](_ => IO.pure(buffer))
             val provider = EventSet.of[IO](orderEvent)

             for
               baseEventsServer <- EventsServer.create[IO](baseMcp, provider, webhookDispatcher = Some(dispatcher))
               httpConfig       <- EventsHttp.withEventParamHeadersForProvider(McpHttp.Config(), provider)
               clientParams     <- EventsHttp.paramHeadersForProvider(provider)
               mcpApp = McpHttp
                          .routesFor[IO](httpConfig)(req =>
                            IO.pure(Right(baseEventsServer.forPrincipal(principalFromRequest(req))))
                          )
                          .orNotFound

               unauthClient <- httpEventsClient(mcpApp, paramHeaders = clientParams)
               aliceClient  <- httpEventsClient(mcpApp, headers = bearerHeaders("alice"), paramHeaders = clientParams)
               args          = OrderFilter("us-west2").asJsonObject
               expectedKey   = SubscriptionKey("alice", hookUrl, "order.created", Some(args))

               // 4a. Unauthenticated subscribe & unsubscribe -> Forbidden (-32024)
               unauthSub <- unauthClient
                              .subscribe("order.created", arguments = Some(args), delivery = WebhookDelivery(hookUrl, secret1))
                              .attempt
               _ = unauthSub match
                     case Left(McpClientError.Rpc(err)) => assertEquals(err.code, ErrorCode.Forbidden)
                     case other                         => fail(s"expected Forbidden on unauth subscribe, got $other")

               unauthUnsub <- unauthClient.unsubscribe("order.created", arguments = Some(args), url = hookUrl).attempt
               _ = unauthUnsub match
                     case Left(McpClientError.Rpc(err)) => assertEquals(err.code, ErrorCode.Forbidden)
                     case other                         => fail(s"expected Forbidden on unauth unsubscribe, got $other")

               // 4b. First subscribe with TtlSpec.Default triggers signed verification handshake & caches (principal, url)
               _    <- lookup.addPending(secret1)
               sub1 <- aliceClient.subscribe(
                         name = "order.created",
                         arguments = Some(args),
                         delivery = WebhookDelivery(hookUrl, secret1),
                         ttl = TtlSpec.Default
                       )
               _ = assertEquals(sub1.id, expectedKey.id)
               _ = assert(sub1.refreshBefore.isDefined, "TtlSpec.Default must produce refreshBefore")
               _ = assertEquals(sub1.deliveryStatus, None)

               vCount1       <- verifCount.get
               bound1        <- boundEvents.get
               delivAfterSub <- delivered.get
               aliceVerified <- store.isEndpointVerified("alice", hookUrl)
               bobVerified   <- store.isEndpointVerified("bob", hookUrl)
               _              = assertEquals(vCount1, 1)
               _              = assertEquals(bound1, List((expectedKey.id: String) -> secret1))
               _              = assertEquals(delivAfterSub, Nil, "verification challenge must not be forwarded as event")
               _              = assert(aliceVerified)
               _              = assert(!bobVerified)

               // 4c. Refresh subscribe rotates secret (dual-sign grace window), updates TTL to Millis, returns DeliveryStatus
               sub2 <- aliceClient.subscribe(
                         name = "order.created",
                         arguments = Some(args),
                         delivery = WebhookDelivery(hookUrl, secret2),
                         ttl = TtlSpec.Millis(120000L)
                       )
               vCount2 <- verifCount.get
               _        = assertEquals(vCount2, 1, "cached (principal, url) verification must skip second handshake")
               _        = assertEquals(sub2.id, expectedKey.id)
               _        = assert(sub2.refreshBefore.isDefined)
               _        = assertEquals(sub2.deliveryStatus.map(_.active), Some(true))
               _        = assertEquals(sub2.deliveryStatus.flatMap(_.lastError), None)

               storedRotated <- store.getById(expectedKey.id)
               _              = assertEquals(storedRotated.map(_.secret), Some(secret2))
               _              = assertEquals(storedRotated.flatMap(_.previousSecret).map(_.secret), Some(secret1))

               // Deliver while receiver STILL only has secret1 bound -> succeeds via dual-sign grace window!
               outDual1 <- dispatcher.deliverEvent(expectedKey.id, orderOccurrence(1, cursor = Some("1")))
               _         = assertEquals(outDual1, WebhookDispatcher.DeliveryOutcome.Delivered)
               sigs1    <- sigHeaders.get
               _         = assertEquals(sigs1.size, 1)
               _         = assertEquals(sigs1.headOption.map(_.split("\\s+").count(_.startsWith("v1,"))), Some(2))

               // Switch receiver to ONLY secret2 -> next delivery also succeeds!
               _        <- lookup.setSecrets(expectedKey.id, List(secret2))
               outDual2 <- dispatcher.deliverEvent(expectedKey.id, orderOccurrence(2, cursor = Some("2")))
               _         = assertEquals(outDual2, WebhookDispatcher.DeliveryOutcome.Delivered)

               // 4d. Refresh with TtlSpec.NoExpiry -> refreshBefore = None
               sub3 <- aliceClient.subscribe(
                         name = "order.created",
                         arguments = Some(args),
                         delivery = WebhookDelivery(hookUrl, secret2),
                         ttl = TtlSpec.NoExpiry
                       )
               _ = assertEquals(sub3.id, expectedKey.id)
               _ = assertEquals(sub3.refreshBefore, None)
               _ = assertEquals(sub3.deliveryStatus.map(_.active), Some(true))

               // 4e. Unsubscribe removes subscription; second unsubscribe -> NotFound (-32023)
               _          <- aliceClient.unsubscribe("order.created", arguments = Some(args), url = hookUrl)
               afterUnsub <- store.getById(expectedKey.id)
               _           = assertEquals(afterUnsub, None)

               secondUnsub <- aliceClient.unsubscribe("order.created", arguments = Some(args), url = hookUrl).attempt
               _ = secondUnsub match
                     case Left(McpClientError.Rpc(err)) => assertEquals(err.code, ErrorCode.NotFound)
                     case other                         => fail(s"expected NotFound on second unsubscribe, got $other")
             yield ()
           }
    yield ()

  // ---------------------------------------------------------------------------
  // Scenario 5a: Webhook Delivery End-to-End (Event, Gap, Terminated, Ed25519 v1a, 503 race)
  // ---------------------------------------------------------------------------

  test("Scenario 5a: webhook delivery end-to-end verifies HMAC v1 + Ed25519 v1a, 503 subscribe/delivery race retry, and Event/Gap/Terminated"):
    val ed25519 = Ed25519WebhookSigner.generate("ed25519-e2e-key")
    // Confirm Server Card JWK round-trip produces a working public key
    val roundTrippedPubKey = Ed25519WebhookSigner.fromJwk(ed25519.jwk).fold(fail(_), identity)

    for
      random     <- SecureRandom.javaSecuritySecureRandom[IO]
      store      <- WebhookStore.inMemory[IO]
      lookup     <- SecretLookup.inMemory[IO]
      buffer     <- ReplayBuffer.inMemory[IO]()
      delivered  <- Ref.of[IO, List[ReceivedWebhook]](Nil)
      postLog    <- Ref.of[IO, List[(Int, String, Long, String, Array[Byte])]](Nil) // (status, webhook-id, ts, webhook-signature, rawBody)

      receiverConfig = WebhookReceiverRoutes.Config[IO](
                         verifyAsymmetric = Some(Ed25519WebhookSigner.asymmetricVerifier(List(roundTrippedPubKey)))
                       )
      // Mount well-known receiver discovery so subscribe activates BEFORE SecretLookup binds subId,
      // deterministically reproducing the real subscribe/delivery 503 race!
      receiverCombined = (
                           WebhookReceiverRoutes.wellKnownRoutes[IO](List("/webhooks/")) <+>
                             WebhookReceiverRoutes.routes[IO](lookup, receiverConfig)(w => delivered.update(_ :+ w))
                         ).orNotFound

      raceApp = HttpApp[IO] { req =>
                  if req.method == Method.POST then
                    req.body.compile.to(Array).flatMap { rawBody =>
                      val whId  = req.headers.get(CIString(WebhookSigning.WebhookIdHeader)).map(_.head.value).getOrElse("")
                      val whTs  = req.headers.get(CIString(WebhookSigning.WebhookTimestampHeader)).flatMap(_.head.value.toLongOption).getOrElse(0L)
                      val whSig = req.headers.get(CIString(WebhookSigning.WebhookSignatureHeader)).map(_.head.value).getOrElse("")
                      val subId = req.headers.get(CIString(EventsExtension.SubscriptionIdHeader)).map(_.head.value).getOrElse("")
                      receiverCombined.run(req.withEntity(rawBody)).flatTap { resp =>
                        // On the initial 503 race, bind the secret in SecretLookup so the dispatcher's retry succeeds!
                        val bindOnRace =
                          if resp.status == Status.ServiceUnavailable && subId.nonEmpty then lookup.bind(subId, secret1)
                          else IO.unit
                        postLog.update(_ :+ (resp.status.code, whId, whTs, whSig, rawBody)) *> bindOnRace
                      }
                    }
                  else receiverCombined.run(req)
                }

      transport = HttpWebhookTransport.fromHttpApp[IO](raceApp)
      dispConfig = WebhookDispatcher.Config[IO](
                     maxRetries = 4,
                     initialBackoffMs = 15L,
                     maxBackoffMs = 40L,
                     asymmetricSigner = Some(ed25519.asDispatcherSigner[IO])
                   )

      _ <- WebhookDispatcher.resource[IO](store, transport, random, dispConfig).use { dispatcher =>
             val orderEvent = McpEvent[EmptyFilter, OrderPayload](
               name = "order.created",
               description = "Webhook event with Ed25519 signing",
               delivery = NonEmptyList.of(EventDeliveryMode.Webhook)
             ).fromBuffer[IO](_ => IO.pure(buffer))
             val provider = EventSet.of[IO](orderEvent)

             for
               eventsServer <- EventsServer.create[IO](baseMcp, provider, webhookDispatcher = Some(dispatcher), principal = Some("alice"))
               mcpApp        = McpHttp.routes(eventsServer).orNotFound
               client       <- httpEventsClient(mcpApp)

               // Subscribe via HTTP (verified via /.well-known/mcp-webhook-receiver.json; SecretLookup still unbound!)
               sub <- client.subscribe(
                        name = "order.created",
                        delivery = WebhookDelivery(hookUrl, secret1)
                      )

               // 5a.1 Unknown X-MCP-Subscription-Id gets 503; retry binds and succeeds with SAME webhook-id!
               out1 <- dispatcher.deliverEvent(sub.id, orderOccurrence(1, cursor = Some("1")))
               _     = assertEquals(out1, WebhookDispatcher.DeliveryOutcome.Delivered)

               logAfter1 <- postLog.get
               _          = assertEquals(logAfter1.map(_._1), List(503, 200))
               _          = assertEquals(logAfter1(0)._2, logAfter1(1)._2, "retry must reuse the exact same webhook-id")

               // 5a.2 Publish a live event through ReplayBuffer -> delivered automatically with v1 + v1a
               _ <- buffer.publish(orderOccurrence(2))
               _ <- awaitCondition(delivered.get.map(_.size >= 2))

               // 5a.3 Deliver Gap envelope -> received & advances store cursor
               outGap <- dispatcher.deliverGap(sub.id, Some("gap-42"))
               _       = assertEquals(outGap, WebhookDispatcher.DeliveryOutcome.Delivered)
               afterGap <- store.getById(sub.id)
               _         = assertEquals(afterGap.flatMap(_.cursor), Some("gap-42"))

               // 5a.4 Deliver Terminated envelope -> received & removes subscription from store
               termErr  = JsonRpcError(ErrorCode.Forbidden, "principal access revoked")
               outTerm <- dispatcher.terminate(sub.id, termErr)
               _        = assertEquals(outTerm, WebhookDispatcher.DeliveryOutcome.Delivered)
               afterTerm <- store.getById(sub.id)
               _          = assertEquals(afterTerm, None)

               gotAll <- delivered.get
               logs   <- postLog.get
               nowSec <- IO.realTime.map(_.toSeconds)
             yield
               assertEquals(gotAll.size, 4)
               assert(gotAll.forall(_.subscriptionId == (sub.id: String)))
               gotAll.map(_.body) match
                 case List(
                       WebhookBody.Event(e1),
                       WebhookBody.Event(e2),
                       WebhookBody.Gap(gapCur),
                       WebhookBody.Terminated(tErr)
                     ) =>
                   assertEquals(e1.eventId: String, "evt-1")
                   assertEquals(e1.cursor, Some("1"))
                   assertEquals(e2.eventId: String, "evt-2")
                   assertEquals(gapCur, Some("gap-42"))
                   assertEquals(tErr, termErr)
                 case other =>
                   fail(s"unexpected delivered webhook sequence: $other")

               // Check control webhook-id prefixes & independently verify BOTH v1 (HMAC-SHA256)
               // and v1a (Ed25519) signatures against exact raw HTTP bytes on every delivery!
               assert((gotAll(2).webhookId: String).startsWith("msg_gap_"))
               assert((gotAll(3).webhookId: String).startsWith("msg_terminated_"))
               logs.foreach { case (_, rawWhId, ts, sigHeader, rawBytes) =>
                 val whId     = WebhookId.parse(rawWhId).fold(fail(_), identity)
                 val tokens   = sigHeader.trim.split("\\s+").toList
                 val v1Token  = tokens.find(_.startsWith("v1,")).getOrElse(fail(s"missing v1 token in '$sigHeader'"))
                 val v1aToken = tokens.find(_.startsWith("v1a,")).getOrElse(fail(s"missing v1a token in '$sigHeader'"))
                 assert(
                   WebhookSigning.verify(List(secret1), whId, ts, rawBytes, v1Token, nowSec).isRight,
                   s"HMAC v1 signature failed raw-bytes verification for $rawWhId"
                 )
                 assert(
                   Ed25519WebhookSigner.verify(roundTrippedPubKey, whId, ts, rawBytes, v1aToken),
                   s"Ed25519 v1a signature failed raw-bytes verification for $rawWhId"
                 )
                 // Tampering with 1 raw byte must fail both v1 and v1a
                 val tampered = rawBytes :+ ' '.toByte
                 assert(WebhookSigning.verify(List(secret1), whId, ts, tampered, v1Token, nowSec).isLeft)
                 assert(!Ed25519WebhookSigner.verify(roundTrippedPubKey, whId, ts, tampered, v1aToken))
               }
           }
    yield ()

  // ---------------------------------------------------------------------------
  // Scenario 5b: Durable FileWebhookStore survives reopen & recovers live delivery
  // ---------------------------------------------------------------------------

  test("Scenario 5b: durable FileWebhookStore survives reopen and recovers live webhook delivery with v1 + v1a signatures"):
    val ed25519 = Ed25519WebhookSigner.generate("ed25519-durable-key")

    withTempDir { dir =>
      for
        random    <- SecureRandom.javaSecuritySecureRandom[IO]
        lookup    <- SecretLookup.inMemory[IO]
        delivered <- Ref.of[IO, List[ReceivedWebhook]](Nil)

        receiverConfig = WebhookReceiverRoutes.Config[IO](
                           verifyAsymmetric = Some(Ed25519WebhookSigner.asymmetricVerifier(List(ed25519.publicKey))),
                           onVerificationBound = Some((subId, sec) => lookup.bind(subId, sec))
                         )
        receiverApp = WebhookReceiverRoutes.routes[IO](lookup, receiverConfig)(w => delivered.update(_ :+ w)).orNotFound
        transport   = HttpWebhookTransport.fromHttpApp[IO](receiverApp)
        dispConfig = WebhookDispatcher.Config[IO](
                       allowNoExpiry = true,
                       initialBackoffMs = 15L,
                       maxBackoffMs = 40L,
                       asymmetricSigner = Some(ed25519.asDispatcherSigner[IO])
                     )

        // Phase 1: subscribe NoExpiry webhook over HTTP, deliver event #1, persist cursor, then shut down
        subId <- (for
                   journal    <- FileWebhookStore.open[IO](dir)
                   store      <- WebhookStore.journaled[IO](journal)
                   dispatcher <- WebhookDispatcher.resource[IO](store, transport, random, dispConfig)
                 yield (store, dispatcher)).use { case (store, dispatcher) =>
                   for
                     buf1 <- ReplayBuffer.inMemory[IO]()
                     ev1 = McpEvent[EmptyFilter, OrderPayload](
                             name = "order.created",
                             description = "Durable webhook event",
                             delivery = NonEmptyList.of(EventDeliveryMode.Webhook)
                           ).fromBuffer[IO](_ => IO.pure(buf1))
                     srv1   <- EventsServer.create[IO](baseMcp, EventSet.of[IO](ev1), webhookDispatcher = Some(dispatcher), principal = Some("alice"))
                     client <- httpEventsClient(McpHttp.routes(srv1).orNotFound)

                     _   <- lookup.addPending(secret1)
                     sub <- client.subscribe("order.created", delivery = WebhookDelivery(hookUrl, secret1), ttl = TtlSpec.NoExpiry)
                     _    = assertEquals(sub.refreshBefore, None)

                     _ <- buf1.publish(orderOccurrence(1))
                     _ <- awaitCondition(delivered.get.map(_.size >= 1))
                     _ <- awaitCondition(store.getById(sub.id).map(_.flatMap(_.cursor).contains("1")))
                   yield sub.id
                 }

        // Phase 2: reopen FileWebhookStore, verify state survived, recover live stream, and deliver event #2
        _ <- (for
               journal2    <- FileWebhookStore.open[IO](dir)
               store2      <- WebhookStore.journaled[IO](journal2)
               dispatcher2 <- WebhookDispatcher.resource[IO](store2, transport, random, dispConfig)
             yield (store2, dispatcher2)).use { case (store2, dispatcher2) =>
               for
                 persisted <- store2.getById(subId)
                 sub2       = persisted.getOrElse(fail("subscription did not survive FileWebhookStore reopen"))
                 _          = assertEquals(sub2.secret, secret1)
                 _          = assertEquals(sub2.refreshBeforeMs, None)
                 _          = assertEquals(sub2.cursor, Some("1"))
                 verified  <- store2.isEndpointVerified("alice", hookUrl)
                 otherVer  <- store2.isEndpointVerified("bob", hookUrl)
                 _          = assert(verified)
                 _          = assert(!otherVer)

                 buf2 <- ReplayBuffer.inMemory[IO]()
                 // Seed cursor "1" so event #2 is strictly after persisted cursor "1"
                 _ <- buf2.publish(orderOccurrence(1))
                 ev2 = McpEvent[EmptyFilter, OrderPayload](
                         name = "order.created",
                         description = "Durable webhook event",
                         delivery = NonEmptyList.of(EventDeliveryMode.Webhook)
                       ).fromBuffer[IO](_ => IO.pure(buf2))
                 _ <- dispatcher2.recover(EventSet.of[IO](ev2))

                 _   <- buf2.publish(orderOccurrence(2))
                 _   <- awaitCondition(delivered.get.map(_.size >= 2))
                 _   <- awaitCondition(store2.getById(subId).map(_.flatMap(_.cursor).contains("2")))
                 got <- delivered.get
               yield
                 val eventIds = got.map(_.body).collect { case WebhookBody.Event(occ) => occ.eventId: String }
                 assertEquals(eventIds, List("evt-1", "evt-2"))
             }
      yield ()
    }
