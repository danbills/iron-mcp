package ironmcp
package events

import cats.ApplicativeThrow
import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref}
import cats.effect.std.SecureRandom
import fs2.Stream
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.{McpException, McpServer, NotificationSink, OnUnhandled, ServerHandler}
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8

class EventsServerSuite extends CatsEffectSuite:

  private final case class OrderFilter(region: String :| Not[Empty])
      derives io.circe.Codec.AsObject,
        ironmcp.schema.JsonSchemaOf

  private final case class EmptyArgs()
      derives io.circe.Codec.AsObject,
        ironmcp.schema.JsonSchemaOf

  private final case class OrderPayload(orderId: String)
      derives io.circe.Codec.AsObject,
        ironmcp.schema.JsonSchemaOf

  private val serverInfo: Implementation = Implementation("events-test-server", "1.0.0")
  private val baseMcp: McpServer[IO]     = McpServer[IO](serverInfo)

  private val validMeta: RequestMeta = RequestMeta(
    protocolVersion = LatestProtocolVersion,
    clientCapabilities = ClientCapabilities(
      extensions = Some(Map(EventsExtension.Id -> EventsExtension.clientCapability))
    )
  )

  private val secret: WebhookSecret =
    WebhookSecret.fromBytes((0 until 32).map(_.toByte).toArray).fold(fail(_), identity)
  private val hookUrl: WebhookUrl = "https://hooks.example.com/cb"

  private def makeRequest(id: Long, method: NonEmptyString, params: Json): JsonRpcMessage.Request =
    JsonRpcMessage.Request(RequestId.Num(id), method, Some(params))

  private def expectSuccess(reply: Option[JsonRpcMessage]): Json =
    reply match
      case Some(JsonRpcMessage.Success(_, json)) => json
      case other                                 => fail(s"expected Success, got $other")

  private def expectFailure(reply: Option[JsonRpcMessage]): JsonRpcError =
    reply match
      case Some(JsonRpcMessage.Failure(_, err)) => err
      case other                                => fail(s"expected Failure, got $other")

  private def makeOccurrence(n: Int): EventOccurrence =
    EventOccurrence(
      eventId = s"evt-$n".assume[Not[Empty]],
      name = "order.created",
      timestamp = "2026-12-17T12:00:00Z",
      data = JsonObject("orderId" -> s"ord-$n".asJson)
    )

  test("server/discover injects io.modelcontextprotocol/events capability with and without listChanged"):
    val staticEvent = McpEvent[EmptyArgs, OrderPayload](
      name = "order.created",
      description = "Order created",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll)
    ).build[IO]()
    val discoverReq = makeRequest(1L, Method.Discover.wire.assume[Not[Empty]], DiscoverParams(validMeta).asJson)

    for
      staticServer  <- EventsServer.create[IO](baseMcp, EventSet.of(staticEvent))
      staticReply   <- staticServer.handle(discoverReq)
      staticResult   = expectSuccess(staticReply).as[DiscoverResult].fold(fail("decode discover", _), identity)

      dynProvider   <- EventSet.dynamic[IO](List(staticEvent))
      dynServer     <- EventsServer.create[IO](baseMcp, dynProvider)
      dynReply      <- dynServer.handle(discoverReq)
      dynResult      = expectSuccess(dynReply).as[DiscoverResult].fold(fail("decode discover", _), identity)
    yield
      assert(EventsExtension.serverSupports(staticResult.capabilities))
      assert(!EventsExtension.serverSupportsListChanged(staticResult.capabilities))
      val staticExt = staticResult.capabilities.extensions.flatMap(_.get(EventsExtension.Id)).getOrElse(fail("missing ext"))
      assertEquals(staticExt, JsonObject.empty)

      assert(EventsExtension.serverSupports(dynResult.capabilities))
      assert(EventsExtension.serverSupportsListChanged(dynResult.capabilities))

  test("subscriptions/listen echoes eventsListChanged and streams list_changed only when provider supports it"):
    val ev1 = McpEvent[EmptyArgs, OrderPayload]("ev.one", "One", NonEmptyList.of(EventDeliveryMode.Poll)).build[IO]()
    val ev2 = McpEvent[EmptyArgs, OrderPayload]("ev.two", "Two", NonEmptyList.of(EventDeliveryMode.Poll)).build[IO]()
    val listenParams = SubscriptionsListenParams(
      notifications = SubscriptionFilter(toolsListChanged = Some(true), eventsListChanged = Some(true)),
      _meta = validMeta
    )
    val listenReq = makeRequest(10L, Method.SubscriptionsListen.wire.assume[Not[Empty]], listenParams.asJson)

    for
      // 1. DynamicEventSet with underlying server that does not implement subscriptions/listen
      dyn      <- EventSet.dynamic[IO](List(ev1))
      dynSrv   <- EventsServer.create[IO](baseMcp, dyn)
      notifs1  <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      ackSeen  <- Deferred[IO, Unit]
      changed  <- Deferred[IO, Unit]
      sink1: NotificationSink[IO] = n =>
        notifs1.update(_ :+ n) *>
          (if (n.method: String) == Method.SubscriptionsAcknowledged.wire then ackSeen.complete(()).void
           else if (n.method: String) == (EventsMethod.ListChanged: String) then changed.complete(()).void
           else IO.unit)
      fiber1 <- dynSrv.handleEmitting(listenReq, sink1).start
      _      <- ackSeen.get
      _      <- dyn.register(ev2)
      _      <- changed.get
      _      <- fiber1.cancel
      got1   <- notifs1.get

      // 2. Underlying streaming handler emits acknowledged(toolsListChanged=true); EventsServer augments with eventsListChanged=true
      doneGate <- Deferred[IO, Unit]
      streamingUnderlying = new ServerHandler[IO]:
        def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = IO.pure(None)
        def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] = IO.pure(None)
        override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
          message match
            case JsonRpcMessage.Request(id, _, _) =>
              val ack: JsonRpcMessage.Notification = JsonRpcMessage.Notification(
                Method.SubscriptionsAcknowledged.wire.assume[Not[Empty]],
                Some(SubscriptionsAcknowledgedParams(SubscriptionFilter(toolsListChanged = Some(true))).asJson)
              )
              emit(ack) *> doneGate.get.as(Some(JsonRpcMessage.Success(id, SubscriptionsListenResult(id).asJson)))
            case _ => IO.pure(None)
      augSrv   <- EventsServer.create[IO](streamingUnderlying, dyn)
      notifs2  <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      ack2     <- Deferred[IO, Unit]
      chg2     <- Deferred[IO, Unit]
      sink2: NotificationSink[IO] = n =>
        notifs2.update(_ :+ n) *>
          (if (n.method: String) == Method.SubscriptionsAcknowledged.wire then ack2.complete(()).void
           else if (n.method: String) == (EventsMethod.ListChanged: String) then chg2.complete(()).void
           else IO.unit)
      fiber2 <- augSrv.handleEmitting(listenReq, sink2).start
      _      <- ack2.get
      _      <- dyn.remove("ev.two")
      _      <- chg2.get
      _      <- doneGate.complete(())
      reply2 <- fiber2.joinWithNever
      got2   <- notifs2.get

      // 3. Static EventSet (supportsListChanged = false): MUST NOT echo eventsListChanged
      echoingUnderlying = new ServerHandler[IO]:
        def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = IO.pure(None)
        def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] = IO.pure(None)
        override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
          message match
            case JsonRpcMessage.Request(id, _, _) =>
              val ack: JsonRpcMessage.Notification = JsonRpcMessage.Notification(
                Method.SubscriptionsAcknowledged.wire.assume[Not[Empty]],
                Some(SubscriptionsAcknowledgedParams(SubscriptionFilter(toolsListChanged = Some(true), eventsListChanged = Some(true))).asJson)
              )
              emit(ack).as(Some(JsonRpcMessage.Success(id, SubscriptionsListenResult(id).asJson)))
            case _ => IO.pure(None)
      staticSrv <- EventsServer.create[IO](echoingUnderlying, EventSet.of(ev1))
      notifs3   <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      _         <- staticSrv.handleEmitting(listenReq, n => notifs3.update(_ :+ n))
      got3      <- notifs3.get
    yield
      // Verify case 1
      assertEquals(got1.map(_.method: String), List(Method.SubscriptionsAcknowledged.wire, EventsMethod.ListChanged: String))
      val ack1 = got1.head.params.getOrElse(fail("missing ack params")).as[SubscriptionsAcknowledgedParams].fold(fail("decode", _), identity)
      assertEquals(ack1.notifications.eventsListChanged, Some(true))
      val lc1  = got1(1).params.getOrElse(fail("missing lc params")).as[ListChangedParams].fold(fail("decode", _), identity)
      assertEquals(lc1._meta.flatMap(_.subscriptionId), Some(RequestId.Num(10L)))

      // Verify case 2
      assert(reply2.exists(_.isInstanceOf[JsonRpcMessage.Success]))
      val ack2Decoded = got2.head.params.getOrElse(fail("missing ack2")).as[SubscriptionsAcknowledgedParams].fold(fail("decode", _), identity)
      assertEquals(ack2Decoded.notifications.toolsListChanged, Some(true))
      assertEquals(ack2Decoded.notifications.eventsListChanged, Some(true))
      assert(got2.exists(n => (n.method: String) == (EventsMethod.ListChanged: String)))

      // Verify case 3: eventsListChanged stripped when unsupported
      val ack3Decoded = got3.head.params.getOrElse(fail("missing ack3")).as[SubscriptionsAcknowledgedParams].fold(fail("decode", _), identity)
      assertEquals(ack3Decoded.notifications.toolsListChanged, Some(true))
      assertEquals(ack3Decoded.notifications.eventsListChanged, None)

  test("events/list paginates and validates RequestMeta and protocol version"):
    val ev1 = McpEvent[EmptyArgs, OrderPayload]("a.event", "First", NonEmptyList.of(EventDeliveryMode.Poll)).build[IO]()
    val ev2 = McpEvent[EmptyArgs, OrderPayload]("b.event", "Second", NonEmptyList.of(EventDeliveryMode.Push)).build[IO]()
    val provider = new EventSet[IO](List(ev1, ev2), pageSize = 1)
    val server   = EventsServer[IO](baseMcp, provider)

    val badVersionMeta = validMeta.copy(protocolVersion = "2025-11-25")
    for
      p1      <- server.handle(makeRequest(1L, EventsMethod.ListEvents, ListEventsRequestParams(validMeta).asJson))
      res1     = expectSuccess(p1).as[ListEventsResult].fold(fail("decode", _), identity)
      p2      <- server.handle(makeRequest(2L, EventsMethod.ListEvents, ListEventsRequestParams(validMeta, res1.nextCursor).asJson))
      res2     = expectSuccess(p2).as[ListEventsResult].fold(fail("decode", _), identity)
      badVer  <- server.handle(makeRequest(3L, EventsMethod.ListEvents, ListEventsRequestParams(badVersionMeta).asJson))
      badMeta <- server.handle(makeRequest(4L, EventsMethod.ListEvents, Json.obj()))
    yield
      assertEquals(res1.events.map(_.name: String), List("a.event"))
      assertEquals(res1.nextCursor.map(c => c: String), Some("a.event"))
      assertEquals(res2.events.map(_.name: String), List("b.event"))
      assertEquals(res2.nextCursor, None)
      assertEquals(expectFailure(badVer).code, ErrorCode.UnsupportedProtocolVersion)
      assertEquals(expectFailure(badMeta).code, ErrorCode.InvalidParams)

  test("events/poll validates lookup, delivery mode, authorization, arguments, and strips per-event cursors"):
    for
      buf <- ReplayBuffer.inMemory[IO]()
      _   <- buf.publish(makeOccurrence(1))
      _   <- buf.publish(makeOccurrence(2))
      pollEvent = McpEvent[OrderFilter, OrderPayload](
                    name = "order.created",
                    description = "Orders",
                    delivery = NonEmptyList.of(EventDeliveryMode.Poll)
                  ).fromBuffer[IO](
                    bufferFor = _ => IO.pure(buf),
                    authorize = Some((principal, in) => IO.pure(principal.contains("alice") && (in.region: String) == "us"))
                  )
      pushOnly = McpEvent[EmptyArgs, OrderPayload](
                   name = "push.only",
                   description = "Push only",
                   delivery = NonEmptyList.of(EventDeliveryMode.Push)
                 ).build[IO]()
      server = EventsServer[IO](baseMcp, EventSet.of(pollEvent, pushOnly))
      alice  = server.forPrincipal(Some("alice"))
      bob    = server.forPrincipal(Some("bob"))

      rNotFound <- alice.handle(makeRequest(1L, EventsMethod.Poll, PollEventsRequestParams("missing", validMeta).asJson))
      rUnsup    <- alice.handle(makeRequest(2L, EventsMethod.Poll, PollEventsRequestParams("push.only", validMeta).asJson))
      rForbid   <- bob.handle(makeRequest(3L, EventsMethod.Poll, PollEventsRequestParams("order.created", validMeta, Some(JsonObject("region" -> "us".asJson))).asJson))
      rBadArgs  <- alice.handle(makeRequest(4L, EventsMethod.Poll, PollEventsRequestParams("order.created", validMeta, Some(JsonObject("region" -> "".asJson))).asJson))
      rOk       <- alice.handle(
                     makeRequest(
                       5L,
                       EventsMethod.Poll,
                       PollEventsRequestParams(
                         name = "order.created",
                         _meta = validMeta,
                         arguments = Some(JsonObject("region" -> "us".asJson)),
                         cursor = Some("0"),
                         maxEvents = Some(1)
                       ).asJson
                     )
                   )
      polled = expectSuccess(rOk).as[PollEventsResult].fold(fail("decode poll", _), identity)
    yield
      val nf = expectFailure(rNotFound)
      assertEquals(nf.code, ErrorCode.NotFound)
      assertEquals(nf.data.flatMap(_.hcursor.get[String]("kind").toOption), Some("event"))

      val un = expectFailure(rUnsup)
      assertEquals(un.code, ErrorCode.Unsupported)
      assertEquals(un.data.flatMap(_.hcursor.get[String]("feature").toOption), Some("deliveryMode"))
      assertEquals(un.data.flatMap(_.hcursor.get[String]("value").toOption), Some("poll"))

      assertEquals(expectFailure(rForbid).code, ErrorCode.Forbidden)
      assertEquals(expectFailure(rBadArgs).code, ErrorCode.InvalidParams)

      assertEquals(polled.events.map(_.eventId: String), List("evt-1"))
      assert(polled.events.forall(_.cursor.isEmpty)) // per-event cursor stripped!
      assertEquals(polled.cursor, Some("1"))
      assert(polled.hasMore)
      assert(!polled.truncated)

  test("events/stream validates preconditions before emitting, clamps heartbeatMs, and streams active/event/heartbeat/gap/error/terminated"):
    for
      notifs    <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      hbSeen    <- Deferred[IO, Unit]
      finalized <- Ref.of[IO, Boolean](false)

      pollOnly = McpEvent[EmptyArgs, OrderPayload]("poll.only", "Poll only", NonEmptyList.of(EventDeliveryMode.Poll)).build[IO]()
      streamEv = McpEvent[EmptyArgs, OrderPayload](
                   name = "order.stream",
                   description = "Order stream",
                   delivery = NonEmptyList.of(EventDeliveryMode.Push)
                 ).build[IO](
                   stream = Some { (_, _, _, _) =>
                     val itemStream: Stream[IO, EventStreamItem] =
                       (Stream.emit(EventStreamItem.Event(makeOccurrence(1).copy(cursor = Some("1")))) ++
                         Stream.eval(hbSeen.get).drain ++
                         Stream.emits(
                           List(
                             EventStreamItem.Gap(Some("10")),
                             EventStreamItem.Error(JsonRpcError(ErrorCode.InternalError, "transient upstream 503")),
                             EventStreamItem.Event(makeOccurrence(11).copy(cursor = Some("11"))),
                             EventStreamItem.Terminated(EventsError.forbidden("revoked"))
                           )
                         )).onFinalize(finalized.set(true))
                     IO.pure(StreamStart(Some("0"), truncated = false, itemStream))
                   }
                 )

      cfg = EventsServer.Config[IO](defaultHeartbeatMs = 50L, minHeartbeatMs = 20L, maxHeartbeatMs = 100L)
      srv <- EventsServer.create[IO](baseMcp, EventSet.of(pollOnly, streamEv), config = cfg)

      // Precondition errors emit ZERO notifications!
      errNotifs <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      e1 <- srv.handleEmitting(makeRequest(1L, EventsMethod.Stream, StreamEventsRequestParams("missing", validMeta).asJson), n => errNotifs.update(_ :+ n))
      e2 <- srv.handleEmitting(makeRequest(2L, EventsMethod.Stream, StreamEventsRequestParams("poll.only", validMeta).asJson), n => errNotifs.update(_ :+ n))
      preNotifs <- errNotifs.get

      // Full stream lifecycle with requested heartbeatMs = 5 (clamped up to minHeartbeatMs = 20)
      sink: NotificationSink[IO] = n =>
        notifs.updateAndGet(_ :+ n).flatMap { seen =>
          // A slow start can emit heartbeats before the first event: only one after it lets the stream go on.
          val afterEvent = seen.exists(m => (m.method: String) == (EventsMethod.Event: String))
          if afterEvent && (n.method: String) == (EventsMethod.Heartbeat: String) then hbSeen.complete(()).void else IO.unit
        }
      streamReq = makeRequest(
                    42L,
                    EventsMethod.Stream,
                    StreamEventsRequestParams("order.stream", validMeta, heartbeatMs = Some(5L)).asJson
                  )
      reply    <- srv.handleEmitting(streamReq, sink)
      emitted  <- notifs.get
      wasClean <- finalized.get
    yield
      assertEquals(expectFailure(e1).code, ErrorCode.NotFound)
      assertEquals(expectFailure(e2).code, ErrorCode.Unsupported)
      assertEquals(preNotifs, Nil)

      // Final reply is StreamEventsResult(42)
      val finalRes = expectSuccess(reply).as[StreamEventsResult].fold(fail("decode final", _), identity)
      assertEquals(finalRes.subscriptionId, RequestId.Num(42L))
      assert(wasClean)

      // Check notification order & shapes
      val methods = emitted.map(_.method: String)
      assertEquals(methods.head, EventsMethod.Active: String)
      assertEquals(methods.drop(1).find(_ != (EventsMethod.Heartbeat: String)), Some(EventsMethod.Event: String))
      assert(methods.contains(EventsMethod.Heartbeat: String))
      assert(methods.count(_ == (EventsMethod.Active: String)) == 2) // initial active + mid-stream gap active
      assert(methods.contains(EventsMethod.Error: String))
      assertEquals(methods.last, EventsMethod.Terminated: String)

      // Initial active carries clamped heartbeatMs = 20 and subscriptionId = 42
      val active0 = emitted.head.params.getOrElse(fail("active0")).as[EventsActiveNotificationParams].fold(fail("decode", _), identity)
      assertEquals(active0.heartbeatMs: Long, 20L)
      assertEquals(active0.cursor, Some("0"))
      assert(!active0.truncated)
      assertEquals(active0._meta.subscriptionId, RequestId.Num(42L))

      // Heartbeat carries cursor advanced by evt-1 ("1")
      val hbNotif = emitted
        .dropWhile(n => (n.method: String) != (EventsMethod.Event: String))
        .find(n => (n.method: String) == (EventsMethod.Heartbeat: String))
        .getOrElse(fail("missing hb"))
      val hb      = hbNotif.params.getOrElse(fail("hb params")).as[EventsHeartbeatNotificationParams].fold(fail("decode", _), identity)
      assertEquals(hb.cursor, Some("1"))
      assertEquals(hb._meta.subscriptionId, RequestId.Num(42L))

      // Mid-stream gap emits active(truncated = true, cursor = "10")
      val activeGap = emitted.filter(n => (n.method: String) == (EventsMethod.Active: String))(1)
      val gapParams = activeGap.params.getOrElse(fail("gap")).as[EventsActiveNotificationParams].fold(fail("decode", _), identity)
      assert(gapParams.truncated)
      assertEquals(gapParams.cursor, Some("10"))

      // Stream stayed open after Error and delivered evt-11 before Terminated
      val eventIds = emitted
        .filter(n => (n.method: String) == (EventsMethod.Event: String))
        .map(_.params.getOrElse(fail("ev")).as[EventNotificationParams].fold(fail("decode", _), _.eventId: String))
      assertEquals(eventIds, List("evt-1", "evt-11"))

      val term = emitted.last.params.getOrElse(fail("term")).as[EventsErrorNotificationParams].fold(fail("decode", _), identity)
      assertEquals(term.error.code, ErrorCode.Forbidden)

  test("events/stream enforces maxConcurrentStreamsPerPrincipal across forPrincipal and releases resources on cancellation"):
    for
      activeSeen <- Deferred[IO, Unit]
      cleanedUp  <- Deferred[IO, Unit]
      longEvent = McpEvent[EmptyArgs, OrderPayload](
                    name = "long.stream",
                    description = "Long stream",
                    delivery = NonEmptyList.of(EventDeliveryMode.Push)
                  ).build[IO](
                    stream = Some { (_, _, _, _) =>
                      val s = Stream.never[IO].onFinalize(cleanedUp.complete(()).void)
                      IO.pure(StreamStart(Some("0"), truncated = false, s))
                    }
                  )
      cfg = EventsServer.Config[IO](maxConcurrentStreamsPerPrincipal = Some(1))
      baseSrv <- EventsServer.create[IO](baseMcp, EventSet.of(longEvent), config = cfg)
      alice1   = baseSrv.forPrincipal(Some("alice"))
      alice2   = baseSrv.forPrincipal(Some("alice"))
      bob      = baseSrv.forPrincipal(Some("bob"))

      req1 = makeRequest(1L, EventsMethod.Stream, StreamEventsRequestParams("long.stream", validMeta).asJson)
      req2 = makeRequest(2L, EventsMethod.Stream, StreamEventsRequestParams("long.stream", validMeta).asJson)

      sink1: NotificationSink[IO] = _ => activeSeen.complete(()).void
      fiber1 <- alice1.handleEmitting(req1, sink1).start
      _      <- activeSeen.get

      // Second concurrent stream for alice hits ResourceExhausted with ZERO notifications emitted
      notifs2 <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      rejected <- alice2.handleEmitting(req2, n => notifs2.update(_ :+ n))
      n2       <- notifs2.get

      // Different principal (bob) is NOT blocked by alice's stream
      bobActive <- Deferred[IO, Unit]
      bobFiber  <- bob.handleEmitting(req2, _ => bobActive.complete(()).void).start
      _         <- bobActive.get
      _         <- bobFiber.cancel

      // Cancelling alice's first stream runs onFinalize and frees alice's stream slot!
      _ <- fiber1.cancel
      _ <- cleanedUp.get

      // Alice can open a new stream now
      reopened <- Deferred[IO, Unit]
      fiber3   <- alice2.handleEmitting(req2, _ => reopened.complete(()).void).start
      _        <- reopened.get
      _        <- fiber3.cancel
    yield
      val err = expectFailure(rejected)
      assertEquals(err.code, ErrorCode.ResourceExhausted)
      assertEquals(err.data.flatMap(_.hcursor.get[String]("limit").toOption), Some("streams"))
      assertEquals(err.data.flatMap(_.hcursor.get[Int]("max").toOption), Some(1))
      assertEquals(n2, Nil)

  test("events/subscribe and events/unsubscribe reject unauthenticated callers with Forbidden and delegate when authenticated"):
    for
      rng   <- SecureRandom.javaSecuritySecureRandom[IO]
      store <- WebhookStore.inMemory[IO]
      buf   <- ReplayBuffer.inMemory[IO]()
      transport = new WebhookTransport[IO]:
        def post(url: WebhookUrl, headers: List[(String, String)], body: Array[Byte]): IO[Either[WebhookErrorCategory, WebhookHttpResponse]] =
          IO.pure(Right(WebhookHttpResponse(200, """{"ok":true}""".getBytes(UTF_8))))
        def getWellKnown(origin: String): IO[Either[WebhookErrorCategory, WebhookHttpResponse]] =
          IO.pure(Right(WebhookHttpResponse(404, Array.emptyByteArray)))

      hookEv = McpEvent[OrderFilter, OrderPayload](
                 name = "order.created",
                 description = "Orders",
                 delivery = NonEmptyList.of(EventDeliveryMode.Webhook)
               ).fromBuffer[IO](
                 bufferFor = _ => IO.pure(buf),
                 authorize = Some((p, in) => IO.pure(p.contains("alice") && (in.region: String) == "us"))
               )
      pollOnly = McpEvent[EmptyArgs, OrderPayload]("poll.only", "Poll only", NonEmptyList.of(EventDeliveryMode.Poll)).build[IO]()
      dispCfg  = WebhookDispatcher.Config[IO](allowlist = _ => true, expirySweepIntervalMs = 0L)

      res <- WebhookDispatcher.resource[IO](store, transport, rng, dispCfg).use { disp =>
               val baseSrv = EventsServer[IO](baseMcp, EventSet.of(hookEv, pollOnly), webhookDispatcher = Some(disp))
               val alice   = baseSrv.forPrincipal(Some("alice"))
               val bob     = baseSrv.forPrincipal(Some("bob"))

               val subParams = SubscribeEventsRequestParams(
                 name = "order.created",
                 delivery = WebhookDelivery(hookUrl, secret),
                 _meta = validMeta,
                 arguments = Some(JsonObject("region" -> "us".asJson))
               )
               val unsubParams = UnsubscribeEventsRequestParams(
                 name = "order.created",
                 delivery = WebhookUnsubscribeDelivery((hookUrl: String).assume[Not[Empty]]),
                 _meta = validMeta,
                 arguments = Some(JsonObject("region" -> "us".asJson))
               )
               for
                 // Unauthenticated MUST fail with Forbidden (-32024)
                 unauthSub   <- baseSrv.handle(makeRequest(1L, EventsMethod.Subscribe, subParams.asJson))
                 unauthUnsub <- baseSrv.handle(makeRequest(2L, EventsMethod.Unsubscribe, unsubParams.asJson))
                 // Unknown event / unsupported delivery / unauthorized / invalid args
                 notFoundSub <- alice.handle(makeRequest(3L, EventsMethod.Subscribe, subParams.copy(name = "nope").asJson))
                 unsupSub    <- alice.handle(makeRequest(4L, EventsMethod.Subscribe, subParams.copy(name = "poll.only", arguments = None).asJson))
                 forbidSub   <- bob.handle(makeRequest(5L, EventsMethod.Subscribe, subParams.asJson))
                 badArgsSub  <- alice.handle(makeRequest(6L, EventsMethod.Subscribe, subParams.copy(arguments = Some(JsonObject("region" -> "".asJson))).asJson))
                 // Authenticated valid subscribe & unsubscribe
                 okSub       <- alice.handle(makeRequest(7L, EventsMethod.Subscribe, subParams.asJson))
                 okUnsub     <- alice.handle(makeRequest(8L, EventsMethod.Unsubscribe, unsubParams.asJson))
                 secondUnsub <- alice.handle(makeRequest(9L, EventsMethod.Unsubscribe, unsubParams.asJson))
               yield (unauthSub, unauthUnsub, notFoundSub, unsupSub, forbidSub, badArgsSub, okSub, okUnsub, secondUnsub)
             }
      (unauthSub, unauthUnsub, notFoundSub, unsupSub, forbidSub, badArgsSub, okSub, okUnsub, secondUnsub) = res
    yield
      assertEquals(expectFailure(unauthSub).code, ErrorCode.Forbidden)
      assertEquals(expectFailure(unauthUnsub).code, ErrorCode.Forbidden)
      assertEquals(expectFailure(notFoundSub).code, ErrorCode.NotFound)
      assertEquals(expectFailure(unsupSub).code, ErrorCode.Unsupported)
      assertEquals(expectFailure(forbidSub).code, ErrorCode.Forbidden)
      assertEquals(expectFailure(badArgsSub).code, ErrorCode.InvalidParams)

      val subResult = expectSuccess(okSub).as[SubscribeEventsResult].fold(fail("decode sub", _), identity)
      assert((subResult.id: String).startsWith("sub_"))
      assert(subResult.refreshBefore.isDefined)

      val unsubResult = expectSuccess(okUnsub).as[UnsubscribeEventsResult].fold(fail("decode unsub", _), identity)
      assertEquals(unsubResult.resultType, ResultType.Complete)

      assertEquals(expectFailure(secondUnsub).code, ErrorCode.NotFound)

  test("handleEmittingRecovering invokes OnUnhandled for unexpected exceptions and hides internals"):
    val explodingEvent = McpEvent[EmptyArgs, OrderPayload](
      name = "boom",
      description = "Explodes",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll)
    ).build[IO](
      poll = Some((_, _, _, _, _) => IO.raiseError(new RuntimeException("secret-db-password")))
    )
    val mcpErrEvent = McpEvent[EmptyArgs, OrderPayload](
      name = "typed.err",
      description = "Typed error",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll)
    ).build[IO](
      poll = Some((_, _, _, _, _) => IO.raiseError(McpException(EventsError.forbidden("denied"))))
    )

    for
      recorded <- Ref.of[IO, List[Throwable]](Nil)
      hook: OnUnhandled[IO] = (_, err) => recorded.update(_ :+ err)
      srv = EventsServer[IO](
              baseMcp,
              EventSet.of(explodingEvent, mcpErrEvent),
              config = EventsServer.Config[IO](onUnhandled = Some(hook))
            )
      rBoom  <- srv.handleEmittingRecovering(makeRequest(1L, EventsMethod.Poll, PollEventsRequestParams("boom", validMeta).asJson), NotificationSink.discard[IO])
      rTyped <- srv.handleEmittingRecovering(makeRequest(2L, EventsMethod.Poll, PollEventsRequestParams("typed.err", validMeta).asJson), NotificationSink.discard[IO])
      errs   <- recorded.get
    yield
      val boomErr = expectFailure(rBoom)
      assertEquals(boomErr.code, ErrorCode.InternalError)
      assert(!(boomErr.message: String).contains("secret-db-password"))
      assertEquals(errs.map(_.getMessage), List("secret-db-password"))

      val typedErr = expectFailure(rTyped)
      assertEquals(typedErr.code, ErrorCode.Forbidden)

  test("events/unsubscribe succeeds even after event type removal or access revocation, and validateArgs runs before authorize"):
    for
      rng   <- SecureRandom.javaSecuritySecureRandom[IO]
      store <- WebhookStore.inMemory[IO]
      buf   <- ReplayBuffer.inMemory[IO]()
      dyn   <- EventSet.dynamic[IO]()
      ev = McpEvent[OrderFilter, OrderPayload](
             name = "order.created",
             description = "Orders",
             delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Webhook)
           ).fromBuffer[IO](_ => IO.pure(buf))
             .withAuthorize((who, _) => IO.pure(who.contains("alice")))
      _ <- dyn.register(ev)
      transport = new WebhookTransport[IO]:
                    def post(url: WebhookUrl, headers: List[(String, String)], body: Array[Byte]) =
                      IO.pure(Right(WebhookHttpResponse(200, Array.emptyByteArray)))
                    def getWellKnown(origin: String) =
                      IO.pure(Right(WebhookHttpResponse(404, Array.emptyByteArray)))
      cfg = WebhookDispatcher.Config[IO](allowlist = _ => true, expirySweepIntervalMs = 0L)
      res <- WebhookDispatcher.resource[IO](store, transport, rng, cfg).use { disp =>
               val base = EventsServer[IO](baseMcp, dyn, webhookDispatcher = Some(disp))
               val alice = base.forPrincipal(Some("alice"))
               val bob   = base.forPrincipal(Some("bob"))
               val delivery = WebhookDelivery("https://hooks.example.com/cb", secret)
               val subParams = SubscribeEventsRequestParams(
                 name = "order.created",
                 delivery = delivery,
                 _meta = validMeta,
                 arguments = Some(JsonObject("region" -> "us".asJson))
               )
               val unsubParams = UnsubscribeEventsRequestParams(
                 name = "order.created",
                 delivery = WebhookUnsubscribeDelivery("https://hooks.example.com/cb"),
                 _meta = validMeta,
                 arguments = Some(JsonObject("region" -> "us".asJson))
               )
               for
                 // Invalid args for unauthorized principal MUST yield InvalidParams (-32602), not Forbidden (-32024)
                 badArgsPoll <- bob.handle(
                                  makeRequest(
                                    1L,
                                    EventsMethod.Poll,
                                    PollEventsRequestParams("order.created", validMeta, arguments = Some(JsonObject("region" -> "".asJson))).asJson
                                  )
                                )
                 // Subscribe as alice, then remove event type from catalog -> alice can still unsubscribe
                 subRes <- alice.handle(makeRequest(2L, EventsMethod.Subscribe, subParams.asJson))
                 _      <- dyn.remove("order.created")
                 unsub  <- alice.handle(makeRequest(3L, EventsMethod.Unsubscribe, unsubParams.asJson))
               yield (badArgsPoll, subRes, unsub)
             }
      (badArgsPoll, subRes, unsub) = res
    yield
      assertEquals(expectFailure(badArgsPoll).code, ErrorCode.InvalidParams)
      assert(expectSuccess(subRes).hcursor.get[String]("id").isRight)
      assertEquals(
        expectSuccess(unsub).as[UnsubscribeEventsResult],
        Right(UnsubscribeEventsResult())
      )

  test("EventProvider.filter hides unauthorized events from events/list (without cursor leaks) and lookup, preserving DynamicEventSet listChanged"):
    val secret1 = McpEvent[EmptyArgs, OrderPayload]("a.secret", "Secret 1", NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push)).build[IO](
      poll = Some((_, _, _, _, _) => IO.pure(PollOutcome(Nil, Some("0"), truncated = false, hasMore = false, 1000L)))
    )
    val public1 = McpEvent[EmptyArgs, OrderPayload]("b.public", "Public 1", NonEmptyList.of(EventDeliveryMode.Poll)).build[IO](
      poll = Some((_, _, _, _, _) => IO.pure(PollOutcome(Nil, Some("0"), truncated = false, hasMore = false, 1000L)))
    )
    val secret2 = McpEvent[EmptyArgs, OrderPayload]("c.secret", "Secret 2", NonEmptyList.of(EventDeliveryMode.Poll)).build[IO]()
    val public2 = McpEvent[EmptyArgs, OrderPayload]("d.public", "Public 2", NonEmptyList.of(EventDeliveryMode.Poll)).build[IO]()

    val staticProvider = new EventSet[IO](List(secret1, public1, secret2, public2), pageSize = 1)
    val filteredStatic = staticProvider.filter(e => (e.name: String).endsWith(".public"))
    val srv            = EventsServer[IO](baseMcp, staticProvider).withProvider(filteredStatic)

    for
      // Pagination over filtered provider returns ONLY public events and NEVER leaks secret event names in nextCursor
      p1      <- srv.handle(makeRequest(1L, EventsMethod.ListEvents, ListEventsRequestParams(validMeta).asJson))
      res1     = expectSuccess(p1).as[ListEventsResult].fold(fail("decode p1", _), identity)
      p2      <- srv.handle(makeRequest(2L, EventsMethod.ListEvents, ListEventsRequestParams(validMeta, res1.nextCursor).asJson))
      res2     = expectSuccess(p2).as[ListEventsResult].fold(fail("decode p2", _), identity)
      // Direct find / poll / stream for hidden event returns NotFound (with 0 stream notifications)
      foundSec <- filteredStatic.find("a.secret")
      foundPub <- filteredStatic.find("b.public")
      allFilt  <- filteredStatic.allEvents
      pollSec  <- srv.handle(makeRequest(3L, EventsMethod.Poll, PollEventsRequestParams("a.secret", validMeta).asJson))
      pollPub  <- srv.handle(makeRequest(4L, EventsMethod.Poll, PollEventsRequestParams("b.public", validMeta).asJson))
      notifs   <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      strmSec  <- srv.handleEmitting(makeRequest(5L, EventsMethod.Stream, StreamEventsRequestParams("a.secret", validMeta).asJson), n => notifs.update(_ :+ n))
      strmN    <- notifs.get
      // Filtered DynamicEventSet preserves supportsListChanged and subscribeListChanged
      dyn      <- EventSet.dynamic[IO](List(secret1, public1), pageSize = 2)
      filtDyn   = dyn.filter(e => (e.name: String).endsWith(".public"))
      dynSrv   <- EventsServer.create[IO](baseMcp, dyn)
      scopedSrv = dynSrv.withProvider(filtDyn)
      disc     <- scopedSrv.handle(makeRequest(6L, Method.Discover.wire.assume[Not[Empty]], DiscoverParams(validMeta).asJson))
      discRes   = expectSuccess(disc).as[DiscoverResult].fold(fail("decode discover", _), identity)
      ackSeen  <- Deferred[IO, Unit]
      chgSeen  <- Deferred[IO, Unit]
      listenReq = makeRequest(
                    7L,
                    Method.SubscriptionsListen.wire.assume[Not[Empty]],
                    SubscriptionsListenParams(SubscriptionFilter(eventsListChanged = Some(true)), validMeta).asJson
                  )
      fiber <- scopedSrv
                 .handleEmitting(
                   listenReq,
                   n =>
                     if (n.method: String) == Method.SubscriptionsAcknowledged.wire then ackSeen.complete(()).void
                     else if (n.method: String) == (EventsMethod.ListChanged: String) then chgSeen.complete(()).void
                     else IO.unit
                 )
                 .start
      _ <- ackSeen.get
      _ <- dyn.register(public2)
      _ <- chgSeen.get
      _ <- fiber.cancel
      dynList <- scopedSrv.handle(makeRequest(8L, EventsMethod.ListEvents, ListEventsRequestParams(validMeta).asJson))
      dynRes   = expectSuccess(dynList).as[ListEventsResult].fold(fail("decode dyn list", _), identity)
    yield
      assertEquals(res1.events.map(_.name: String), List("b.public"))
      assertEquals(res1.nextCursor.map(c => c: String), Some("b.public"))
      assertEquals(res2.events.map(_.name: String), List("d.public"))
      assertEquals(res2.nextCursor, None)
      assertEquals(foundSec, None)
      assert(foundPub.isDefined)
      assertEquals(allFilt.map(_.name: String), List("b.public", "d.public"))
      assertEquals(expectFailure(pollSec).code, ErrorCode.NotFound)
      assert(pollPub.exists(_.isInstanceOf[JsonRpcMessage.Success]))
      assertEquals(expectFailure(strmSec).code, ErrorCode.NotFound)
      assertEquals(strmN, Nil)
      assert(EventsExtension.serverSupportsListChanged(discRes.capabilities))
      assertEquals(dynRes.events.map(_.name: String), List("b.public", "d.public"))

  test("EventsServer.withProvider preserves shared streamLimiter, principal, underlying, webhookDispatcher, and config"):
    for
      activeSeen <- Deferred[IO, Unit]
      cleanedUp  <- Deferred[IO, Unit]
      evA = McpEvent[EmptyArgs, OrderPayload](
              name = "ev.a",
              description = "Event A",
              delivery = NonEmptyList.of(EventDeliveryMode.Push)
            ).build[IO](
              stream = Some { (_, _, _, _) =>
                val s = Stream.never[IO].onFinalize(cleanedUp.complete(()).void)
                IO.pure(StreamStart(Some("0"), truncated = false, s))
              }
            )
      evB = McpEvent[EmptyArgs, OrderPayload](
              name = "ev.b",
              description = "Event B",
              delivery = NonEmptyList.of(EventDeliveryMode.Push)
            ).build[IO](
              stream = Some { (_, _, _, _) =>
                IO.pure(StreamStart(Some("0"), truncated = false, Stream.never[IO]))
              }
            )
      provider = EventSet.of(evA, evB)
      cfg      = EventsServer.Config[IO](maxConcurrentStreamsPerPrincipal = Some(1))
      baseSrv <- EventsServer.create[IO](baseMcp, provider, config = cfg)

      // Per-request views created via forPrincipal(...).withProvider(...) share the exact same streamLimiter
      aliceView1 = baseSrv.forPrincipal(Some("https://idp.example alice")).withProvider(provider.filter(e => (e.name: String) == "ev.a"))
      aliceView2 = baseSrv.forPrincipal(Some("https://idp.example alice")).withProvider(provider.filter(e => (e.name: String) == "ev.b"))
      bobView    = baseSrv.forPrincipal(Some("https://idp.example bob")).withProvider(provider.filter(e => (e.name: String) == "ev.b"))

      reqA = makeRequest(1L, EventsMethod.Stream, StreamEventsRequestParams("ev.a", validMeta).asJson)
      reqB = makeRequest(2L, EventsMethod.Stream, StreamEventsRequestParams("ev.b", validMeta).asJson)

      fiber1 <- aliceView1.handleEmitting(reqA, _ => activeSeen.complete(()).void).start
      _      <- activeSeen.get

      // aliceView1 cannot see ev.b (filtered out)
      hiddenB <- aliceView1.handle(reqB)
      // aliceView2 CAN see ev.b, but shares alice's streamLimiter slot -> ResourceExhausted!
      quotaHit <- aliceView2.handle(reqB)

      // bobView has a separate principal slot -> allowed!
      bobActive <- Deferred[IO, Unit]
      bobFiber  <- bobView.handleEmitting(reqB, _ => bobActive.complete(()).void).start
      _         <- bobActive.get
      _         <- bobFiber.cancel

      // Cancelling aliceView1's stream frees the shared slot for aliceView2
      _ <- fiber1.cancel
      _ <- cleanedUp.get
      reopened <- Deferred[IO, Unit]
      fiber2   <- aliceView2.handleEmitting(reqB, _ => reopened.complete(()).void).start
      _        <- reopened.get
      _        <- fiber2.cancel
    yield
      assertEquals(aliceView1.principal, Some("https://idp.example alice"))
      assertEquals(aliceView1.underlying, baseMcp)
      assertEquals(aliceView1.config, cfg)
      assertEquals(expectFailure(hiddenB).code, ErrorCode.NotFound)
      assertEquals(expectFailure(quotaHit).code, ErrorCode.ResourceExhausted)
