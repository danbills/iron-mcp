package ironmcp
package events

import cats.ApplicativeThrow
import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref, Resource}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.Stream
import io.circe.*
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.client.{ClientTransport, McpClientError}
import ironmcp.protocol.*
import ironmcp.server.{NotificationSink, ServerHandler}
import ironmcp.transport.{Stdio, Wire}
import munit.CatsEffectSuite

import scala.collection.immutable.ListMap
import scala.concurrent.duration.*

class EventsClientSuite extends CatsEffectSuite:

  private val sampleTs: Iso8601Timestamp = "2026-12-17T12:00:00Z"

  private val sampleSecret: WebhookSecret =
    WebhookSecret.fromBytes(Array.tabulate[Byte](32)(i => (i + 1).toByte)).fold(e => fail(e), identity)

  private val sampleWebhookUrl: WebhookUrl =
    WebhookUrl.parse("https://hooks.example.com/mcp/events").fold(e => fail(e), identity)

  private def stubServer(
      onRequest: (JsonRpcMessage.Request, NotificationSink[IO]) => IO[Option[JsonRpcMessage]],
      onNotification: JsonRpcMessage.Notification => IO[Unit] = _ => IO.unit
  ): ServerHandler[IO] = new ServerHandler[IO]:
    def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] =
      handleEmitting(message, NotificationSink.discard[IO])

    override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
      message match
        case req: JsonRpcMessage.Request        => onRequest(req, emit)
        case notif: JsonRpcMessage.Notification => onNotification(notif).as(None)
        case _                                  => IO.pure(None)

    def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
      handle(message)

    override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
        ApplicativeThrow[IO]
    ): IO[Option[JsonRpcMessage]] =
      handleEmitting(message, emit)

  private def stdioClient(
      server: ServerHandler[IO],
      onWireSent: String => IO[Unit] = _ => IO.unit,
      onOtherNotification: JsonRpcMessage.Notification => IO[Unit] = _ => IO.unit
  ): Resource[IO, EventsClient[IO]] =
    for
      clientToServer <- Resource.eval(Queue.unbounded[IO, Option[String]])
      _              <- Resource.onFinalize(clientToServer.offer(None))
      serverOut       = Stream.fromQueueNoneTerminated(clientToServer).through(Stdio.pipe(server))
      sendLine        = (line: String) => onWireSent(line) *> clientToServer.offer(Some(line))
      client         <- EventsClient.lines[IO](serverOut, sendLine, onNotification = Some(onOtherNotification))
    yield client

  private def mkEventType(name: NonEmptyString, props: List[(String, Json)] = Nil): EventType =
    EventType(
      name = name,
      description = s"Event $name",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push, EventDeliveryMode.Webhook),
      inputSchema = ObjectSchema(properties = ListMap.from(props)),
      payloadSchema = JsonObject("type" -> Json.fromString("object"))
    )

  private def mkOccurrence(
      id: NonEmptyString,
      name: NonEmptyString = "alerts",
      data: JsonObject = JsonObject("msg" -> Json.fromString("hello")),
      cursor: Option[String] = None
  ): EventOccurrence =
    EventOccurrence(id, name, sampleTs, data, cursor)

  private def notifMsg[P: Encoder.AsObject](method: NonEmptyString, params: P): JsonRpcMessage.Notification =
    new JsonRpcMessage.Notification(method, Some(Json.fromJsonObject(Encoder.AsObject[P].encodeObject(params))))

  private def hasEventsClientCap(req: JsonRpcMessage.Request): Boolean =
    req.params
      .flatMap(_.hcursor.downField("_meta").as[RequestMeta].toOption)
      .exists(meta => EventsExtension.clientSupports(meta.clientCapabilities))

  // ---------------------------------------------------------------------------
  // 1. Capabilities & RequestMeta
  // ---------------------------------------------------------------------------

  test("discover and every events/* request attach io.modelcontextprotocol/events in RequestMeta"):
    for
      seenRequests <- Ref.of[IO, List[(String, Boolean)]](Nil)
      server = stubServer { (req, emit) =>
                 val m: String = req.method
                 seenRequests.update(_ :+ (m, hasEventsClientCap(req))) *> (m match
                   case "server/discover" =>
                     val caps = ServerCapabilities(
                       extensions = Some(Map(EventsExtension.serverExtension(EventsCapability(listChanged = Some(true)))))
                     )
                     val res = DiscoverResult(
                       supportedVersions = List(LatestProtocolVersion),
                       capabilities = caps,
                       ttlMs = 1000L,
                       cacheScope = CacheScope.`private`
                     )
                     IO.pure(Some(JsonRpcMessage.Success(req.id, res.asJson)))
                   case "events/list" =>
                     IO.pure(Some(JsonRpcMessage.Success(req.id, ListEventsResult(Nil).asJson)))
                   case "events/poll" =>
                     val res = PollEventsResult(Nil, Some("c0"), truncated = false, hasMore = false, nextPollMs = 100L)
                     IO.pure(Some(JsonRpcMessage.Success(req.id, res.asJson)))
                   case "events/stream" =>
                     val meta = EventStreamMeta(req.id)
                     emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 100L, meta))) *>
                       emit(
                         notifMsg(
                           EventsMethod.Terminated,
                           EventsErrorNotificationParams(EventsError.notFound(Some(NotFoundKind.Event), "done"), meta)
                         )
                       ) *>
                       IO.pure(Some(JsonRpcMessage.Success(req.id, StreamEventsResult(req.id).asJson)))
                   case "events/subscribe" =>
                     val res = SubscribeEventsResult("sub_1", None, Some("c0"), truncated = false)
                     IO.pure(Some(JsonRpcMessage.Success(req.id, res.asJson)))
                   case "events/unsubscribe" =>
                     IO.pure(Some(JsonRpcMessage.Success(req.id, UnsubscribeEventsResult().asJson)))
                   case other =>
                     IO.pure(Some(JsonRpcMessage.Failure(Some(req.id), JsonRpcError(ErrorCode.MethodNotFound, s"unknown $other".assume[Not[Empty]]))))
                 )
               }
      client    <- EventsClient.inProcess[IO](server)
      disc      <- client.discover
      _         <- client.listEvents()
      _         <- client.poll("alerts")
      _         <- client.stream("alerts").compile.drain
      _         <- client.subscribe("alerts", delivery = WebhookDelivery(sampleWebhookUrl, sampleSecret))
      _         <- client.unsubscribe("alerts", url = sampleWebhookUrl)
      recorded  <- seenRequests.get
    yield
      assert(client.supportsEvents(disc.capabilities))
      assert(client.supportsListChanged(disc.capabilities))
      assert(!EventsClient.supportsEvents(ServerCapabilities()))
      assert(!EventsClient.supportsListChanged(ServerCapabilities(extensions = Some(Map(EventsExtension.serverExtension())))))
      assert(!EventsClient.supportsListChanged(ServerCapabilities(extensions = Some(Map(EventsExtension.serverExtension(EventsCapability(Some(false))))))))
      assertEquals(
        recorded,
        List(
          ("server/discover", true),
          ("events/list", true),
          ("events/poll", true),
          ("events/stream", true),
          ("events/subscribe", true),
          ("events/unsubscribe", true)
        )
      )

  // ---------------------------------------------------------------------------
  // 2. listEvents pagination & x-mcp-header validation/exclusion
  // ---------------------------------------------------------------------------

  test("listAllEvents paginates across pages and excludes event types with invalid x-mcp-header annotations"):
    val validScalars = mkEventType(
      "valid.scalars",
      List(
        "region"   -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> "Region".asJson),
        "priority" -> Json.obj("type" -> "integer".asJson, "x-mcp-header" -> "Priority".asJson),
        "ratio"    -> Json.obj("type" -> "number".asJson, "x-mcp-header" -> "Ratio".asJson),
        "urgent"   -> Json.obj("type" -> "boolean".asJson, "x-mcp-header" -> "Urgent".asJson),
        "tenant"   -> Json.obj("type" -> Json.arr("string".asJson, "null".asJson), "x-mcp-header" -> "Tenant-Id".asJson),
        "severity" -> Json.obj("enum" -> Json.arr("P1".asJson, "P2".asJson), "x-mcp-header" -> "Severity".asJson)
      )
    )
    val validPlain = mkEventType("valid.plain")

    val invalidNonString = mkEventType("bad.non_string", List("a" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> 42.asJson)))
    val invalidEmpty     = mkEventType("bad.empty", List("a" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> "".asJson)))
    val invalidToken     = mkEventType("bad.token", List("a" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> "Bad Header".asJson)))
    val invalidReserved1 = mkEventType("bad.reserved_name", List("a" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> "Mcp-Name".asJson)))
    val invalidReserved2 = mkEventType("bad.reserved_prefix", List("a" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> "mcp-param-region".asJson)))
    val invalidDuplicate = mkEventType(
      "bad.dup",
      List(
        "a" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> "Region".asJson),
        "b" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> "region".asJson)
      )
    )
    val invalidObject = mkEventType("bad.object", List("a" -> Json.obj("type" -> "object".asJson, "x-mcp-header" -> "Filter".asJson)))
    val invalidArray  = mkEventType("bad.array", List("a" -> Json.obj("type" -> "array".asJson, "x-mcp-header" -> "Tags".asJson)))
    val invalidNull   = mkEventType("bad.null", List("a" -> Json.obj("type" -> "null".asJson, "x-mcp-header" -> "Empty".asJson)))
    val invalidUnion  = mkEventType("bad.union", List("a" -> Json.obj("type" -> Json.arr("string".asJson, "object".asJson), "x-mcp-header" -> "Mix".asJson)))

    val page1 = List(validScalars, invalidNonString, invalidEmpty, invalidToken, invalidReserved1, invalidReserved2)
    val page2 = List(invalidDuplicate, invalidObject, invalidArray, invalidNull, invalidUnion, validPlain)

    val server = stubServer { (req, _) =>
      val params = req.params.flatMap(_.as[ListEventsRequestParams].toOption)
      val cursor = params.flatMap(_.cursor).map(c => c: String)
      val res = cursor match
        case None         => ListEventsResult(page1, nextCursor = Some("p2"))
        case Some("p2")   => ListEventsResult(page2, nextCursor = None)
        case Some(_)      => ListEventsResult(Nil, nextCursor = None)
      IO.pure(Some(JsonRpcMessage.Success(req.id, res.asJson)))
    }

    for
      warnings <- Ref.of[IO, List[(String, String)]](Nil)
      client   <- EventsClient.inProcess[IO](server)
      events   <- client.listAllEvents(onInvalidEventType = (ev, reason) => warnings.update(_ :+ ((ev.name: String), reason)))
      warned   <- warnings.get
    yield
      assertEquals(events.map(_.name: String), List("valid.scalars", "valid.plain"))
      assertEquals(
        warned.map(_._1),
        List(
          "bad.non_string",
          "bad.empty",
          "bad.token",
          "bad.reserved_name",
          "bad.reserved_prefix",
          "bad.dup",
          "bad.object",
          "bad.array",
          "bad.null",
          "bad.union"
        )
      )
      assert(warned.forall(_._2.nonEmpty))

  // ---------------------------------------------------------------------------
  // 3. poll & pollStream (hasMore immediate re-poll, minPollFloorMs, truncated)
  // ---------------------------------------------------------------------------

  test("pollStream re-polls immediately when hasMore=true, enforces minPollFloorMs when hasMore=false, and invokes onTruncated"):
    for
      callCount      <- Ref.of[IO, Int](0)
      seenCursors    <- Ref.of[IO, List[Option[String]]](Nil)
      truncatedMarks <- Ref.of[IO, List[Option[String]]](Nil)
      server = stubServer { (req, _) =>
                 val params = req.params
                   .flatMap(_.as[PollEventsRequestParams].toOption)
                   .getOrElse(fail("failed to decode PollEventsRequestParams"))
                 seenCursors.update(_ :+ params.cursor) *>
                   callCount.updateAndGet(_ + 1).map {
                     case 1 =>
                       // Bootstrap poll: empty events, nextPollMs=0 -> MUST sleep minPollFloorMs (40ms)
                       val res = PollEventsResult(Nil, Some("c0"), truncated = false, hasMore = false, nextPollMs = 0L)
                       Some(JsonRpcMessage.Success(req.id, res.asJson))
                     case 2 =>
                       // Gap occurred (truncated=true) AND hasMore=true with huge nextPollMs=60000 -> MUST re-poll immediately!
                       val res = PollEventsResult(
                         List(mkOccurrence("e1")),
                         Some("c1"),
                         truncated = true,
                         hasMore = true,
                         nextPollMs = 60000L
                       )
                       Some(JsonRpcMessage.Success(req.id, res.asJson))
                     case 3 =>
                       // Immediate follow-up poll from hasMore=true
                       val res = PollEventsResult(
                         List(mkOccurrence("e2"), mkOccurrence("e3")),
                         Some("c3"),
                         truncated = false,
                         hasMore = false,
                         nextPollMs = 50L
                       )
                       Some(JsonRpcMessage.Success(req.id, res.asJson))
                     case _ =>
                       val res = PollEventsResult(
                         List(mkOccurrence("e4")),
                         Some("c4"),
                         truncated = false,
                         hasMore = false,
                         nextPollMs = 50L
                       )
                       Some(JsonRpcMessage.Success(req.id, res.asJson))
                   }
               }
      client  <- EventsClient.inProcess[IO](server)
      start   <- IO.monotonic
      events  <- client
                   .pollStream(
                     name = "alerts",
                     initialCursor = None,
                     minPollFloorMs = 40L,
                     onTruncated = c => truncatedMarks.update(_ :+ c)
                   )
                   .take(4)
                   .compile
                   .toList
      elapsed <- IO.monotonic.map(_ - start)
      cursors <- seenCursors.get
      gaps    <- truncatedMarks.get
    yield
      assertEquals(events.map(_.eventId: String), List("e1", "e2", "e3", "e4"))
      assertEquals(cursors, List(None, Some("c0"), Some("c1"), Some("c3")))
      assertEquals(gaps, List(Some("c1")))
      // Must wait at least minPollFloorMs (40ms) + nextPollMs (50ms) = 90ms, but NEVER 60000ms!
      assert(elapsed >= 80.millis, s"expected floor + nextPollMs wait >= 80ms, got $elapsed")
      assert(elapsed < 5.seconds, s"hasMore=true should have ignored 60000ms nextPollMs, got $elapsed")

  // ---------------------------------------------------------------------------
  // 4. stream lifecycle: active -> event -> heartbeat -> mid-stream active(truncated) -> error -> terminated
  // ---------------------------------------------------------------------------

  test("stream delivers active, event, heartbeat, mid-stream active(truncated), error (stays open), and terminated incrementally"):
    def runLifecycleTest(useStdio: Boolean): IO[Unit] =
      for
        serverPush   <- Queue.unbounded[IO, Option[EventStreamMeta => JsonRpcMessage.Notification]]
        otherNotifs  <- Ref.of[IO, List[String]](Nil)
        server = stubServer { (req, emit) =>
                   val meta      = EventStreamMeta(req.id)
                   val wrongMeta = EventStreamMeta(RequestId.Text("other-sub"))
                   val active = notifMsg(
                     EventsMethod.Active,
                     EventsActiveNotificationParams(Some("c0"), truncated = false, heartbeatMs = 5000L, meta)
                   )
                   // Emit active, an unrelated notification that must be filtered out, then drive from queue
                   emit(active) *>
                     emit(
                       notifMsg(
                         EventsMethod.Heartbeat,
                         EventsHeartbeatNotificationParams(Some("wrong"), wrongMeta)
                       )
                     ) *>
                     Stream
                       .fromQueueNoneTerminated(serverPush)
                       .evalMap(build => emit(build(meta)))
                       .compile
                       .drain
                       .as(Some(JsonRpcMessage.Success(req.id, StreamEventsResult(req.id).asJson)))
                 }
        clientRes =
          if useStdio then stdioClient(server, onOtherNotification = n => otherNotifs.update(_ :+ (n.method: String)))
          else Resource.eval(EventsClient.inProcess[IO](server, onNotification = Some(n => otherNotifs.update(_ :+ (n.method: String)))))
        received <- clientRes.use { client =>
                      // Consume incrementally while pushing each next notification ONLY after receiving the prior one
                      for
                        outQueue <- Queue.unbounded[IO, Option[EventStreamNotification]]
                        consumer <- client
                                      .stream("alerts", heartbeatMs = Some(5000L))
                                      .evalMap(n => outQueue.offer(Some(n)))
                                      .onFinalize(outQueue.offer(None))
                                      .compile
                                      .drain
                                      .start
                        n1 <- outQueue.take.timeout(5.seconds)
                        _   = assert(n1.exists(_.isInstanceOf[EventStreamNotification.Active]), s"expected Active, got $n1")
                        // Push event 1 after Active was received — proves incremental streaming, no buffering!
                        _ <- serverPush.offer(Some(meta =>
                               notifMsg(
                                 EventsMethod.Event,
                                 EventNotificationParams.fromOccurrence(mkOccurrence("e1", cursor = Some("c1")), meta)
                               )
                             ))
                        n2 <- outQueue.take.timeout(5.seconds)
                        // Push heartbeat
                        _ <- serverPush.offer(Some(meta =>
                               notifMsg(EventsMethod.Heartbeat, EventsHeartbeatNotificationParams(Some("c2"), meta))
                             ))
                        n3 <- outQueue.take.timeout(5.seconds)
                        // Push mid-stream active(truncated=true)
                        _ <- serverPush.offer(Some(meta =>
                               notifMsg(
                                 EventsMethod.Active,
                                 EventsActiveNotificationParams(Some("c5"), truncated = true, heartbeatMs = 5000L, meta)
                               )
                             ))
                        n4 <- outQueue.take.timeout(5.seconds)
                        // Push recoverable error — stream MUST stay open
                        _ <- serverPush.offer(Some(meta =>
                               notifMsg(
                                 EventsMethod.Error,
                                 EventsErrorNotificationParams(JsonRpcError(ErrorCode.InternalError, "upstream 503"), meta)
                               )
                             ))
                        n5 <- outQueue.take.timeout(5.seconds)
                        // Push event 2 after error — proves stream stayed open!
                        _ <- serverPush.offer(Some(meta =>
                               notifMsg(
                                 EventsMethod.Event,
                                 EventNotificationParams.fromOccurrence(mkOccurrence("e2", cursor = Some("c6")), meta)
                               )
                             ))
                        n6 <- outQueue.take.timeout(5.seconds)
                        // Push terminated and close server push
                        _ <- serverPush.offer(Some(meta =>
                               notifMsg(
                                 EventsMethod.Terminated,
                                 EventsErrorNotificationParams(EventsError.forbidden("revoked"), meta)
                               )
                             ))
                        _  <- serverPush.offer(None)
                        n7 <- outQueue.take.timeout(5.seconds)
                        n8 <- outQueue.take.timeout(5.seconds)
                        _  <- consumer.joinWithNever.timeout(5.seconds)
                      yield List(n1, n2, n3, n4, n5, n6, n7, n8)
                    }
        ignored <- otherNotifs.get
      yield
        assertEquals(received.last, None)
        val items = received.flatten
        assertEquals(items.length, 7)
        items match
          case List(
                EventStreamNotification.Active(a1),
                EventStreamNotification.Event(e1),
                EventStreamNotification.Heartbeat(hb),
                EventStreamNotification.Active(a2),
                EventStreamNotification.Error(err),
                EventStreamNotification.Event(e2),
                EventStreamNotification.Terminated(term)
              ) =>
            assertEquals(a1.cursor, Some("c0"))
            assertEquals(a1.truncated, false)
            assertEquals(e1.eventId: String, "e1")
            assertEquals(e1.cursor, Some("c1"))
            assertEquals(hb.cursor, Some("c2"))
            assertEquals(a2.cursor, Some("c5"))
            assertEquals(a2.truncated, true)
            assertEquals(err.error.code, ErrorCode.InternalError)
            assertEquals(e2.eventId: String, "e2")
            assertEquals(term.error.code, ErrorCode.Forbidden)
          case other =>
            fail(s"unexpected notification sequence: $other")
        assertEquals(ignored, List("notifications/events/heartbeat"))

    runLifecycleTest(useStdio = false) *> runLifecycleTest(useStdio = true)

  test("stream terminates cleanly on Terminated even if server omits StreamEventsResult"):
    val server = stubServer { (req, emit) =>
      val meta = EventStreamMeta(req.id)
      emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 5000L, meta))) *>
        emit(notifMsg(EventsMethod.Terminated, EventsErrorNotificationParams(EventsError.notFound(Some(NotFoundKind.Event), "removed"), meta))) *>
        IO.pure(None) // Server closes without final result
    }
    for
      client <- EventsClient.inProcess[IO](server)
      items  <- client.stream("alerts").compile.toList.timeout(5.seconds)
    yield
      assertEquals(items.length, 2)
      assert(items.head.isInstanceOf[EventStreamNotification.Active])
      assert(items.last.isInstanceOf[EventStreamNotification.Terminated])

  test("two concurrent streams over Stdio.pipe demultiplex notifications strictly by subscriptionId"):
    val server = stubServer { (req, emit) =>
      val meta = EventStreamMeta(req.id)
      val name = req.params.flatMap(_.hcursor.get[String]("name").toOption).getOrElse("unknown")
      val evName: NonEmptyString = name.refineEither[Not[Empty]].fold(_ => "unknown", identity)
      val evId: NonEmptyString   = s"ev-$name".refineEither[Not[Empty]].fold(_ => "ev", identity)
      emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some(s"$name-0"), false, 5000L, meta))) *>
        IO.sleep(15.millis) *>
        emit(notifMsg(EventsMethod.Event, EventNotificationParams.fromOccurrence(mkOccurrence(evId, name = evName, cursor = Some(s"$name-1")), meta))) *>
        emit(notifMsg(EventsMethod.Terminated, EventsErrorNotificationParams(EventsError.notFound(Some(NotFoundKind.Event), "done"), meta))) *>
        IO.pure(Some(JsonRpcMessage.Success(req.id, StreamEventsResult(req.id).asJson)))
    }
    stdioClient(server).use { client =>
      (client.stream("alpha").compile.toList, client.stream("beta").compile.toList).parTupled.map { (a, b) =>
        val aEvents = a.collect { case EventStreamNotification.Event(e) => e.name: String }
        val bEvents = b.collect { case EventStreamNotification.Event(e) => e.name: String }
        assertEquals(aEvents, List("alpha"))
        assertEquals(bEvents, List("beta"))
      }
    }

  // ---------------------------------------------------------------------------
  // 5. Liveness watchdog (3 * heartbeatMs)
  // ---------------------------------------------------------------------------

  test("liveness watchdog fails with StreamStalledException after 3 * heartbeatMs silence and cancels server"):
    for
      serverCanceled <- Deferred[IO, Unit]
      server = stubServer { (req, emit) =>
                 val meta = EventStreamMeta(req.id)
                 val work =
                   emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 25L, meta))) *>
                     IO.never[Option[JsonRpcMessage]]
                 work.onCancel(serverCanceled.complete(()).void)
               }
      client  <- EventsClient.inProcess[IO](server)
      start   <- IO.monotonic
      outcome <- client.stream("alerts").compile.toList.attempt.timeout(5.seconds)
      elapsed <- IO.monotonic.map(_ - start)
      _       <- serverCanceled.get.timeout(5.seconds)
    yield
      outcome match
        case Left(StreamStalledException(_, hbMs)) =>
          assertEquals(hbMs: Long, 25L)
        case other =>
          fail(s"expected StreamStalledException, got $other")
      assert(elapsed >= 60.millis, s"expected watchdog >= 60ms (~75ms), got $elapsed")
      assert(elapsed < 2.seconds, s"watchdog took too long: $elapsed")

  test("heartbeats within 3 * heartbeatMs reset the liveness watchdog"):
    val server = stubServer { (req, emit) =>
      val meta = EventStreamMeta(req.id)
      // heartbeatMs = 35ms -> watchdog = 105ms; emit 4 heartbeats spaced 30ms apart (120ms total > 105ms!)
      emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 35L, meta))) *>
        (1 to 4).toList.traverse_ { i =>
          IO.sleep(30.millis) *>
            emit(notifMsg(EventsMethod.Heartbeat, EventsHeartbeatNotificationParams(Some(s"c$i"), meta)))
        } *>
        emit(notifMsg(EventsMethod.Terminated, EventsErrorNotificationParams(EventsError.notFound(Some(NotFoundKind.Event), "done"), meta))) *>
        IO.pure(Some(JsonRpcMessage.Success(req.id, StreamEventsResult(req.id).asJson)))
    }
    for
      client <- EventsClient.inProcess[IO](server)
      items  <- client.stream("alerts").compile.toList.timeout(5.seconds)
    yield
      val heartbeats = items.collect { case EventStreamNotification.Heartbeat(h) => h.cursor }
      assertEquals(heartbeats, List(Some("c1"), Some("c2"), Some("c3"), Some("c4")))

  // ---------------------------------------------------------------------------
  // 6. Consumer cancellation over Stdio.pipe & inProcess
  // ---------------------------------------------------------------------------

  test("consumer cancellation over Stdio.pipe sends notifications/cancelled and cancels the server fiber cleanly"):
    for
      serverCanceled <- Deferred[IO, Unit]
      sentLines      <- Ref.of[IO, List[String]](Nil)
      server = stubServer { (req, emit) =>
                 val meta = EventStreamMeta(req.id)
                 val work =
                   emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 5000L, meta))) *>
                     emit(notifMsg(EventsMethod.Event, EventNotificationParams.fromOccurrence(mkOccurrence("e1", cursor = Some("c1")), meta))) *>
                     IO.never[Option[JsonRpcMessage]]
                 work.onCancel(serverCanceled.complete(()).void)
               }
      taken <- stdioClient(server, onWireSent = line => sentLines.update(_ :+ line)).use { client =>
                 client.stream("alerts").take(2).compile.toList.timeout(5.seconds) <*
                   serverCanceled.get.timeout(5.seconds)
               }
      lines <- sentLines.get
    yield
      assertEquals(taken.length, 2)
      val decoded = lines.flatMap(l => Wire.decode(l).toOption)
      val streamId = decoded.collectFirst { case r: JsonRpcMessage.Request if (r.method: String) == "events/stream" => r.id }
        .getOrElse(fail(s"missing events/stream request in $decoded"))
      val cancelParams = decoded.collect {
        case JsonRpcMessage.Notification(m, Some(p)) if (m: String) == Method.Cancelled.wire =>
          p.as[CancelledParams].fold(e => fail(s"bad CancelledParams: $e"), identity)
      }
      assertEquals(cancelParams.map(_.requestId), List(streamId))

  test("consumer cancellation over inProcess cancels the server fiber and notifies notifications/cancelled"):
    for
      serverCanceled <- Deferred[IO, Unit]
      cancelSeen     <- Ref.of[IO, List[CancelledParams]](Nil)
      server = stubServer(
                 onRequest = { (req, emit) =>
                   val meta = EventStreamMeta(req.id)
                   val work =
                     emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 5000L, meta))) *>
                       emit(notifMsg(EventsMethod.Event, EventNotificationParams.fromOccurrence(mkOccurrence("e1", cursor = Some("c1")), meta))) *>
                       IO.never[Option[JsonRpcMessage]]
                   work.onCancel(serverCanceled.complete(()).void)
                 },
                 onNotification = { notif =>
                   if (notif.method: String) == Method.Cancelled.wire then
                     notif.params.flatMap(_.as[CancelledParams].toOption).traverse_(p => cancelSeen.update(_ :+ p))
                   else IO.unit
                 }
               )
      client  <- EventsClient.inProcess[IO](server)
      taken   <- client.stream("alerts").take(2).compile.toList.timeout(5.seconds)
      _       <- serverCanceled.get.timeout(5.seconds)
      cancels <- cancelSeen.get
    yield
      assertEquals(taken.length, 2)
      val activeSubId = taken.head.subscriptionId
      assertEquals(cancels.map(_.requestId), List(activeSubId))

  // ---------------------------------------------------------------------------
  // 7. streamResilient (reconnect on stall / disconnect; stop on Terminated / non-retryable)
  // ---------------------------------------------------------------------------

  test("streamResilient reconnects with latest cursor after stall and disconnect, and stops cleanly on Terminated"):
    for
      attemptRef  <- Ref.of[IO, Int](0)
      seenCursors <- Ref.of[IO, List[Option[String]]](Nil)
      server = stubServer { (req, emit) =>
                 val meta   = EventStreamMeta(req.id)
                 val cursor = req.params.flatMap(_.as[StreamEventsRequestParams].toOption).flatMap(_.cursor)
                 seenCursors.update(_ :+ cursor) *>
                   attemptRef.updateAndGet(_ + 1).flatMap {
                     case 1 =>
                       // Attempt 1: emit Active(c0) + Event(e1, c1), then stall (> 3 * 20ms = 60ms)
                       emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 20L, meta))) *>
                         emit(notifMsg(EventsMethod.Event, EventNotificationParams.fromOccurrence(mkOccurrence("e1", cursor = Some("c1")), meta))) *>
                         IO.never[Option[JsonRpcMessage]]
                     case 2 =>
                       // Attempt 2: emit Active(c1) + Heartbeat(c2), then drop connection (Closed)
                       emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c1"), false, 5000L, meta))) *>
                         emit(notifMsg(EventsMethod.Heartbeat, EventsHeartbeatNotificationParams(Some("c2"), meta))) *>
                         IO.raiseError(McpClientError.Closed("simulated disconnect"))
                     case _ =>
                       // Attempt 3: emit Active(c2) + Event(e2, c3) + Terminated -> stops cleanly!
                       emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c2"), false, 5000L, meta))) *>
                         emit(notifMsg(EventsMethod.Event, EventNotificationParams.fromOccurrence(mkOccurrence("e2", cursor = Some("c3")), meta))) *>
                         emit(notifMsg(EventsMethod.Terminated, EventsErrorNotificationParams(EventsError.forbidden("done"), meta))) *>
                         IO.pure(Some(JsonRpcMessage.Success(req.id, StreamEventsResult(req.id).asJson)))
                   }
               }
      client <- EventsClient.inProcess[IO](server)
      policy  = ReconnectPolicy(initialBackoff = 10.millis, maxBackoff = 50.millis, jitterRatio = 0.25)
      items  <- client.streamResilient("alerts", policy = policy).compile.toList.timeout(5.seconds)
      cursors <- seenCursors.get
    yield
      assertEquals(cursors, List(None, Some("c1"), Some("c2")))
      val eventIds = items.collect { case EventStreamNotification.Event(e) => e.eventId: String }
      assertEquals(eventIds, List("e1", "e2"))
      assert(items.lastOption.exists(_.isInstanceOf[EventStreamNotification.Terminated]))

  test("streamResilient stops immediately without reconnecting on non-retryable JSON-RPC errors"):
    val nonRetryable = List(
      EventsError.notFound(Some(NotFoundKind.Event), "missing"),
      EventsError.forbidden("denied"),
      JsonRpcError(ErrorCode.InvalidParams, "bad args"),
      EventsError.unsupported("deliveryMode", Some("push".asJson))
    )
    nonRetryable.traverse_ { rpcErr =>
      for
        attempts <- Ref.of[IO, Int](0)
        server = stubServer { (req, _) =>
                   attempts.update(_ + 1).as(Some(JsonRpcMessage.Failure(Some(req.id), rpcErr)))
                 }
        client  <- EventsClient.inProcess[IO](server)
        policy   = ReconnectPolicy(initialBackoff = 5.millis, maxBackoff = 20.millis, jitterRatio = 0.0)
        outcome <- client.streamResilient("alerts", policy = policy).compile.toList.attempt
        count   <- attempts.get
      yield
        assertEquals(count, 1, s"should not retry ${rpcErr.code}")
        outcome match
          case Left(McpClientError.Rpc(err)) => assertEquals(err.code, rpcErr.code)
          case other                         => fail(s"expected Rpc(${rpcErr.code}), got $other")
    }

  test("streamResilient honors maxReconnectAttempts on persistent transient errors"):
    for
      attempts <- Ref.of[IO, Int](0)
      server = stubServer { (_, _) =>
                 attempts.update(_ + 1) *> IO.raiseError(McpClientError.Closed("offline"))
               }
      client  <- EventsClient.inProcess[IO](server)
      policy   = ReconnectPolicy(initialBackoff = 5.millis, maxBackoff = 10.millis, jitterRatio = 0.0, maxReconnectAttempts = Some(2))
      outcome <- client.streamResilient("alerts", policy = policy).compile.toList.attempt
      count   <- attempts.get
    yield
      assertEquals(count, 3) // 1 initial attempt + 2 reconnect attempts
      assert(outcome.left.exists(_.isInstanceOf[McpClientError.Closed]), outcome.toString)

  // ---------------------------------------------------------------------------
  // 8. subscribe (all 3 TtlSpec states) & unsubscribe
  // ---------------------------------------------------------------------------

  test("subscribe encodes all 3 TtlSpec states (Default, NoExpiry, Millis) and unsubscribe sends url-only delivery"):
    for
      captured <- Ref.of[IO, List[(String, Json)]](Nil)
      server = stubServer { (req, _) =>
                 val m: String = req.method
                 val body      = req.params.getOrElse(Json.Null)
                 captured.update(_ :+ (m, body)) *> (m match
                   case "events/subscribe" =>
                     val parsed = body.as[SubscribeEventsRequestParams].fold(e => fail(s"bad subscribe: $e"), identity)
                     val refreshBefore: Option[Iso8601Timestamp] = parsed.ttlMs match
                       case TtlSpec.NoExpiry  => None
                       case TtlSpec.Default   => Some("2026-12-17T13:00:00Z")
                       case TtlSpec.Millis(_) => Some("2026-12-17T12:01:00Z")
                     val status = DeliveryStatus(active = true, lastError = None, lastDeliveryAt = Some(sampleTs))
                     val res = SubscribeEventsResult(
                       id = "sub_abc123",
                       refreshBefore = refreshBefore,
                       cursor = Some("c9"),
                       truncated = false,
                       deliveryStatus = Some(status)
                     )
                     IO.pure(Some(JsonRpcMessage.Success(req.id, res.asJson)))
                   case "events/unsubscribe" =>
                     val _ = body.as[UnsubscribeEventsRequestParams].fold(e => fail(s"bad unsubscribe: $e"), identity)
                     IO.pure(Some(JsonRpcMessage.Success(req.id, UnsubscribeEventsResult().asJson)))
                   case other =>
                     IO.pure(Some(JsonRpcMessage.Failure(Some(req.id), JsonRpcError(ErrorCode.MethodNotFound, s"unexpected $other".assume[Not[Empty]]))))
                 )
               }
      client   <- EventsClient.inProcess[IO](server)
      delivery  = WebhookDelivery(sampleWebhookUrl, sampleSecret)
      args      = JsonObject("region" -> Json.fromString("us-east1"))
      rDefault <- client.subscribe("alerts", Some(args), delivery, ttl = TtlSpec.Default)
      rNoExp   <- client.subscribe("alerts", Some(args), delivery, cursor = Some("c1"), maxAgeMs = Some(5000L), ttl = TtlSpec.NoExpiry)
      rMillis  <- client.subscribe("alerts", Some(args), delivery, ttl = TtlSpec.Millis(60000L))
      rUnsub   <- client.unsubscribe("alerts", Some(args), sampleWebhookUrl)
      calls    <- captured.get
    yield
      assertEquals(rDefault.id: String, "sub_abc123")
      assertEquals(rDefault.refreshBefore.map(t => t: String), Some("2026-12-17T13:00:00Z"))
      assertEquals(rNoExp.refreshBefore, None)
      assertEquals(rMillis.refreshBefore.map(t => t: String), Some("2026-12-17T12:01:00Z"))
      assertEquals(rMillis.deliveryStatus.map(_.active), Some(true))
      assertEquals(rUnsub.resultType, ResultType.Complete)

      assertEquals(calls.length, 4)
      // 1. Default: ttlMs key MUST be absent
      assert(calls(0)._2.hcursor.downField("ttlMs").failed, s"Default should omit ttlMs: ${calls(0)._2}")
      // 2. NoExpiry: ttlMs MUST be explicit JSON null
      assertEquals(calls(1)._2.hcursor.downField("ttlMs").focus, Some(Json.Null))
      // 3. Millis: ttlMs MUST be integer 60000
      assertEquals(calls(2)._2.hcursor.get[Long]("ttlMs"), Right(60000L))
      // 4. Unsubscribe: delivery has url only (no mode, no secret)
      val unsubDelivery = calls(3)._2.hcursor.downField("delivery")
      assertEquals(unsubDelivery.get[String]("url"), Right(sampleWebhookUrl: String))
      assert(unsubDelivery.downField("mode").failed)
      assert(unsubDelivery.downField("secret").failed)

  // ---------------------------------------------------------------------------
  // 9. Typed convenience helpers (pollTyped, streamTyped) & input validation
  // ---------------------------------------------------------------------------

  final case class AlertFilter(region: String) derives Encoder.AsObject, Decoder
  final case class AlertPayload(severity: String, count: Int) derives Encoder.AsObject, Decoder

  test("pollTyped and streamTyped encode typed arguments and decode typed payloads"):
    val server = stubServer { (req, emit) =>
      val m: String = req.method
      m match
        case "events/poll" =>
          val filter = req.params
            .flatMap(_.hcursor.downField("arguments").as[AlertFilter].toOption)
            .getOrElse(fail("missing AlertFilter"))
          val occ = EventOccurrence.fromPayload("e1", "alerts", sampleTs, AlertPayload(filter.region, 3))
          val res = PollEventsResult(List(occ), Some("c1"), truncated = false, hasMore = false, nextPollMs = 100L)
          IO.pure(Some(JsonRpcMessage.Success(req.id, res.asJson)))
        case "events/stream" =>
          val meta = EventStreamMeta(req.id)
          val filter = req.params
            .flatMap(_.hcursor.downField("arguments").as[AlertFilter].toOption)
            .getOrElse(fail("missing AlertFilter"))
          val occ = EventOccurrence.fromPayload("e2", "alerts", sampleTs, AlertPayload(filter.region, 7), cursor = Some("c2"))
          emit(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c1"), false, 5000L, meta))) *>
            emit(notifMsg(EventsMethod.Event, EventNotificationParams.fromOccurrence(occ, meta))) *>
            emit(notifMsg(EventsMethod.Terminated, EventsErrorNotificationParams(EventsError.notFound(Some(NotFoundKind.Event), "done"), meta))) *>
            IO.pure(Some(JsonRpcMessage.Success(req.id, StreamEventsResult(req.id).asJson)))
        case _ =>
          IO.pure(None)
    }

    for
      client      <- EventsClient.inProcess[IO](server)
      polled      <- client.pollTyped[AlertFilter, AlertPayload]("alerts", AlertFilter("us-west1"))
      streamItems <- client.streamTyped[AlertFilter, AlertPayload]("alerts", AlertFilter("eu-west1")).compile.toList
      emptyPoll   <- client.poll("").attempt
      emptyUnsub  <- client.unsubscribe("alerts", url = "").attempt
    yield
      assertEquals(polled.events.map(_.data), List(AlertPayload("us-west1", 3)))
      assertEquals(polled.cursor, Some("c1"))
      val decoded = streamItems.flatMap(_.payloadOption).map(_.data)
      assertEquals(decoded, List(AlertPayload("eu-west1", 7)))
      assert(emptyPoll.left.exists(_.isInstanceOf[McpClientError.Malformed]), emptyPoll.toString)
      assert(emptyUnsub.left.exists(_.isInstanceOf[McpClientError.Malformed]), emptyUnsub.toString)

  test("pollTyped raises Malformed when event data does not match Payload decoder"):
    val server = stubServer { (req, _) =>
      val badOcc = EventOccurrence("e1", "alerts", sampleTs, JsonObject("severity" -> Json.fromInt(999)))
      val res    = PollEventsResult(List(badOcc), Some("c1"), truncated = false, hasMore = false, nextPollMs = 100L)
      IO.pure(Some(JsonRpcMessage.Success(req.id, res.asJson)))
    }
    for
      client  <- EventsClient.inProcess[IO](server)
      outcome <- client.pollTyped[AlertFilter, AlertPayload]("alerts", AlertFilter("us-west1")).attempt
    yield assert(outcome.left.exists(_.isInstanceOf[McpClientError.Malformed]), outcome.toString)

  test("EventsClient.apply over a custom ClientTransport routes notifications via handleNotification and notifies on cancel"):
    for
      canceled <- Ref.of[IO, List[CancelledParams]](Nil)
      sinkRef  <- Ref.of[IO, JsonRpcMessage.Notification => IO[Unit]](_ => IO.unit)
      transport = new ClientTransport[IO]:
                    def request(message: JsonRpcMessage.Request): IO[JsonRpcMessage] =
                      val meta = EventStreamMeta(message.id)
                      for
                        sink <- sinkRef.get
                        _    <- sink(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 5000L, meta)))
                        _    <- sink(notifMsg(EventsMethod.Event, EventNotificationParams.fromOccurrence(mkOccurrence("e1", cursor = Some("c1")), meta)))
                        res  <- IO.never[JsonRpcMessage]
                      yield res
                    def notify(message: JsonRpcMessage.Notification): IO[Unit] =
                      if (message.method: String) == Method.Cancelled.wire then
                        message.params.flatMap(_.as[CancelledParams].toOption).traverse_(p => canceled.update(_ :+ p))
                      else IO.unit
      client <- EventsClient[IO](transport, sendCancelNotification = true)
      _      <- sinkRef.set(client.handleNotification)
      items  <- client.stream("alerts").take(2).compile.toList.timeout(5.seconds)
      sent   <- canceled.get
    yield
      assertEquals(items.length, 2)
      assertEquals(sent.map(_.requestId), List(items.head.subscriptionId))

  test("withTransport defaults sendCancelNotification=false, cancels fiber before notify, and treats HeaderMismatch as non-retryable"):
    for
      order   <- Ref.of[IO, List[String]](Nil)
      makeTr = (sink: JsonRpcMessage.Notification => IO[Unit]) =>
        new ClientTransport[IO]:
          def request(message: JsonRpcMessage.Request): IO[JsonRpcMessage] =
            val meta = EventStreamMeta(message.id)
            (sink(notifMsg(EventsMethod.Active, EventsActiveNotificationParams(Some("c0"), false, 5000L, meta))) *>
              IO.never[JsonRpcMessage]).onCancel(order.update(_ :+ "fiber-cancelled"))
          def notify(message: JsonRpcMessage.Notification): IO[Unit] =
            order.update(_ :+ s"notify:${message.method: String}")

      // 1. Default withTransport does NOT send notifications/cancelled
      cDefault <- EventsClient.withTransport[IO](makeTr)
      _        <- cDefault.stream("alerts").take(1).compile.toList.timeout(5.seconds)
      oDefault <- order.getAndSet(Nil)

      // 2. When sendCancelNotification = true, fiber is cancelled BEFORE notify runs
      cNotify <- EventsClient.withTransport[IO](makeTr, sendCancelNotification = true)
      _       <- cNotify.stream("alerts").take(1).compile.toList.timeout(5.seconds)
      oNotify <- order.get

      // 3. HeaderMismatch (-32020) is non-retryable in streamResilient
      attempts <- Ref.of[IO, Int](0)
      mismatchSrv = stubServer { (req, _) =>
        attempts.update(_ + 1).as(
          Some(JsonRpcMessage.Failure(Some(req.id), JsonRpcError(ErrorCode.HeaderMismatch, "stale header")))
        )
      }
      cMismatch <- EventsClient.inProcess[IO](mismatchSrv)
      res <- cMismatch
               .streamResilient("alerts", policy = ReconnectPolicy(initialBackoff = 5.millis, maxBackoff = 10.millis, jitterRatio = 0.0))
               .compile
               .toList
               .attempt
      tries <- attempts.get
    yield
      assertEquals(oDefault, List("fiber-cancelled"))
      assertEquals(oNotify, List("fiber-cancelled", "notify:notifications/cancelled"))
      assert(!EventsClient.isRetryable(McpClientError.Rpc(JsonRpcError(ErrorCode.HeaderMismatch, "stale"))))
      assert(!EventsClient.isRetryable(McpClientError.TooLarge("an event", 16L)))
      assertEquals(tries, 1)
      res match
        case Left(McpClientError.Rpc(err)) => assertEquals(err.code, ErrorCode.HeaderMismatch)
        case other                         => fail(s"expected HeaderMismatch Rpc error, got $other")
