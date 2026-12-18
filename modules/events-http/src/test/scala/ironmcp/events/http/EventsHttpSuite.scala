package ironmcp
package events
package http

import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import io.circe.{Decoder, Encoder, Json, JsonObject}
import io.github.iltotore.iron.autoRefine
import ironmcp.http.{McpHeaders, McpHttp, McpHttpClient}
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{NotificationSink, ServerHandler}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.client.Client
import org.http4s.implicits.*

import scala.concurrent.duration.*

class EventsHttpSuite extends CatsEffectSuite:

  private final case class OrderFilter(
      region: String,
      priority: Option[Int] = None,
      urgent: Option[Boolean] = None,
      notes: Option[String] = None
  ) derives Decoder, JsonSchemaOf

  private final case class OrderPayload(orderId: String) derives Encoder.AsObject, JsonSchemaOf

  private val orderEvent: McpEvent[IO] = McpEvent[OrderFilter, OrderPayload](
    name = "order.created",
    description = "Emitted when an order is created",
    delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push, EventDeliveryMode.Webhook),
    headerParams = Map("region" -> "Region", "priority" -> "Priority", "urgent" -> "Urgent")
  ).build[IO]()

  private val plainEvent: McpEvent[IO] = McpEvent[OrderFilter, OrderPayload](
    name = "order.plain",
    description = "Event without header params",
    delivery = NonEmptyList.of(EventDeliveryMode.Poll)
  ).build[IO]()

  private val endpoint = uri"http://localhost/mcp"

  private val metaJson: Json = Json.obj(
    ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
    ReservedMeta.ClientCapabilities -> Json.obj()
  )

  private val echoServer: ServerHandler[IO] = new ServerHandler[IO]:
    def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = message match
      case req: JsonRpcMessage.Request =>
        IO.pure(
          Some(
            JsonRpcMessage.Success(
              req.id,
              Json.obj("resultType" -> Json.fromString("complete"), "method" -> Json.fromString(req.method))
            )
          )
        )
      case _ => IO.pure(None)

    override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
      handle(message)

    def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
      handle(message)

    override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
        cats.ApplicativeThrow[IO]
    ): IO[Option[JsonRpcMessage]] =
      handle(message)

  test("EventsHttp.paramHeaders maps only the 4 named events/* methods and excludes events/list and non-event methods"):
    val lookup = EventsHttp.paramHeaders(List(orderEvent.definition, plainEvent.definition))
    val params = Some(Json.obj("name" -> Json.fromString("order.created")))
    val expected = Map("region" -> "Region", "priority" -> "Priority", "urgent" -> "Urgent")

    assertEquals(lookup("events/poll", params), expected)
    assertEquals(lookup("events/stream", params), expected)
    assertEquals(lookup("events/subscribe", params), expected)
    assertEquals(lookup("events/unsubscribe", params), expected)
    assertEquals(lookup("events/list", params), Map.empty)
    assertEquals(lookup("tools/call", params), Map.empty)
    assertEquals(lookup("events/poll", Some(Json.obj("name" -> Json.fromString("order.plain")))), Map.empty)
    assertEquals(lookup("events/poll", Some(Json.obj("name" -> Json.fromString("unknown")))), Map.empty)

  test("EventsHttp.partitionValidEventTypes separates valid and invalid x-mcp-header event types"):
    val badReserved = EventType(
      name = "bad.reserved",
      description = "Uses reserved header suffix",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll),
      inputSchema = ObjectSchema(
        properties = Map("region" -> Json.obj("type" -> Json.fromString("string"), "x-mcp-header" -> Json.fromString("Mcp-Name")))
      ),
      payloadSchema = JsonObject("type" -> Json.fromString("object"))
    )
    val badNonScalar = EventType(
      name = "bad.object",
      description = "Uses non-scalar type",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll),
      inputSchema = ObjectSchema(
        properties = Map("filter" -> Json.obj("type" -> Json.fromString("object"), "x-mcp-header" -> Json.fromString("Filter")))
      ),
      payloadSchema = JsonObject("type" -> Json.fromString("object"))
    )

    val (valid, invalid) = EventsHttp.partitionValidEventTypes(List(orderEvent.definition, badReserved, badNonScalar, plainEvent.definition))
    assertEquals(valid.map(_.name: String), List("order.created", "order.plain"))
    assertEquals(invalid.map(_._1.name: String), List("bad.reserved", "bad.object"))

    // paramHeaders ignores invalid event types safely
    val lookup = EventsHttp.paramHeaders(List(orderEvent.definition, badReserved, badNonScalar))
    assertEquals(lookup("events/poll", Some(Json.obj("name" -> Json.fromString("bad.reserved")))), Map.empty)
    assertEquals(lookup("events/poll", Some(Json.obj("name" -> Json.fromString("bad.object")))), Map.empty)

  test("EventsHttp.withEventParamHeaders and paramHeadersForProvider wire McpHttp and McpHttpClient end-to-end"):
    val provider = EventSet.of[IO](orderEvent, plainEvent)
    val baseConfig = McpHttp.Config(paramHeaders = (method, _) =>
      if method == "tools/call" then Map("tenant" -> "Tenant") else Map.empty
    )

    for
      clientLookup <- EventsHttp.paramHeadersForProvider(provider)
      serverConfig  = EventsHttp.withEventParamHeaders(baseConfig, List(orderEvent.definition, plainEvent.definition))
      // Existing non-event mapping is preserved
      _ = assertEquals(serverConfig.paramHeaders("tools/call", None), Map("tenant" -> "Tenant"))
      captured <- Ref.of[IO, List[(String, Headers)]](Nil)
      routes = McpHttp.routes(echoServer, serverConfig).orNotFound
      recording = HttpApp[IO] { req =>
                    val m = req.headers.get(McpHeaders.Method).map(_.head.value).getOrElse("")
                    captured.update(_ :+ (m, req.headers)) *> routes.run(req)
                  }
      client = McpHttpClient.transport[IO](
                 Client.fromHttpApp(recording),
                 endpoint,
                 IO.pure(Headers.empty),
                 _ => IO.unit,
                 paramHeaders = clientLookup
               )
      rList <- client.request(new JsonRpcMessage.Request(RequestId.Num(1), "events/list", Some(Json.obj("_meta" -> metaJson))))
      rPoll <- client.request(
                 new JsonRpcMessage.Request(
                   RequestId.Num(2),
                   "events/poll",
                   Some(
                     Json.obj(
                       "name"      -> Json.fromString("order.created"),
                       "arguments" -> Json.obj("region" -> Json.fromString("東京"), "priority" -> Json.fromInt(2), "urgent" -> Json.True, "notes" -> Json.fromString("ignored")),
                       "_meta"     -> metaJson
                     )
                   )
                 )
               )
      rSub <- client.request(
                new JsonRpcMessage.Request(
                  RequestId.Num(3),
                  "events/subscribe",
                  Some(
                    Json.obj(
                      "name"      -> Json.fromString("order.created"),
                      "arguments" -> Json.obj("region" -> Json.fromString("us-west1")),
                      "_meta"     -> metaJson
                    )
                  )
                )
              )
      rUnsub <- client.request(
                  new JsonRpcMessage.Request(
                    RequestId.Num(4),
                    "events/unsubscribe",
                    Some(
                      Json.obj(
                        "name"      -> Json.fromString("order.created"),
                        "arguments" -> Json.obj("region" -> Json.fromString("us-west1")),
                        "_meta"     -> metaJson
                      )
                    )
                  )
                )
      // Client without paramHeaders triggers -32020 HeaderMismatch from McpHttp
      noParamClient = McpHttpClient.transport[IO](Client.fromHttpApp(routes), endpoint)
      rMismatch <- noParamClient.request(
                     new JsonRpcMessage.Request(
                       RequestId.Num(5),
                       "events/poll",
                       Some(
                         Json.obj(
                           "name"      -> Json.fromString("order.created"),
                           "arguments" -> Json.obj("region" -> Json.fromString("us-east1")),
                           "_meta"     -> metaJson
                         )
                       )
                     )
                   )
      seen <- captured.get
    yield
      assert(rList.isInstanceOf[JsonRpcMessage.Success])
      assert(rPoll.isInstanceOf[JsonRpcMessage.Success])
      assert(rSub.isInstanceOf[JsonRpcMessage.Success])
      assert(rUnsub.isInstanceOf[JsonRpcMessage.Success])
      rMismatch match
        case JsonRpcMessage.Failure(Some(RequestId.Num(5)), err) =>
          assertEquals(err.code, ErrorCode.HeaderMismatch)
        case other => fail(s"expected HeaderMismatch, got $other")

      val byMethod = seen.toMap
      val pollHdrs = byMethod.getOrElse("events/poll", fail("missing events/poll"))
      assertEquals(pollHdrs.get(McpHeaders.Name).map(_.head.value), Some("order.created"))
      assertEquals(pollHdrs.get(McpHeaders.paramHeader("Region")).map(_.head.value), Some(McpHeaders.encode("東京")))
      assertEquals(pollHdrs.get(McpHeaders.paramHeader("Priority")).map(_.head.value), Some("2"))
      assertEquals(pollHdrs.get(McpHeaders.paramHeader("Urgent")).map(_.head.value), Some("true"))

      val subHdrs = byMethod.getOrElse("events/subscribe", fail("missing events/subscribe"))
      assertEquals(subHdrs.get(McpHeaders.paramHeader("Region")).map(_.head.value), Some("us-west1"))
      assertEquals(subHdrs.get(McpHeaders.paramHeader("Priority")), None)

  test("EventsHttp.paramHeadersF reflects DynamicEventSet register, replace, and remove immediately in McpHttp"):
    final case class ZoneFilter(zone: String) derives Decoder, JsonSchemaOf

    val orderEventV2: McpEvent[IO] = McpEvent[ZoneFilter, OrderPayload](
      name = "order.created",
      description = "Updated event with zone header",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll),
      headerParams = Map("zone" -> "Zone")
    ).build[IO]()

    val baseConfig = McpHttp.Config(paramHeaders = (method, _) =>
      if method == "tools/call" then Map("tenant" -> "Tenant") else Map.empty
    )

    def pollReq(id: Long, args: Json): JsonRpcMessage.Request =
      new JsonRpcMessage.Request(
        RequestId.Num(id),
        "events/poll",
        Some(Json.obj("name" -> Json.fromString("order.created"), "arguments" -> args, "_meta" -> metaJson))
      )

    for
      dynamicSet <- EventSet.dynamic[IO]()
      routes      = McpHttp.routes(echoServer, baseConfig, EventsHttp.paramHeadersF(dynamicSet)).orNotFound
      plainClient = McpHttpClient.transport[IO](Client.fromHttpApp(routes), endpoint)
      regionClient = McpHttpClient.transport[IO](
                       Client.fromHttpApp(routes),
                       endpoint,
                       IO.pure(Headers.empty),
                       _ => IO.unit,
                       paramHeaders = EventsHttp.paramHeaders(List(orderEvent.definition))
                     )
      zoneClient = McpHttpClient.transport[IO](
                     Client.fromHttpApp(routes),
                     endpoint,
                     IO.pure(Headers.empty),
                     _ => IO.unit,
                     paramHeaders = EventsHttp.paramHeaders(List(orderEventV2.definition))
                   )
      // Static non-event config.paramHeaders is preserved
      toolRejected <- plainClient.request(
                        new JsonRpcMessage.Request(
                          RequestId.Num(1),
                          "tools/call",
                          Some(Json.obj("name" -> Json.fromString("t"), "arguments" -> Json.obj("tenant" -> Json.fromString("acme")), "_meta" -> metaJson))
                        )
                      )
      // Before registration: no header required yet
      beforeReg <- plainClient.request(pollReq(2, Json.obj("region" -> Json.fromString("us-east1"))))
      // Register orderEvent -> immediately requires Mcp-Param-Region
      _               <- dynamicSet.register(orderEvent)
      afterRegMissing <- plainClient.request(pollReq(3, Json.obj("region" -> Json.fromString("us-east1"))))
      afterRegPresent <- regionClient.request(pollReq(4, Json.obj("region" -> Json.fromString("us-east1"))))
      // Replace with orderEventV2 -> immediately switches to Mcp-Param-Zone
      _                 <- dynamicSet.register(orderEventV2)
      afterRepMissing   <- plainClient.request(pollReq(5, Json.obj("zone" -> Json.fromString("eu-west1"))))
      afterRepZoneValid <- zoneClient.request(pollReq(6, Json.obj("zone" -> Json.fromString("eu-west1"))))
      // Remove order.created -> immediately stops requiring Mcp-Param-Zone
      removed     <- dynamicSet.remove("order.created")
      afterRemove <- plainClient.request(pollReq(7, Json.obj("zone" -> Json.fromString("eu-west1"))))
    yield
      toolRejected match
        case JsonRpcMessage.Failure(Some(RequestId.Num(1)), err) => assertEquals(err.code, ErrorCode.HeaderMismatch)
        case other                                               => fail(s"expected HeaderMismatch for tools/call, got $other")
      assert(beforeReg.isInstanceOf[JsonRpcMessage.Success], s"expected success before register, got $beforeReg")
      afterRegMissing match
        case JsonRpcMessage.Failure(Some(RequestId.Num(3)), err) => assertEquals(err.code, ErrorCode.HeaderMismatch)
        case other                                               => fail(s"expected HeaderMismatch after register, got $other")
      assert(afterRegPresent.isInstanceOf[JsonRpcMessage.Success], s"expected success with Mcp-Param-Region, got $afterRegPresent")
      afterRepMissing match
        case JsonRpcMessage.Failure(Some(RequestId.Num(5)), err) => assertEquals(err.code, ErrorCode.HeaderMismatch)
        case other                                               => fail(s"expected HeaderMismatch after replace, got $other")
      assert(afterRepZoneValid.isInstanceOf[JsonRpcMessage.Success], s"expected success with Mcp-Param-Zone, got $afterRepZoneValid")
      assert(removed)
      assert(afterRemove.isInstanceOf[JsonRpcMessage.Success], s"expected success after remove, got $afterRemove")

  test("EventsHttp.withLiveEventParamHeaders and liveParamHeaders track DynamicEventSet changes for McpHttp.Config and McpHttpClient"):
    val baseConfig = McpHttp.Config(paramHeaders = (method, _) =>
      if method == "tools/call" then Map("tenant" -> "Tenant") else Map.empty
    )
    val orderParams = Some(Json.obj("name" -> Json.fromString("order.created")))
    val pollRequest = new JsonRpcMessage.Request(
      RequestId.Num(10),
      "events/poll",
      Some(
        Json.obj(
          "name"      -> Json.fromString("order.created"),
          "arguments" -> Json.obj("region" -> Json.fromString("us-west1")),
          "_meta"     -> metaJson
        )
      )
    )

    def awaitUntil(cond: => Boolean): IO[Unit] =
      IO(cond).flatMap(ok => if ok then IO.unit else IO.sleep(10.millis) *> awaitUntil(cond)).timeout(2.seconds)

    EventSet.dynamic[IO](List(plainEvent)).flatMap { dynamicSet =>
      (
        EventsHttp.withLiveEventParamHeaders(baseConfig, dynamicSet),
        EventsHttp.liveParamHeaders(dynamicSet),
        EventsHttp.liveParamHeaders(EventSet.of[IO](orderEvent))
      ).tupled.use { (liveConfig, liveClientLookup, staticLiveLookup) =>
        val routes      = McpHttp.routes(echoServer, liveConfig).orNotFound
        val liveClient  = McpHttpClient.transport[IO](Client.fromHttpApp(routes), endpoint, IO.pure(Headers.empty), _ => IO.unit, liveClientLookup)
        val plainClient = McpHttpClient.transport[IO](Client.fromHttpApp(routes), endpoint)
        for
          _ <- IO(assertEquals(liveConfig.paramHeaders("tools/call", None), Map("tenant" -> "Tenant")))
          _ <- IO(assertEquals(staticLiveLookup("events/poll", orderParams), Map("region" -> "Region", "priority" -> "Priority", "urgent" -> "Urgent")))
          _ <- IO(assertEquals(liveConfig.paramHeaders("events/poll", orderParams), Map.empty))
          // Register orderEvent -> both server Config and client lookup update automatically
          _               <- dynamicSet.register(orderEvent)
          _               <- awaitUntil(liveConfig.paramHeaders("events/poll", orderParams).nonEmpty && liveClientLookup("events/poll", orderParams).nonEmpty)
          afterRegOk      <- liveClient.request(pollRequest)
          afterRegMissing <- plainClient.request(pollRequest)
          // Remove orderEvent -> both server Config and client lookup clear automatically
          _           <- dynamicSet.remove("order.created")
          _           <- awaitUntil(liveConfig.paramHeaders("events/poll", orderParams).isEmpty && liveClientLookup("events/poll", orderParams).isEmpty)
          afterRemove <- plainClient.request(pollRequest)
        yield
          assert(afterRegOk.isInstanceOf[JsonRpcMessage.Success], s"expected liveClient success, got $afterRegOk")
          afterRegMissing match
            case JsonRpcMessage.Failure(Some(RequestId.Num(10)), err) => assertEquals(err.code, ErrorCode.HeaderMismatch)
            case other                                                => fail(s"expected HeaderMismatch, got $other")
          assert(afterRemove.isInstanceOf[JsonRpcMessage.Success], s"expected success after remove, got $afterRemove")
      }
    }
