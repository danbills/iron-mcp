package ironmcp
package http

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.effect.std.Queue
import cats.syntax.all.*
import io.circe.{Json, JsonObject, parser}
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.client.McpClientError
import ironmcp.protocol.{ErrorCode, JsonRpcError, JsonRpcMessage, LatestProtocolVersion, RequestId, ReservedMeta}
import ironmcp.server.{NotificationSink, ServerHandler}
import ironmcp.transport.Wire
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.typelevel.ci.CIString

import scala.concurrent.duration.*

class HttpEventsSuite extends CatsEffectSuite:

  private val endpoint = uri"http://localhost/mcp"
  private val metaJson = Json.obj(
    ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
    ReservedMeta.ClientCapabilities -> Json.obj()
  )

  private def requestMetaStr =
    s"""{"${ReservedMeta.ProtocolVersion}":"${LatestProtocolVersion: String}","${ReservedMeta.ClientCapabilities}":{}}"""

  private def customEventServer(
      onRequest: (JsonRpcMessage.Request, NotificationSink[IO]) => IO[Option[JsonRpcMessage]]
  ): ServerHandler[IO] = new ServerHandler[IO]:
    def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] =
      handleEmitting(message, NotificationSink.discard[IO])

    override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
      message match
        case req: JsonRpcMessage.Request => onRequest(req, emit)
        case _                           => IO.pure(None)

    def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
      handle(message)

    override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
        cats.ApplicativeThrow[IO]
    ): IO[Option[JsonRpcMessage]] =
      handleEmitting(message, emit)

  private val echoEventServer: ServerHandler[IO] = customEventServer { (req, _) =>
    IO.pure(Some(JsonRpcMessage.Success(req.id, Json.obj("resultType" -> Json.fromString("complete"), "method" -> Json.fromString(req.method)))))
  }

  private def postRaw(app: HttpApp[IO], body: String, hdrs: List[(String, String)]): IO[(Status, Json)] =
    val req = Request[IO](Method.POST, uri"/mcp")
      .withEntity(body)
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders(hdrs.map((k, v) => Header.Raw(CIString(k), v))*)
    app.run(req).flatMap { resp =>
      resp.as[String].map(text => (resp.status, parser.parse(text).getOrElse(Json.Null)))
    }

  private def errorCode(json: Json): Option[Int] =
    json.hcursor.downField("error").get[Int]("code").toOption

  /** A streaming in-memory http4s Client over an HttpApp. Unlike http4s
    * `Client.fromHttpApp`, which simulates HTTP/1.1 keep-alive by draining the
    * entire response body uncancelably on release (and therefore blocks forever
    * on an infinite SSE stream), this client stops pulling `response.body` as
    * soon as the consumer cancels or closes the stream.
    */
  private def streamingClient(app: HttpApp[IO]): Client[IO] =
    Client[IO] { req =>
      val withHost =
        if req.headers.get(CIString("Host")).isDefined then req
        else req.uri.host.fold(req)(h => req.putHeaders(Header.Raw(CIString("Host"), h.value)))
      Resource.eval(app.run(withHost))
    }

  // ---------------------------------------------------------------------------
  // 1. McpHeaders unit tests
  // ---------------------------------------------------------------------------

  test("McpHeaders.nameParam maps the 4 named events/* methods to name and leaves events/list unmapped"):
    assertEquals(McpHeaders.nameParam("events/poll"), Some("name"))
    assertEquals(McpHeaders.nameParam("events/stream"), Some("name"))
    assertEquals(McpHeaders.nameParam("events/subscribe"), Some("name"))
    assertEquals(McpHeaders.nameParam("events/unsubscribe"), Some("name"))
    assertEquals(McpHeaders.nameParam("events/list"), None)
    assertEquals(McpHeaders.nameParam("tools/call"), Some("name"))
    assertEquals(McpHeaders.nameParam("prompts/get"), Some("name"))
    assertEquals(McpHeaders.nameParam("resources/read"), Some("uri"))

  test("McpHeaders.validateParamSuffix accepts valid HTTP tokens and rejects empty, whitespace, non-token, and reserved suffixes"):
    assertEquals(McpHeaders.validateParamSuffix("Region"), Right("Region"))
    assertEquals(McpHeaders.validateParamSuffix("Tenant-Id"), Right("Tenant-Id"))
    assertEquals(McpHeaders.validateParamSuffix("env_v2.prod"), Right("env_v2.prod"))
    assert(McpHeaders.isValidParamSuffix("X-Custom!#$%&'*+-.^_`|~09"))
    assertEquals(McpHeaders.paramHeader("Region"), CIString("Mcp-Param-Region"))

    assert(McpHeaders.validateParamSuffix("").isLeft)
    assert(McpHeaders.validateParamSuffix(" ").isLeft)
    assert(McpHeaders.validateParamSuffix("Has Space").isLeft)
    assert(McpHeaders.validateParamSuffix("Leading ").isLeft)
    assert(McpHeaders.validateParamSuffix("Bad:Colon").isLeft)
    assert(McpHeaders.validateParamSuffix("Bad\r\nLine").isLeft)
    assert(McpHeaders.validateParamSuffix("Bad/Slash").isLeft)
    assert(McpHeaders.validateParamSuffix("Région").isLeft)

    assert(McpHeaders.validateParamSuffix("Mcp-Method").isLeft)
    assert(McpHeaders.validateParamSuffix("mcp-name").isLeft)
    assert(McpHeaders.validateParamSuffix("MCP-Protocol-Version").isLeft)
    assert(McpHeaders.validateParamSuffix("Mcp-Session-Id").isLeft)
    assert(McpHeaders.validateParamSuffix("Mcp-Param").isLeft)
    assert(McpHeaders.validateParamSuffix("Mcp-Param-Region").isLeft)
    assert(McpHeaders.validateParamSuffix("mcp-param-tenant").isLeft)

  test("McpHeaders.extractParamHeaders parses valid top-level scalar annotations"):
    val schema = parser
      .parse(
        """{
          |  "type": "object",
          |  "properties": {
          |    "region":   { "type": "string", "x-mcp-header": "Region" },
          |    "priority": { "type": "integer", "x-mcp-header": "Priority" },
          |    "ratio":    { "type": "number", "x-mcp-header": "Ratio" },
          |    "urgent":   { "type": "boolean", "x-mcp-header": "Urgent" },
          |    "tenant":   { "type": ["string", "null"], "x-mcp-header": "Tenant" },
          |    "severity": { "enum": ["P1", "P2"], "x-mcp-header": "Severity" },
          |    "other":    { "type": "string" }
          |  }
          |}""".stripMargin
      )
      .flatMap(_.as[JsonObject])
      .fold(fail("failed to parse test schema", _), identity)

    assertEquals(
      McpHeaders.extractParamHeaders(schema),
      Right(
        Map(
          "region"   -> "Region",
          "priority" -> "Priority",
          "ratio"    -> "Ratio",
          "urgent"   -> "Urgent",
          "tenant"   -> "Tenant",
          "severity" -> "Severity"
        )
      )
    )
    assertEquals(McpHeaders.extractParamHeaders(JsonObject("type" -> Json.fromString("object"))), Right(Map.empty))

  test("McpHeaders.extractParamHeaders rejects non-string annotations, invalid/reserved tokens, duplicates, and non-scalar types"):
    def parseObj(s: String): JsonObject =
      parser.parse(s).flatMap(_.as[JsonObject]).fold(fail("bad json", _), identity)

    val nonString = parseObj("""{"type":"object","properties":{"a":{"type":"string","x-mcp-header":123}}}""")
    val badToken  = parseObj("""{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"Bad Header"}}}""")
    val reserved  = parseObj("""{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"Mcp-Name"}}}""")
    val dupCase   = parseObj("""{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"Region"},"b":{"type":"string","x-mcp-header":"region"}}}""")
    val objType   = parseObj("""{"type":"object","properties":{"a":{"type":"object","x-mcp-header":"Filter"}}}""")
    val arrType   = parseObj("""{"type":"object","properties":{"a":{"type":"array","x-mcp-header":"Tags"}}}""")
    val nullType  = parseObj("""{"type":"object","properties":{"a":{"type":"null","x-mcp-header":"Nothing"}}}""")
    val unionObj  = parseObj("""{"type":"object","properties":{"a":{"type":["string","object"],"x-mcp-header":"Mixed"}}}""")
    val badProps  = parseObj("""{"type":"object","properties":[]}""")

    assert(McpHeaders.extractParamHeaders(nonString).isLeft)
    assert(McpHeaders.extractParamHeaders(badToken).isLeft)
    assert(McpHeaders.extractParamHeaders(reserved).isLeft)
    assert(McpHeaders.extractParamHeaders(dupCase).isLeft)
    assert(McpHeaders.extractParamHeaders(objType).isLeft)
    assert(McpHeaders.extractParamHeaders(arrType).isLeft)
    assert(McpHeaders.extractParamHeaders(nullType).isLeft)
    assert(McpHeaders.extractParamHeaders(unionObj).isLeft)
    assert(McpHeaders.extractParamHeaders(badProps).isLeft)

  test("McpHeaders.formatParamValue handles scalars and rejects null, arrays, and objects"):
    assertEquals(McpHeaders.formatParamValue(Json.fromString("us-west1")), Some("us-west1"))
    assertEquals(McpHeaders.formatParamValue(Json.fromInt(42)), Some("42"))
    assertEquals(McpHeaders.formatParamValue(Json.fromDoubleOrNull(1.5)), Some("1.5"))
    assertEquals(McpHeaders.formatParamValue(Json.True), Some("true"))
    assertEquals(McpHeaders.formatParamValue(Json.False), Some("false"))
    assertEquals(McpHeaders.formatParamValue(Json.Null), None)
    assertEquals(McpHeaders.formatParamValue(Json.arr(Json.fromString("a"))), None)
    assertEquals(McpHeaders.formatParamValue(Json.obj("k" -> Json.fromString("v"))), None)

  // ---------------------------------------------------------------------------
  // 2. Mcp-Name enforcement across all 5 events/* methods
  // ---------------------------------------------------------------------------

  test("McpHttp enforces Mcp-Name on events/poll, events/stream, events/subscribe, events/unsubscribe and forbids it on events/list"):
    val app          = McpHttp.routes(echoEventServer).orNotFound
    val namedMethods = List("events/poll", "events/stream", "events/subscribe", "events/unsubscribe")

    val listBody    = s"""{"jsonrpc":"2.0","id":1,"method":"events/list","params":{"_meta":$requestMetaStr}}"""
    val listOkHdrs  = List("MCP-Protocol-Version" -> (LatestProtocolVersion: String), "Mcp-Method" -> "events/list", "Host" -> "localhost:5000")
    val listBadHdrs = ("Mcp-Name" -> "incident.created") :: listOkHdrs

    for
      (listOkStatus, _)      <- postRaw(app, listBody, listOkHdrs)
      (listBadStatus, lJson) <- postRaw(app, listBody, listBadHdrs)
      _ = assertEquals(listOkStatus, Status.Ok)
      _ = assertEquals(listBadStatus, Status.BadRequest)
      _ = assertEquals(errorCode(lJson), Some(-32020))
      _ <- namedMethods.traverse_ { method =>
             val body = s"""{"jsonrpc":"2.0","id":2,"method":"$method","params":{"name":"incident.created","_meta":$requestMetaStr}}"""
             val base = List("MCP-Protocol-Version" -> (LatestProtocolVersion: String), "Mcp-Method" -> method, "Host" -> "localhost:5000")
             for
               (sOk, _)      <- postRaw(app, body, ("Mcp-Name" -> "incident.created") :: base)
               (sB64, _)     <- postRaw(app, body, ("Mcp-Name" -> McpHeaders.encode("incident.created")) :: base)
               (sMiss, jM)   <- postRaw(app, body, base)
               (sWrong, jW)  <- postRaw(app, body, ("Mcp-Name" -> "other.event") :: base)
               (sDup, jD)    <- postRaw(app, body, ("Mcp-Name" -> "incident.created") :: ("Mcp-Name" -> "incident.created") :: base)
               (sBadB64, jB) <- postRaw(app, body, ("Mcp-Name" -> "=?base64?!!!?=") :: base)
             yield
               assertEquals(sOk, Status.Ok, method)
               assertEquals(sB64, Status.Ok, method)
               assertEquals(sMiss, Status.BadRequest, method)
               assertEquals(errorCode(jM), Some(-32020), method)
               assertEquals(sWrong, Status.BadRequest, method)
               assertEquals(errorCode(jW), Some(-32020), method)
               assertEquals(sDup, Status.BadRequest, method)
               assertEquals(errorCode(jD), Some(-32020), method)
               assertEquals(sBadB64, Status.BadRequest, method)
               assertEquals(errorCode(jB), Some(-32020), method)
           }
    yield ()

  // ---------------------------------------------------------------------------
  // 3. Mcp-Param-* server validation and client sending
  // ---------------------------------------------------------------------------

  test("McpHttp validates Mcp-Param-* headers against params.arguments including base64, absence, duplicate, and mismatch"):
    val schema = parser
      .parse(
        """{
          |  "type": "object",
          |  "properties": {
          |    "region": { "type": "string", "x-mcp-header": "Region" },
          |    "limit":  { "type": "integer", "x-mcp-header": "Limit" },
          |    "urgent": { "type": "boolean", "x-mcp-header": "Urgent" },
          |    "notes":  { "type": "string" }
          |  }
          |}""".stripMargin
      )
      .flatMap(_.as[JsonObject])
      .fold(fail("bad schema", _), identity)

    val mapping = McpHeaders.extractParamHeaders(schema).fold(msg => fail(s"extract failed: $msg"), identity)
    val paramLookup: (String, Option[Json]) => Map[String, String] = (method, params) =>
      if method.startsWith("events/") && params.flatMap(_.hcursor.get[String]("name").toOption).contains("alerts") then mapping
      else Map.empty

    val app = McpHttp.routes(echoEventServer, McpHttp.Config(paramHeaders = paramLookup)).orNotFound
    val base = List(
      "MCP-Protocol-Version" -> (LatestProtocolVersion: String),
      "Mcp-Method"           -> "events/poll",
      "Mcp-Name"             -> "alerts",
      "Host"                 -> "localhost:5000"
    )
    val fullBody =
      s"""{"jsonrpc":"2.0","id":1,"method":"events/poll","params":{"name":"alerts","arguments":{"region":"us-west1","limit":10,"urgent":true,"notes":"ignored"},"_meta":$requestMetaStr}}"""
    val unicodeBody =
      s"""{"jsonrpc":"2.0","id":2,"method":"events/poll","params":{"name":"alerts","arguments":{"region":"東京"},"_meta":$requestMetaStr}}"""
    val absentBody =
      s"""{"jsonrpc":"2.0","id":3,"method":"events/poll","params":{"name":"alerts","arguments":{"notes":"only-unannotated"},"_meta":$requestMetaStr}}"""

    for
      (sOk, _) <- postRaw(
                    app,
                    fullBody,
                    base ++ List("Mcp-Param-Region" -> "us-west1", "Mcp-Param-Limit" -> "10", "Mcp-Param-Urgent" -> "true")
                  )
      (sUni, _) <- postRaw(
                     app,
                     unicodeBody,
                     base ++ List("Mcp-Param-Region" -> McpHeaders.encode("東京"))
                   )
      (sAbsOk, _) <- postRaw(app, absentBody, base)
      (sMiss, jMiss) <- postRaw(
                          app,
                          fullBody,
                          base ++ List("Mcp-Param-Limit" -> "10", "Mcp-Param-Urgent" -> "true")
                        )
      (sMis, jMis) <- postRaw(
                        app,
                        fullBody,
                        base ++ List("Mcp-Param-Region" -> "eu-west1", "Mcp-Param-Limit" -> "10", "Mcp-Param-Urgent" -> "true")
                      )
      (sDup, jDup) <- postRaw(
                        app,
                        fullBody,
                        base ++ List(
                          "Mcp-Param-Region" -> "us-west1",
                          "Mcp-Param-Region" -> "us-west1",
                          "Mcp-Param-Limit"  -> "10",
                          "Mcp-Param-Urgent" -> "true"
                        )
                      )
      (sBadB64, jBadB64) <- postRaw(
                              app,
                              unicodeBody,
                              base ++ List("Mcp-Param-Region" -> "=?base64?!!!?=")
                            )
      (sUnexp, jUnexp) <- postRaw(
                            app,
                            absentBody,
                            base ++ List("Mcp-Param-Region" -> "us-west1")
                          )
    yield
      assertEquals(sOk, Status.Ok)
      assertEquals(sUni, Status.Ok)
      assertEquals(sAbsOk, Status.Ok)
      assertEquals(sMiss, Status.BadRequest)
      assertEquals(errorCode(jMiss), Some(-32020))
      assertEquals(sMis, Status.BadRequest)
      assertEquals(errorCode(jMis), Some(-32020))
      assertEquals(sDup, Status.BadRequest)
      assertEquals(errorCode(jDup), Some(-32020))
      assertEquals(sBadB64, Status.BadRequest)
      assertEquals(errorCode(jBadB64), Some(-32020))
      assertEquals(sUnexp, Status.BadRequest)
      assertEquals(errorCode(jUnexp), Some(-32020))

  test("McpHttpClient attaches Mcp-Name and Mcp-Param-* headers across events/* methods and interoperates with McpHttp"):
    val mapping = Map("region" -> "Region", "count" -> "Count", "enabled" -> "Enabled")
    val lookup: (String, Option[Json]) => Map[String, String] = (method, params) =>
      if method != "events/list" && params.flatMap(_.hcursor.get[String]("name").toOption).contains("order.created") then mapping
      else Map.empty

    for
      captured <- Ref.of[IO, List[(String, Headers)]](Nil)
      routes = McpHttp.routes(echoEventServer, McpHttp.Config(paramHeaders = lookup)).orNotFound
      recording = HttpApp[IO] { req =>
                    val methodHdr = req.headers.get(McpHeaders.Method).map(_.head.value).getOrElse("")
                    captured.update(_ :+ (methodHdr, req.headers)) *> routes.run(req)
                  }
      transport = McpHttpClient.transport[IO](
                    Client.fromHttpApp(recording),
                    endpoint,
                    IO.pure(Headers.empty),
                    _ => IO.unit,
                    paramHeaders = lookup
                  )
      rList <- transport.request(new JsonRpcMessage.Request(RequestId.Num(1), "events/list", Some(Json.obj("_meta" -> metaJson))))
      rPoll <- transport.request(
                 new JsonRpcMessage.Request(
                   RequestId.Num(2),
                   "events/poll",
                   Some(
                     Json.obj(
                       "name"      -> Json.fromString("order.created"),
                       "arguments" -> Json.obj("region" -> Json.fromString("café-1"), "count" -> Json.fromInt(5), "enabled" -> Json.True),
                       "_meta"     -> metaJson
                     )
                   )
                 )
               )
      rSub <- transport.request(
                new JsonRpcMessage.Request(
                  RequestId.Num(3),
                  "events/subscribe",
                  Some(
                    Json.obj(
                      "name"      -> Json.fromString("order.created"),
                      "arguments" -> Json.obj("region" -> Json.fromString("us-east1"), "count" -> Json.Null),
                      "_meta"     -> metaJson
                    )
                  )
                )
              )
      rUnsub <- transport.request(
                  new JsonRpcMessage.Request(
                    RequestId.Num(4),
                    "events/unsubscribe",
                    Some(
                      Json.obj(
                        "name"      -> Json.fromString("order.created"),
                        "arguments" -> Json.obj("region" -> Json.fromString("us-east1")),
                        "_meta"     -> metaJson
                      )
                    )
                  )
                )
      staleTransport = McpHttpClient.transport[IO](
                         Client.fromHttpApp(routes),
                         endpoint,
                         IO.pure(Headers.empty),
                         _ => IO.unit
                       )
      rMismatch <- staleTransport.request(
                     new JsonRpcMessage.Request(
                       RequestId.Num(5),
                       "events/poll",
                       Some(
                         Json.obj(
                           "name"      -> Json.fromString("order.created"),
                           "arguments" -> Json.obj("region" -> Json.fromString("us-west1")),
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
        case other => fail(s"expected HeaderMismatch Failure, got $other")

      val byMethod = seen.toMap
      val listHdrs = byMethod.getOrElse("events/list", fail("missing events/list"))
      assertEquals(listHdrs.get(McpHeaders.Name), None)

      val pollHdrs = byMethod.getOrElse("events/poll", fail("missing events/poll"))
      assertEquals(pollHdrs.get(McpHeaders.Name).map(_.head.value), Some("order.created"))
      assertEquals(pollHdrs.get(McpHeaders.paramHeader("Region")).map(_.head.value), Some(McpHeaders.encode("café-1")))
      assertEquals(pollHdrs.get(McpHeaders.paramHeader("Count")).map(_.head.value), Some("5"))
      assertEquals(pollHdrs.get(McpHeaders.paramHeader("Enabled")).map(_.head.value), Some("true"))

      val subHdrs = byMethod.getOrElse("events/subscribe", fail("missing events/subscribe"))
      assertEquals(subHdrs.get(McpHeaders.paramHeader("Region")).map(_.head.value), Some("us-east1"))
      assertEquals(subHdrs.get(McpHeaders.paramHeader("Count")), None)
      assertEquals(subHdrs.get(McpHeaders.paramHeader("Enabled")), None)

  // ---------------------------------------------------------------------------
  // 4. events/stream SSE streaming, error-before-stream, and cancellation
  // ---------------------------------------------------------------------------

  test("events/stream returning an error before emitting notifications answers as plain JSON, not SSE"):
    val failingServer = customEventServer { (req, _) =>
      IO.pure(
        Some(
          JsonRpcMessage.Failure(
            Some(req.id),
            JsonRpcError(ErrorCode.InvalidParams, "unknown event type")
          )
        )
      )
    }
    val app = McpHttp.routes(failingServer).orNotFound
    val reqBody =
      s"""{"jsonrpc":"2.0","id":7,"method":"events/stream","params":{"name":"nope","_meta":$requestMetaStr}}"""
    val rawReq = Request[IO](Method.POST, uri"/mcp")
      .withEntity(reqBody)
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders(
        Header.Raw(CIString("Accept"), "application/json, text/event-stream"),
        Header.Raw(McpHeaders.ProtocolVersion, LatestProtocolVersion),
        Header.Raw(McpHeaders.Method, "events/stream"),
        Header.Raw(McpHeaders.Name, "nope"),
        Header.Raw(CIString("Host"), "localhost:5000")
      )

    for
      resp <- app.run(rawReq)
      ct    = resp.contentType.map(_.mediaType)
      transport = McpHttpClient.transport[IO](Client.fromHttpApp(app), endpoint)
      reply <- transport.request(
                 new JsonRpcMessage.Request(
                   RequestId.Num(7),
                   "events/stream",
                   Some(Json.obj("name" -> Json.fromString("nope"), "_meta" -> metaJson))
                 )
               )
    yield
      assertEquals(resp.status, Status.Ok)
      assertEquals(ct, Some(MediaType.application.json))
      reply match
        case JsonRpcMessage.Failure(Some(RequestId.Num(7)), err) =>
          assertEquals(err.code, ErrorCode.InvalidParams)
        case other => fail(s"expected Failure, got $other")

  test("events/stream delivers SSE notifications incrementally over an infinite stream and cancels the server fiber on client disconnect"):
    val streamReq = new JsonRpcMessage.Request(
      RequestId.Num(10),
      "events/stream",
      Some(Json.obj("name" -> Json.fromString("alerts"), "_meta" -> metaJson))
    )
    def streamMeta(id: RequestId): Json =
      Json.obj("io.modelcontextprotocol/subscriptionId" -> id.asJson)

    val activeNotif = new JsonRpcMessage.Notification(
      "notifications/events/active",
      Some(Json.obj("cursor" -> Json.fromString("c0"), "truncated" -> Json.False, "heartbeatMs" -> Json.fromInt(30000), "_meta" -> streamMeta(streamReq.id)))
    )
    val event1 = new JsonRpcMessage.Notification(
      "notifications/events/event",
      Some(
        Json.obj(
          "eventId"   -> Json.fromString("e1"),
          "name"      -> Json.fromString("alerts"),
          "timestamp" -> Json.fromString("2026-12-17T00:00:00Z"),
          "data"      -> Json.obj(),
          "cursor"    -> Json.fromString("c1"),
          "_meta"     -> streamMeta(streamReq.id)
        )
      )
    )
    val heartbeat = new JsonRpcMessage.Notification(
      "notifications/events/heartbeat",
      Some(Json.obj("cursor" -> Json.fromString("c1"), "_meta" -> streamMeta(streamReq.id)))
    )
    val event2 = new JsonRpcMessage.Notification(
      "notifications/events/event",
      Some(
        Json.obj(
          "eventId"   -> Json.fromString("e2"),
          "name"      -> Json.fromString("alerts"),
          "timestamp" -> Json.fromString("2026-12-17T00:00:05Z"),
          "data"      -> Json.obj(),
          "cursor"    -> Json.fromString("c2"),
          "_meta"     -> streamMeta(streamReq.id)
        )
      )
    )

    for
      serverPush     <- Queue.unbounded[IO, JsonRpcMessage.Notification]
      clientReceived <- Queue.unbounded[IO, JsonRpcMessage.Notification]
      serverCanceled <- Deferred[IO, Unit]
      server = customEventServer { (_, emit) =>
                 val loop: IO[Option[JsonRpcMessage]] =
                   emit(activeNotif) *>
                     fs2.Stream.fromQueueUnterminated(serverPush).evalMap(emit).compile.drain.as(None)
                 loop.onCancel(serverCanceled.complete(()).void)
               }
      app = McpHttp.routes(server).orNotFound
      transport = McpHttpClient.transport[IO](
                    streamingClient(app),
                    endpoint,
                    IO.pure(Headers.empty),
                    n => clientReceived.offer(n)
                  )
      clientFiber <- transport.request(streamReq).start
      // active arrives BEFORE anything else is pushed — proves incremental SSE delivery
      gotActive <- clientReceived.take.timeout(5.seconds)
      _          = assertEquals(gotActive.method: String, "notifications/events/active")
      _         <- serverPush.offer(event1)
      gotEvent1 <- clientReceived.take.timeout(5.seconds)
      _          = assertEquals(gotEvent1.method: String, "notifications/events/event")
      _         <- serverPush.offer(heartbeat)
      gotHb     <- clientReceived.take.timeout(5.seconds)
      _          = assertEquals(gotHb.method: String, "notifications/events/heartbeat")
      _         <- serverPush.offer(event2)
      gotEvent2 <- clientReceived.take.timeout(5.seconds)
      _          = assertEquals(gotEvent2.method: String, "notifications/events/event")
      // Cancelling the client request cancels the server handler fiber
      _ <- clientFiber.cancel.timeout(5.seconds)
      _ <- serverCanceled.get.timeout(5.seconds)
    yield ()

  test("McpHttp SSE response body cancels server fiber as soon as the consumer stops pulling"):
    val streamReqBody =
      s"""{"jsonrpc":"2.0","id":14,"method":"events/stream","params":{"name":"alerts","_meta":$requestMetaStr}}"""
    val activeNotif = new JsonRpcMessage.Notification(
      "notifications/events/active",
      Some(Json.obj("cursor" -> Json.Null, "truncated" -> Json.False, "heartbeatMs" -> Json.fromInt(30000)))
    )
    for
      serverCanceled <- Deferred[IO, Unit]
      server = customEventServer { (_, emit) =>
                 (emit(activeNotif) *> IO.never[Option[JsonRpcMessage]]).onCancel(serverCanceled.complete(()).void)
               }
      app = McpHttp.routes(server).orNotFound
      rawReq = Request[IO](Method.POST, uri"/mcp")
                 .withEntity(streamReqBody)
                 .withContentType(`Content-Type`(MediaType.application.json))
                 .putHeaders(
                   Header.Raw(CIString("Accept"), "text/event-stream"),
                   Header.Raw(McpHeaders.ProtocolVersion, LatestProtocolVersion),
                   Header.Raw(McpHeaders.Method, "events/stream"),
                   Header.Raw(McpHeaders.Name, "alerts"),
                   Header.Raw(CIString("Host"), "localhost:5000")
                 )
      resp   <- app.run(rawReq)
      _       = assertEquals(resp.status, Status.Ok)
      _       = assertEquals(resp.contentType.map(_.mediaType), Some(MediaType.`text/event-stream`))
      events <- resp.body.through(ServerSentEvent.decoder[IO]).take(1).compile.toList.timeout(5.seconds)
      _      <- serverCanceled.get.timeout(5.seconds)
    yield
      assertEquals(events.length, 1)
      assert(events.headOption.flatMap(_.data).exists(_.contains("notifications/events/active")))

  test("client disconnect before first SSE notification still cancels the server handler fiber"):
    for
      started        <- Deferred[IO, Unit]
      serverCanceled <- Deferred[IO, Unit]
      server = customEventServer { (_, _) =>
                 (started.complete(()) *> IO.never[Option[JsonRpcMessage]]).onCancel(serverCanceled.complete(()).void)
               }
      app       = McpHttp.routes(server).orNotFound
      transport = McpHttpClient.transport[IO](Client.fromHttpApp(app), endpoint)
      req = new JsonRpcMessage.Request(
              RequestId.Num(11),
              "events/stream",
              Some(Json.obj("name" -> Json.fromString("alerts"), "_meta" -> metaJson))
            )
      fiber <- transport.request(req).start
      _     <- started.get.timeout(5.seconds)
      _     <- fiber.cancel
      _     <- serverCanceled.get.timeout(5.seconds)
    yield ()

  test("events/stream server-initiated termination delivers terminated notification and final result"):
    val req = new JsonRpcMessage.Request(
      RequestId.Num(12),
      "events/stream",
      Some(Json.obj("name" -> Json.fromString("alerts"), "_meta" -> metaJson))
    )
    val active = new JsonRpcMessage.Notification(
      "notifications/events/active",
      Some(
        Json.obj(
          "cursor"      -> Json.Null,
          "truncated"   -> Json.False,
          "heartbeatMs" -> Json.fromInt(30000),
          "_meta"       -> Json.obj("io.modelcontextprotocol/subscriptionId" -> req.id.asJson)
        )
      )
    )
    val terminated = new JsonRpcMessage.Notification(
      "notifications/events/terminated",
      Some(
        Json.obj(
          "error" -> Json.obj("code" -> Json.fromInt(-32024), "message" -> Json.fromString("revoked")),
          "_meta" -> Json.obj("io.modelcontextprotocol/subscriptionId" -> req.id.asJson)
        )
      )
    )
    val finalResult = Json.obj(
      "resultType" -> Json.fromString("complete"),
      "_meta"      -> Json.obj("io.modelcontextprotocol/subscriptionId" -> req.id.asJson)
    )

    val server = customEventServer { (r, emit) =>
      emit(active) *> emit(terminated) *> IO.pure(Some(JsonRpcMessage.Success(r.id, finalResult)))
    }
    val app = McpHttp.routes(server).orNotFound

    for
      seen <- Ref.of[IO, List[String]](Nil)
      transport = McpHttpClient.transport[IO](
                    Client.fromHttpApp(app),
                    endpoint,
                    IO.pure(Headers.empty),
                    n => seen.update(_ :+ (n.method: String))
                  )
      reply  <- transport.request(req)
      notifs <- seen.get
    yield
      assertEquals(notifs, List("notifications/events/active", "notifications/events/terminated"))
      assertEquals(reply, JsonRpcMessage.Success(req.id, finalResult))

  test("events/stream closing without a final result still delivers prior notifications and ends with Closed"):
    val req = new JsonRpcMessage.Request(
      RequestId.Num(13),
      "events/stream",
      Some(Json.obj("name" -> Json.fromString("alerts"), "_meta" -> metaJson))
    )
    val active = new JsonRpcMessage.Notification(
      "notifications/events/active",
      Some(
        Json.obj(
          "cursor"      -> Json.Null,
          "truncated"   -> Json.False,
          "heartbeatMs" -> Json.fromInt(30000),
          "_meta"       -> Json.obj("io.modelcontextprotocol/subscriptionId" -> req.id.asJson)
        )
      )
    )
    val server = customEventServer { (_, emit) =>
      emit(active).as(None)
    }
    val app = McpHttp.routes(server).orNotFound

    for
      seen <- Ref.of[IO, List[String]](Nil)
      transport = McpHttpClient.transport[IO](
                    Client.fromHttpApp(app),
                    endpoint,
                    IO.pure(Headers.empty),
                    n => seen.update(_ :+ (n.method: String))
                  )
      outcome <- transport.request(req).attempt
      notifs  <- seen.get
    yield
      assertEquals(notifs, List("notifications/events/active"))
      assert(outcome.left.exists(_.isInstanceOf[McpClientError.Closed]), outcome.toString)

  test("McpHttp.routes with effectful paramHeadersF merges with Config.paramHeaders and updates per request"):
    for
      dynamicMap <- Ref.of[IO, Map[String, String]](Map.empty)
      baseConfig = McpHttp.Config(paramHeaders = (method, _) =>
                     if method == "tools/call" then Map("tenant" -> "Tenant") else Map.empty
                   )
      app = McpHttp
              .routes(
                echoEventServer,
                baseConfig,
                (method, _) => if method == "events/poll" then dynamicMap.get else IO.pure(Map.empty)
              )
              .orNotFound
      pollBody = Wire.encode(
                   new JsonRpcMessage.Request(
                     RequestId.Num(99),
                     "events/poll",
                     Some(
                       Json.obj(
                         "name"      -> Json.fromString("alerts"),
                         "arguments" -> Json.obj("region" -> Json.fromString("us-east1")),
                         "_meta"     -> metaJson
                       )
                     )
                   )
                 )
      req = Request[IO](Method.POST, uri"/mcp")
              .withEntity(pollBody)
              .withContentType(headers.`Content-Type`(MediaType.application.json))
              .putHeaders(
                Header.Raw(McpHeaders.ProtocolVersion, LatestProtocolVersion),
                Header.Raw(McpHeaders.Method, "events/poll"),
                Header.Raw(McpHeaders.Name, "alerts")
              )
      r1 <- app.run(req)
      _  <- dynamicMap.set(Map("region" -> "Region"))
      r2 <- app.run(req)
      r3 <- app.run(req.putHeaders(Header.Raw(McpHeaders.paramHeader("Region"), "us-east1")))
      _  <- dynamicMap.set(Map.empty)
      r4 <- app.run(req)
    yield
      assertEquals(r1.status, Status.Ok)
      assertEquals(r2.status, Status.BadRequest)
      assertEquals(r3.status, Status.Ok)
      assertEquals(r4.status, Status.Ok)

  private val floodBody =
    s"""{"jsonrpc":"2.0","id":21,"method":"tools/list","params":{"_meta":$requestMetaStr}}"""

  private def floodRequest: Request[IO] =
    Request[IO](Method.POST, uri"/mcp")
      .withEntity(floodBody)
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders(
        Header.Raw(CIString("Accept"), "application/json, text/event-stream"),
        Header.Raw(McpHeaders.ProtocolVersion, LatestProtocolVersion),
        Header.Raw(McpHeaders.Method, "tools/list"),
        Header.Raw(CIString("Host"), "localhost")
      )

  private val tick = new JsonRpcMessage.Notification("notifications/progress", Some(Json.obj()))

  test("a client that does not read holds its own request back, and all it was sent still arrives"):
    for
      sent <- Ref.of[IO, Int](0)
      total = 1000
      server = customEventServer { (req, emit) =>
                 (emit(tick) *> sent.update(_ + 1)).replicateA_(total).as(Some(JsonRpcMessage.Success(req.id, Json.obj())))
               }
      resp   <- McpHttp.routes[IO](server).orNotFound.run(floodRequest)
      _      <- IO.sleep(200.millis)
      stuck  <- sent.get
      body   <- resp.bodyText.compile.string.timeout(10.seconds)
    yield
      assert(stuck <= McpHttp.MaxQueuedNotifications + 2, s"$stuck notifications were queued")
      assertEquals(body.split("notifications/progress", -1).length - 1, total)
      assert(body.contains("\"result\""), "the reply is last")

  test("hanging up cancels a request that is waiting for room, even in an uncancelable emit"):
    for
      cancelled <- Deferred[IO, Unit]
      server = customEventServer { (_, emit) =>
                 IO.uncancelable(_ => emit(tick)).foreverM.onCancel(cancelled.complete(()).void)
               }
      resp <- McpHttp.routes[IO](server).orNotFound.run(floodRequest)
      _    <- IO.sleep(200.millis)
      _    <- resp.body.take(1).compile.drain.timeout(5.seconds)
      _    <- cancelled.get.timeout(5.seconds)
    yield ()
