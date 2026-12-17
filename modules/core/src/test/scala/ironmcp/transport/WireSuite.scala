package ironmcp
package transport

import scala.concurrent.duration.*
import cats.ApplicativeThrow
import cats.effect.{Deferred, IO}
import cats.effect.std.Queue
import fs2.Stream
import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.client.{ClientTransport, InputHandlers, McpClient}
import ironmcp.protocol.*
import ironmcp.server.{McpServer, NotificationSink, ServerHandler}
import munit.CatsEffectSuite

/** Wire's encoding rules, and Stdio.pipe's framing of good and bad lines. */
class WireSuite extends CatsEffectSuite:

  test("JSON that is not a JSON-RPC message is -32600, with the decoder's reason as data"):
    Wire.decode("""{"hello":"world"}""") match
      case Left(error) =>
        assertEquals(error.code, ErrorCode.InvalidRequest)
        assert(error.data.exists(_.isString), error.toString)
      case Right(other) => fail(s"decoded: $other")

  test("a request with null id or a response with both result and error is -32600"):
    List(
      """{"jsonrpc":"2.0","id":null,"method":"ping"}""",
      """{"jsonrpc":"2.0","id":1,"result":{},"error":{"code":-32600,"message":"bad"}}"""
    ).foreach { raw =>
      Wire.decode(raw) match
        case Left(error)  => assertEquals(error.code, ErrorCode.InvalidRequest, raw)
        case Right(other) => fail(s"decoded $raw as $other")
    }

  test("an error before the id is known is answered against a null id"):
    val line = Wire.errorResponse(JsonRpcError(ErrorCode.ParseError, "bad"))
    val json = parse(line).fold(fail("the error is not JSON", _), identity).hcursor
    assertEquals(json.downField("id").focus, Some(Json.Null))
    assertEquals(json.downField("error").get[Int]("code"), Right(-32700))

  test("an empty decoder message is replaced, since JSON-RPC errors need one"):
    assertEquals(Wire.nonEmpty("") : String, "unspecified error")
    assertEquals(Wire.nonEmpty("why") : String, "why")

  test("every message kind survives encode and decode"):
    val messages = List[JsonRpcMessage](
      JsonRpcMessage.Request(RequestId.Text("a"), "tools/list", Some(Json.obj())),
      JsonRpcMessage.Notification("notifications/progress", Some(Json.obj("progress" -> Json.fromInt(1)))),
      JsonRpcMessage.Success(RequestId.Num(2), Json.obj("ok" -> Json.True)),
      JsonRpcMessage.Failure(Some(RequestId.Num(3)), JsonRpcError(ErrorCode.InternalError, "internal error"))
    )
    messages.foreach(m => assertEquals(Wire.decode(Wire.encode(m)), Right(m)))

  test("Stdio.pipe answers a malformed line with a parse error and skips blank ones"):
    val server = McpServer[IO](info = Implementation(name = "wire", version = "1"))
    Stream("", "   ", "{not json", """{"jsonrpc":"2.0","method":"notifications/initialized"}""")
      .through(Stdio.pipe(server))
      .compile
      .toList
      .map { lines =>
        assertEquals(lines.size, 1)
        assertEquals(parse(lines.head).flatMap(_.hcursor.downField("error").get[Int]("code")), Right(-32700))
      }

  test("Wire.encode preserves intentional nulls in user payloads while protocol models omit None fields"):
    val id      = RequestId.Num(1)
    val metaKey: MetaKey = "custom"
    val meta    = RequestMeta(LatestProtocolVersion, ClientCapabilities.none, extra = Map(metaKey -> Json.Null))
    val callReq = JsonRpcMessage.Request(
      id,
      "tools/call",
      Some(CallToolParams("echo", meta, arguments = Some(JsonObject("value" -> Json.Null))).asJson)
    )
    val callWire = parse(Wire.encode(callReq)).fold(fail("not JSON", _), identity).hcursor
    assertEquals(callWire.downField("params").downField("arguments").downField("value").focus, Some(Json.Null))
    assertEquals(callWire.downField("params").downField("_meta").downField("custom").focus, Some(Json.Null))
    assertEquals(callWire.downField("params").downField("requestState").focus, None)

    val toolRes = JsonRpcMessage.Success(
      id,
      CallToolResult(
        List(ContentBlock.Text("ok")),
        structuredContent = Some(JsonObject("nested" -> Json.Null)),
        _meta = Some(ResultMeta(extra = Map(metaKey -> Json.Null)))
      ).asJson
    )
    val resWire = parse(Wire.encode(toolRes)).fold(fail("not JSON", _), identity).hcursor
    assertEquals(resWire.downField("result").downField("structuredContent").downField("nested").focus, Some(Json.Null))
    assertEquals(resWire.downField("result").downField("_meta").downField("custom").focus, Some(Json.Null))
    assertEquals(resWire.downField("result").downField("isError").focus, None)

    val errMsg = JsonRpcMessage.Failure(
      Some(id),
      JsonRpcError(ErrorCode.InvalidParams, "bad", Some(Json.obj("detail" -> Json.Null)))
    )
    val errWire = parse(Wire.encode(errMsg)).fold(fail("not JSON", _), identity).hcursor
    assertEquals(errWire.downField("error").downField("data").downField("detail").focus, Some(Json.Null))

    val elicitRes = JsonRpcMessage.Success(id, ElicitResult(ElicitAction.Accept, Some(JsonObject("note" -> Json.Null))).asJson)
    val elicitWire = parse(Wire.encode(elicitRes)).fold(fail("not JSON", _), identity).hcursor
    assertEquals(elicitWire.downField("result").downField("content").downField("note").focus, Some(Json.Null))

  test("McpClient.answer preserves explicit nulls in ElicitResult.content"):
    val transport = new ClientTransport[IO]:
      def request(message: JsonRpcMessage.Request)     = IO.pure(JsonRpcMessage.Success(message.id, Json.obj()))
      def notify(message: JsonRpcMessage.Notification) = IO.unit
    val handlers = InputHandlers.elicitation[IO](_ => IO.pure(ElicitResult(ElicitAction.Accept, Some(JsonObject("note" -> Json.Null)))))
    for
      client <- McpClient[IO](transport, handlers = handlers)
      answer <- client.answer("form", InputRequest.elicit(ElicitFormParams("hi", ObjectSchema.empty)).asJson)
    yield assertEquals(answer.hcursor.downField("content").downField("note").focus, Some(Json.Null))

  test("Stdio.pipe runs requests concurrently without blocking stdin and cancels on notifications/cancelled"):
    for
      started   <- Deferred[IO, Unit]
      cancelled <- Deferred[IO, Unit]
      inQueue   <- Queue.unbounded[IO, Option[String]]
      handler = new ServerHandler[IO]:
        def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = handleEmitting(message, NotificationSink.discard[IO])
        def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
          handleEmittingRecovering(message, NotificationSink.discard[IO])
        override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
          message match
            case JsonRpcMessage.Request(id, method, _) if (method: String) == "events/stream" =>
              (started.complete(()) *> emit(JsonRpcMessage.Notification("notifications/events/active", None)) *> IO.never)
                .onCancel(cancelled.complete(()).void)
                .as(Some(JsonRpcMessage.Success(id, Json.obj())))
            case JsonRpcMessage.Request(id, _, _) =>
              IO.pure(Some(JsonRpcMessage.Success(id, Json.obj("ok" -> Json.True))))
            case _ => IO.pure(None)
        override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
            ApplicativeThrow[IO]
        ): IO[Option[JsonRpcMessage]] = handleEmitting(message, emit)

      streamReq = """{"jsonrpc":"2.0","id":1,"method":"events/stream","params":{}}"""
      fastReq   = """{"jsonrpc":"2.0","id":2,"method":"fast/ping","params":{}}"""
      cancelReq = """{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1,"reason":"done"}}"""
      badCancel = """{"jsonrpc":"2.0","method":"notifications/cancelled","params":{}}"""
      output   <- Stream
                    .fromQueueNoneTerminated(inQueue)
                    .through(Stdio.pipe(handler))
                    .concurrently(
                      Stream.eval(
                        inQueue.offer(Some(streamReq)) *>
                          started.get *>
                          inQueue.offer(Some(fastReq)) *>
                          inQueue.offer(Some(badCancel)) *>
                          inQueue.offer(Some(cancelReq)) *>
                          cancelled.get *>
                          inQueue.offer(None)
                      )
                    )
                    .compile
                    .toList
    yield
      val msgs = output.map(l => Wire.decode(l).fold(e => fail(s"bad wire: $e"), identity))
      assert(msgs.contains(JsonRpcMessage.Notification("notifications/events/active", None)), msgs.toString)
      assert(msgs.contains(JsonRpcMessage.Success(RequestId.Num(2), Json.obj("ok" -> Json.True))), msgs.toString)
      // Cancelled request 1 MUST NOT receive a reply
      assert(!msgs.exists {
        case JsonRpcMessage.Success(RequestId.Num(1), _)        => true
        case JsonRpcMessage.Failure(Some(RequestId.Num(1)), _)  => true
        case _                                                  => false
      }, s"cancelled request got reply: $msgs")

  test("Stdio.pipe cancels in-flight request fibers when the output stream terminates early"):
    for
      started   <- Deferred[IO, Unit]
      cancelled <- Deferred[IO, Unit]
      handler = new ServerHandler[IO]:
        def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = handleEmitting(message, NotificationSink.discard[IO])
        def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
          handleEmittingRecovering(message, NotificationSink.discard[IO])
        override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
          message match
            case JsonRpcMessage.Request(id, _, _) =>
              (started.complete(()) *> emit(JsonRpcMessage.Notification("notifications/events/active", None)) *> IO.never)
                .onCancel(cancelled.complete(()).void)
                .as(Some(JsonRpcMessage.Success(id, Json.obj())))
            case _ => IO.pure(None)
        override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
            ApplicativeThrow[IO]
        ): IO[Option[JsonRpcMessage]] = handleEmitting(message, emit)

      streamReq = """{"jsonrpc":"2.0","id":1,"method":"events/stream","params":{}}"""
      taken <- (Stream.emit(streamReq) ++ Stream.never[IO]).through(Stdio.pipe(handler)).take(1).compile.toList
      _     <- cancelled.get
    yield assertEquals(taken.size, 1)

  test("Stdio.pipe drains in-flight requests on EOF before closing"):
    for
      started <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      handler = new ServerHandler[IO]:
        def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = handleEmitting(message, NotificationSink.discard[IO])
        def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
          handleEmittingRecovering(message, NotificationSink.discard[IO])
        override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
          message match
            case JsonRpcMessage.Request(id, _, _) =>
              started.complete(()) *> release.get.as(Some(JsonRpcMessage.Success(id, Json.obj("drained" -> Json.True))))
            case _ => IO.pure(None)
        override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
            ApplicativeThrow[IO]
        ): IO[Option[JsonRpcMessage]] = handleEmitting(message, emit)

      req = """{"jsonrpc":"2.0","id":7,"method":"slow/op","params":{}}"""
      out <- Stream
               .emit(req)
               .covary[IO]
               .through(Stdio.pipe(handler))
               .concurrently(Stream.eval(started.get *> IO.sleep(25.millis) *> release.complete(())))
               .compile
               .toList
    yield
      val msgs = out.map(l => Wire.decode(l).fold(e => fail(s"bad wire: $e"), identity))
      assertEquals(msgs, List(JsonRpcMessage.Success(RequestId.Num(7), Json.obj("drained" -> Json.True))))
