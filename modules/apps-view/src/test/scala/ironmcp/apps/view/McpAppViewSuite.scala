package ironmcp.apps.view

import cats.effect.{IO, Ref, Resource}
import io.circe.*
import io.circe.parser.parse
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import munit.CatsEffectSuite

import scala.concurrent.duration.*

/** The View side of MCP Apps against a scripted host, over the in-memory port. */
class McpAppViewSuite extends CatsEffectSuite:

  private val appInfo = Implementation(name = "test-view", version = "1.0.0")

  /** `ui/initialize`'s answer, spec-shaped, as a 2025-era host would send it. */
  private val initResult = parse("""{
    "protocolVersion": "2026-01-26",
    "hostInfo": {"name": "test-host", "version": "2.0.0"},
    "hostCapabilities": {"openLinks": {}, "serverTools": {"listChanged": true}, "message": {"text": {}}},
    "hostContext": {
      "theme": "dark",
      "displayMode": "inline",
      "availableDisplayModes": ["inline", "fullscreen"],
      "containerDimensions": {"maxHeight": 600, "width": 400},
      "locale": "en-GB",
      "platform": "desktop",
      "styles": {"variables": {"--color-text-primary": "#eee", "--color-text-secondary": null}, "css": {"fonts": "@import url(x);"}},
      "toolInfo": {"id": 7, "tool": {"name": "get_system_health", "inputSchema": {"type": "object"}}},
      "x-host-extra": 42
    }
  }""").fold(fail("initResult is not JSON", _), identity)

  private final case class Session(host: HostPort.InMemory[IO], view: McpAppView[IO], initialize: Json)

  /** Connects a View, answering its `ui/initialize` as the host. */
  private def session(
      onTeardown: IO[Unit] = IO.unit,
      tools: Option[ViewToolProvider[IO]] = None,
      initializeResult: Json = initResult
  ): Resource[IO, Session] =
    for
      host <- Resource.eval(HostPort.inMemory[IO])
      init <- Resource.eval(IO.deferred[Json])
      _ <- (for
             request <- host.fromView
             _       <- init.complete(request)
             _       <- host.toView(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> request.hcursor.downField("id").focus.getOrElse(fail("the request has no id")), "result" -> initializeResult))
           yield ()).background
      view    <- McpAppView.connect[IO](appInfo, host.port, onTeardown = onTeardown, tools = tools)
      request <- Resource.eval(init.get)
    yield Session(host, view, request)

  private def method(message: Json): Option[String] = message.hcursor.get[String]("method").toOption
  private def notification(name: String, params: Json): Json =
    Json.obj("jsonrpc" -> "2.0".asJson, "method" -> name.asJson, "params" -> params)
  private def respond(to: Json, result: Json): Json =
    Json.obj("jsonrpc" -> "2.0".asJson, "id" -> to.hcursor.downField("id").focus.getOrElse(fail("the request has no id")), "result" -> result)

  test("the handshake: ui/initialize with the app's info, then initialized"):
    session().use { s =>
      s.host.fromView.map { initialized =>
        assertEquals(method(s.initialize), Some("ui/initialize"))
        val params = s.initialize.hcursor.downField("params")
        assertEquals(params.get[String]("protocolVersion"), Right("2026-01-26"))
        assertEquals(params.downField("appInfo").focus, Some(Json.obj("name" -> "test-view".asJson, "version" -> "1.0.0".asJson)))
        assertEquals(params.get[JsonObject]("appCapabilities"), Right(JsonObject.empty))
        assertEquals(method(initialized), Some("ui/notifications/initialized"))
        assertEquals((s.view.hostInfo.name: String), "test-host")
        assert(s.view.hostCapabilities.openLinks.isDefined)
        assertEquals(s.view.hostCapabilities.serverTools.flatMap(_.listChanged), Some(true))
      }
    }

  test("the host context decodes, keeping unknown keys and skipping undefined variables"):
    session().use { s =>
      s.view.hostContext.get.map { context =>
        assertEquals(context.theme, Some(Theme.dark))
        assertEquals(context.displayMode, Some(DisplayMode.`inline`))
        assertEquals(context.containerDimensions, Some(ContainerDimensions(width = Some(400), maxHeight = Some(600))))
        assertEquals(context.platform, Some(Platform.desktop))
        assertEquals(context.styles.map(_.variables), Some(Map("--color-text-primary" -> "#eee")))
        assertEquals(context.styles.flatMap(_.fonts), Some("@import url(x);"))
        assertEquals(context.toolInfo.map(t => (t.tool.name: String)), Some("get_system_health"))
        assertEquals(context.raw("x-host-extra"), Some(Json.fromInt(42)))
      }
    }

  test("host-context-changed merges key by key; a field it cannot read is absent, not an error"):
    session().use { s =>
      for
        _       <- s.host.fromView
        _       <- s.host.toView(notification("ui/notifications/host-context-changed", Json.obj("theme" -> "light".asJson, "platform" -> "toaster".asJson)))
        context <- s.view.hostContext.discrete.find(_.theme.contains(Theme.light)).compile.lastOrError.timeout(2.seconds)
      yield
        assertEquals(context.locale, Some("en-GB"))
        assertEquals(context.platform, None)
    }

  test("tool input, partial input, result and cancellation arrive as events, in order"):
    session().use { s =>
      val result = Json.obj(
        "content"           -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> "3/4 services healthy.".asJson)),
        "structuredContent" -> Json.obj("healthy" -> 3.asJson)
      )
      for
        _ <- s.host.fromView
        _ <- s.host.toView(notification("ui/notifications/tool-input-partial", Json.obj("arguments" -> Json.obj("city" -> "Os".asJson))))
        _ <- s.host.toView(notification("ui/notifications/tool-input", Json.obj("arguments" -> Json.obj("city" -> "Oslo".asJson))))
        _ <- s.host.toView(notification("ui/notifications/tool-result", result))
        _ <- s.host.toView(notification("ui/notifications/tool-result", Json.obj("content" -> "nope".asJson)))
        _ <- s.host.toView(notification("ui/notifications/tool-cancelled", Json.obj("reason" -> "user".asJson)))
        events <- s.view.events.take(5).compile.toList.timeout(2.seconds)
      yield events match
        case List(
              HostEvent.ToolInputPartial(partial),
              HostEvent.ToolInput(input),
              HostEvent.ToolResult(toolResult),
              HostEvent.Unreadable(unreadable, _, _),
              HostEvent.ToolCancelled(reason)
            ) =>
          assertEquals(partial("city"), Some("Os".asJson))
          assertEquals(input("city"), Some("Oslo".asJson))
          assertEquals(toolResult.textContent, "3/4 services healthy.")
          assertEquals(toolResult.structuredAs[JsonObject].map(_("healthy")), Right(Some(3.asJson)))
          assertEquals(unreadable, "ui/notifications/tool-result")
          assertEquals(reason, Some("user"))
        case other => fail(s"unexpected events: $other")
    }

  test("callServerTool goes through the host as tools/call; an older server's result still decodes"):
    session().use { s =>
      for
        _       <- s.host.fromView
        call    <- s.view.callServerTool("refresh_health").start
        request <- s.host.fromView
        _       <- s.host.toView(respond(request, Json.obj("content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> "Refreshed".asJson)))))
        result  <- call.joinWithNever
      yield
        assertEquals(method(request), Some("tools/call"))
        assertEquals(request.hcursor.downField("params").focus, Some(Json.obj("name" -> "refresh_health".asJson, "arguments" -> Json.obj())))
        assertEquals(result.textContent, "Refreshed")
        assert(!result.failed)
    }

  test("a JSON-RPC error from the host fails the call with McpAppViewError"):
    session().use { s =>
      for
        _       <- s.host.fromView
        call    <- s.view.callServerTool("missing", JsonObject("x" -> 1.asJson)).attempt.start
        request <- s.host.fromView
        _ <- s.host.toView(
               Json.obj(
                 "jsonrpc" -> "2.0".asJson,
                 "id"      -> request.hcursor.downField("id").focus.getOrElse(fail("the request has no id")),
                 "error"   -> Json.obj("code" -> (-32602).asJson, "message" -> "Unknown tool: missing".asJson)
               )
             )
        result <- call.joinWithNever
      yield result match
        case Left(McpAppViewError(failed, error)) =>
          assertEquals(failed, "tools/call")
          assertEquals(error.code, ErrorCode.InvalidParams)
        case other => fail(s"expected an McpAppViewError, got $other")
    }

  test("readServerResource fills the fields 2026-07-28 adds"):
    session().use { s =>
      for
        _       <- s.host.fromView
        read    <- s.view.readServerResource("ui://health/dashboard.html").start
        request <- s.host.fromView
        _ <- s.host.toView(
               respond(request, Json.obj("contents" -> Json.arr(Json.obj("uri" -> "ui://health/dashboard.html".asJson, "text" -> "<html>".asJson))))
             )
        result <- read.joinWithNever
      yield
        assertEquals(method(request), Some("resources/read"))
        assertEquals(result.contents.size, 1)
    }

  test("ui/resource-teardown runs the handler before it is answered; unknown requests get -32601; ping is answered"):
    Ref.of[IO, Boolean](false).flatMap { tornDown =>
      session(onTeardown = tornDown.set(true)).use { s =>
        for
          _        <- s.host.fromView
          _        <- s.host.toView(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> "t1".asJson, "method" -> "ui/resource-teardown".asJson, "params" -> Json.obj()))
          teardown <- s.host.fromView
          wasDown  <- tornDown.get
          _        <- s.host.toView(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> 9.asJson, "method" -> "tools/list".asJson))
          unknown  <- s.host.fromView
          _        <- s.host.toView(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> 10.asJson, "method" -> "ping".asJson))
          ping     <- s.host.fromView
        yield
          assertEquals(teardown, Json.obj("jsonrpc" -> "2.0".asJson, "id" -> "t1".asJson, "result" -> Json.obj()))
          assert(wasDown)
          assertEquals(unknown.hcursor.downField("error").get[Int]("code"), Right(-32601))
          assertEquals(ping.hcursor.get[JsonObject]("result"), Right(JsonObject.empty))
      }
    }

  test("View requests and notifications leave out absent fields"):
    session().use { s =>
      for
        _       <- s.host.fromView
        _       <- s.view.sendSizeChanged(None, Some(480))
        size    <- s.host.fromView
        _       <- s.view.log(LoggingLevel.info, "hello".asJson)
        log     <- s.host.fromView
        message <- s.view.sendMessage(List(ContentBlock.Text("Show me more"))).start
        request <- s.host.fromView
        _       <- s.host.toView(respond(request, Json.obj("isError" -> true.asJson)))
        sent    <- message.joinWithNever
        mode    <- s.view.requestDisplayMode(DisplayMode.fullscreen).start
        modeReq <- s.host.fromView
        _       <- s.host.toView(respond(modeReq, Json.obj("mode" -> "fullscreen".asJson)))
        chosen  <- mode.joinWithNever
      yield
        assertEquals(size.hcursor.downField("params").focus, Some(Json.obj("height" -> 480.asJson)))
        assertEquals(log.hcursor.downField("params").focus, Some(Json.obj("level" -> "info".asJson, "data" -> "hello".asJson)))
        assertEquals(
          request.hcursor.downField("params").focus,
          Some(Json.obj("role" -> "user".asJson, "content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> "Show me more".asJson))))
        )
        assert(!sent, "the host refused the message")
        assertEquals(chosen, DisplayMode.fullscreen)
    }

  test("structuredAs rejects data that does not decode"):
    final case class Health(healthy: Int) derives Decoder
    val result = CallToolResult.structured("x", JsonObject("healthy" -> "lots".asJson))
    assert(result.structuredAs[Health].isLeft)
    assert(CallToolResult.text("x").structuredAs[Health].isLeft)
    assertEquals(CallToolResult.structured("x", JsonObject("healthy" -> 3.asJson)).structuredAs[Health], Right(Health(3)))

  private final case class NoArgs() derives Decoder, JsonSchemaOf
  private final case class SetAllocation(categoryId: String, percent: Double) derives Decoder, JsonSchemaOf
  private final case class Allocation(categoryId: String, percent: Double) derives Codec.AsObject, JsonSchemaOf

  private def hostRequest(id: Int, method: String, params: Json): Json =
    Json.obj("jsonrpc" -> "2.0".asJson, "id" -> id.asJson, "method" -> method.asJson, "params" -> params)

  private def call(id: Int, name: String, arguments: Json = Json.obj()): Json =
    hostRequest(id, "tools/call", Json.obj("name" -> name.asJson, "arguments" -> arguments))

  private def errorCode(reply: Json): Option[Int] = reply.hcursor.downField("error").get[Int]("code").toOption

  test("View tools: declared, listed, called with decoded arguments; failures are isError, unknown and disabled are -32602"):
    ViewTools
      .of[IO](
        ViewTool[SetAllocation]("set-allocation", "Sets one category's share.")(args => IO.pure(Allocation(args.categoryId, args.percent))),
        ViewTool[NoArgs]("boom", "Always fails.")(_ => IO.raiseError[String](RuntimeException("nope")))
      )
      .flatMap { tools =>
        session(tools = Some(tools)).use { s =>
          for
            _       <- s.host.fromView
            _       <- s.host.toView(hostRequest(1, "tools/list", Json.obj()))
            listed  <- s.host.fromView
            _       <- s.host.toView(call(2, "set-allocation", Json.obj("categoryId" -> "rd".asJson, "percent" -> 30.asJson)))
            called  <- s.host.fromView
            _       <- s.host.toView(call(3, "set-allocation", Json.obj("percent" -> "lots".asJson)))
            invalid <- s.host.fromView
            _       <- s.host.toView(call(4, "boom"))
            failed  <- s.host.fromView
            _       <- s.host.toView(call(5, "missing"))
            missing <- s.host.fromView
            _       <- tools.disable("boom")
            changed <- s.host.fromView
            _       <- s.host.toView(call(6, "boom"))
            hidden  <- s.host.fromView
          yield
            val declared = s.initialize.hcursor.downField("params").downField("appCapabilities").downField("tools")
            assertEquals(declared.get[Boolean]("listChanged"), Right(true))
            val defs = listed.hcursor.downField("result").get[List[Json]]("tools").fold(fail("tools/list has no tools", _), identity)
            assertEquals(defs.flatMap(_.hcursor.get[String]("name").toOption), List("set-allocation", "boom"))
            val first = defs.head.hcursor
            assertEquals(first.downField("inputSchema").downField("properties").keys.map(_.toList), Some(List("categoryId", "percent")))
            assert(first.downField("outputSchema").succeeded, "a structured output declares its schema")
            val result = called.hcursor.downField("result")
            assertEquals(result.downField("structuredContent").focus, Some(Json.obj("categoryId" -> "rd".asJson, "percent" -> 30.0.asJson)))
            assert(!result.downField("resultType").succeeded, "MCP's CallToolResult, without 2026 result fields")
            assertEquals(invalid.hcursor.downField("result").get[Boolean]("isError"), Right(true))
            assertEquals(failed.hcursor.downField("result").get[Boolean]("isError"), Right(true))
            assert(failed.hcursor.downField("result").downField("content").downArray.get[String]("text").exists(_.contains("nope")))
            assertEquals(errorCode(missing), Some(-32602))
            assertEquals(method(changed), Some("notifications/tools/list_changed"))
            assertEquals(errorCode(hidden), Some(-32602))
        }
      }

  test("a tool result's structured content keeps its nulls"):
    final case class Info(code: Option[String], height: Int) derives Encoder.AsObject, JsonSchemaOf
    val tool = ViewTool[NoArgs]("get-scene-info", "Scene info.")(_ =>
      IO.pure(CallToolResult(List(ContentBlock.Text("info")), Some(JsonObject("code" -> Json.Null, "height" -> 400.asJson))))
    )
    ViewTools.of[IO](tool).flatMap { tools =>
      session(tools = Some(tools)).use { s =>
        for
          _     <- s.host.fromView
          _     <- s.host.toView(call(1, "get-scene-info"))
          reply <- s.host.fromView
        yield assertEquals(
          reply.hcursor.downField("result").downField("structuredContent").focus,
          Some(Json.obj("code" -> Json.Null, "height" -> 400.asJson))
        )
      }
    }

  test("listServerResources goes through the host as resources/list; createSamplingMessage as sampling/createMessage"):
    session().use { s =>
      for
        _        <- s.host.fromView
        list     <- s.view.listServerResources().start
        listReq  <- s.host.fromView
        _        <- s.host.toView(respond(listReq, Json.obj("resources" -> Json.arr(Json.obj("uri" -> "videos://bunny-1mb".asJson, "name" -> "video-bunny-1mb".asJson)))))
        listed   <- list.joinWithNever
        sample   <- s.view.createSamplingMessage(CreateMessageParams(List(SamplingMessage(Role.user, ContentBlock.Text("Hi"))), maxTokens = 50)).start
        sampleReq <- s.host.fromView
        _ <- s.host.toView(
               respond(sampleReq, Json.obj("role" -> "assistant".asJson, "content" -> Json.obj("type" -> "text".asJson, "text" -> "Hello".asJson), "model" -> "m".asJson))
             )
        sampled <- sample.joinWithNever
      yield
        assertEquals(method(listReq), Some("resources/list"))
        assertEquals(listReq.hcursor.downField("params").focus, Some(Json.obj()))
        assertEquals(listed.resources.map(r => (r.uri: String)), List("videos://bunny-1mb"))
        assertEquals(method(sampleReq), Some("sampling/createMessage"))
        assertEquals(sampleReq.hcursor.downField("params").get[Int]("maxTokens"), Right(50))
        assertEquals((sampled.model: String), "m")
    }

  test("cancellation: a View request that times out tells the host; the host's notifications/cancelled stops a View tool"):
    Ref.of[IO, Boolean](false).flatMap { stopped =>
      val hang = ViewTool[NoArgs]("hang", "Never finishes.")(_ => IO.never[String].onCancel(stopped.set(true)))
      ViewTools.of[IO](hang).flatMap { tools =>
        session(tools = Some(tools)).use { s =>
          for
            _         <- s.host.fromView
            slow      <- s.view.callServerTool("slow").timeout(200.millis).attempt.start
            request   <- s.host.fromView
            cancelled <- s.host.fromView
            outcome   <- slow.joinWithNever
            _         <- s.host.toView(call(9, "hang"))
            _         <- IO.sleep(50.millis)
            _         <- s.host.toView(notification("notifications/cancelled", Json.obj("requestId" -> 9.asJson, "reason" -> "user".asJson)))
            _         <- stopped.get.iterateUntil(identity).timeout(2.seconds)
          yield
            assert(outcome.isLeft, "the call timed out")
            assertEquals(method(cancelled), Some("notifications/cancelled"))
            assertEquals(cancelled.hcursor.downField("params").downField("requestId").focus, request.hcursor.downField("id").focus)
        }
      }
    }

  private def sessionJson(unlocked: List[String], locked: List[Json]) =
    Json.obj(
      "content"           -> Json.arr(),
      "structuredContent" -> Json.obj("signedIn" -> true.asJson, "subject" -> "alice".asJson, "scopes" -> List("mcp:read").asJson, "unlocked" -> unlocked.asJson, "locked" -> Json.arr(locked*), "keyBound" -> true.asJson)
    )

  test("ViewAuth: the session comes from whoami; unlock calls the unlocker, then reads the new session"):
    val locked = ViewSession.Locked("export", List("mcp:export"), Some("unlock_export"))
    session().use { s =>
      for
        _       <- s.host.fromView
        before  <- ViewAuth.session(s.view).start
        who1    <- s.host.fromView
        _       <- s.host.toView(respond(who1, sessionJson(List("read"), List(Json.obj("name" -> "export".asJson, "needs" -> List("mcp:export").asJson, "unlockWith" -> "unlock_export".asJson)))))
        b       <- before.joinWithNever
        after   <- ViewAuth.unlock(s.view, locked).start
        unlock  <- s.host.fromView
        _       <- s.host.toView(respond(unlock, sessionJson(Nil, Nil)))
        who2    <- s.host.fromView
        _       <- s.host.toView(respond(who2, sessionJson(List("export", "read"), Nil)))
        a       <- after.joinWithNever
      yield
        assertEquals(b.lock("export").flatMap(_.unlockWith), Some("unlock_export"))
        assert(b.keyBound)
        assertEquals(unlock.hcursor.downField("params").get[String]("name"), Right("unlock_export"))
        assertEquals(a.map(_.canCall("export")), Right(true))
    }

  test("ViewAuth: a declined step-up comes back as what is missing"):
    val locked = ViewSession.Locked("export", List("mcp:export"), Some("unlock_export"))
    session().use { s =>
      for
        _      <- s.host.fromView
        call   <- ViewAuth.unlock(s.view, locked).start
        req    <- s.host.fromView
        _      <- s.host.toView(Json.obj(
                    "jsonrpc" -> "2.0".asJson,
                    "id"      -> req.hcursor.downField("id").focus.getOrElse(fail("the request has no id")),
                    "error"   -> Json.obj("code" -> (-32603).asJson, "message" -> "HTTP 403: Bearer error=\"insufficient_scope\", scope=\"mcp:export mcp:read\"".asJson)
                  ))
        result <- call.joinWithNever
      yield assertEquals(result.left.toOption, Some(ViewAuth.Outcome.MoreAccessRequired(Set("mcp:export", "mcp:read"))))
    }

  test("ViewAuth.classify reads the OAuth vocabulary and structured ErrorCode.Forbidden (-32024) in relayed errors"):
    def err(code: Int, message: NonEmptyString) = McpAppViewError("tools/call", JsonRpcError(ErrorCode.fromInt(code), message))
    assertEquals(ViewAuth.classify(err(-32603, "401 Unauthorized")), ViewAuth.Outcome.SignInRequired)
    assertEquals(ViewAuth.classify(err(-32603, "invalid_token")), ViewAuth.Outcome.SignInRequired)
    assertEquals(ViewAuth.classify(err(-32042, "please sign in")), ViewAuth.Outcome.SignInRequired)
    assertEquals(ViewAuth.classify(err(-32024, "caller is not allowed")), ViewAuth.Outcome.Forbidden("caller is not allowed"))
    assertEquals(
      ViewAuth.classify(McpAppViewError("events/poll", JsonRpcError(ErrorCode.Forbidden, "tenant 403 denied"))),
      ViewAuth.Outcome.Forbidden("tenant 403 denied")
    )
    assertEquals(
      ViewAuth.classify(err(-32024, "Bearer error=\"insufficient_scope\", scope=\"mcp:export\"")),
      ViewAuth.Outcome.MoreAccessRequired(Set("mcp:export"))
    )
    assertEquals(ViewAuth.classify(err(-32603, "not permitted")), ViewAuth.Outcome.Forbidden("not permitted"))
    assert(ViewAuth.classify(err(-32603, "disk full")).isInstanceOf[ViewAuth.Outcome.Failed])
    assertEquals(
      ViewAuth.classify(CallToolResult(List(ContentBlock.Text("'export' is not permitted for this caller")), isError = Some(true))),
      Some(ViewAuth.Outcome.Forbidden("'export' is not permitted for this caller"))
    )

  test("malformed host response with a matching id fails the pending call instead of hanging"):
    session().use { s =>
      for
        _          <- s.host.fromView
        call1      <- s.view.callServerTool("empty_err").attempt.start
        req1       <- s.host.fromView
        id1         = req1.hcursor.downField("id").focus.getOrElse(fail("missing id1"))
        // Host error with empty message fails strict JsonRpcMessage decoding
        _          <- s.host.toView(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> id1, "error" -> Json.obj("code" -> (-32603).asJson, "message" -> "".asJson)))
        res1       <- call1.joinWithNever.timeout(2.seconds)
        call2      <- s.view.callServerTool("broken_resp").attempt.start
        req2       <- s.host.fromView
        id2         = req2.hcursor.downField("id").focus.getOrElse(fail("missing id2"))
        // Malformed response missing both result and error
        _          <- s.host.toView(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> id2))
        res2       <- call2.joinWithNever.timeout(2.seconds)
      yield
        res1 match
          case Left(McpAppViewError("tools/call", err)) =>
            assertEquals(err.code, ErrorCode.InternalError)
          case other => fail(s"expected McpAppViewError(-32603), got $other")
        res2 match
          case Left(McpAppViewError("tools/call", err)) =>
            assertEquals(err.code, ErrorCode.InvalidRequest)
          case other => fail(s"expected McpAppViewError(-32600), got $other")
    }

  test("unhandled errors from ViewToolProvider reply with -32603 instead of hanging the host"):
    val brokenProvider = new ViewToolProvider[IO]:
      def list: IO[List[Tool]] = IO.raiseError(RuntimeException("list exploded"))
      def call(name: String, arguments: JsonObject): IO[Option[CallToolResult]] =
        if name == "sync" then throw RuntimeException("sync throw")
        else IO.raiseError(RuntimeException("call exploded"))
      def changes: fs2.Stream[IO, Unit] = fs2.Stream.empty

    session(tools = Some(brokenProvider)).use { s =>
      for
        _         <- s.host.fromView
        _         <- s.host.toView(hostRequest(11, "tools/list", Json.obj()))
        listReply <- s.host.fromView.timeout(2.seconds)
        _         <- s.host.toView(call(12, "async"))
        callReply <- s.host.fromView.timeout(2.seconds)
        _         <- s.host.toView(call(13, "sync"))
        syncReply <- s.host.fromView.timeout(2.seconds)
      yield
        assertEquals(errorCode(listReply), Some(-32603))
        assertEquals(errorCode(callReply), Some(-32603))
        assertEquals(errorCode(syncReply), Some(-32603))
    }

  test("View tool result cleans _meta so Implementation optionals do not emit nulls"):
    val metaTool = ViewTool[NoArgs]("with-meta", "Returns result with _meta.")(_ =>
      IO.pure(
        CallToolResult(
          content = List(ContentBlock.Text("ok")),
          _meta = Some(ResultMeta(serverInfo = Some(Implementation(name = "view-srv", version = "1.0"))))
        )
      )
    )
    ViewTools.of[IO](metaTool).flatMap { tools =>
      session(tools = Some(tools)).use { s =>
        for
          _     <- s.host.fromView
          _     <- s.host.toView(call(1, "with-meta"))
          reply <- s.host.fromView
        yield
          val meta = reply.hcursor.downField("result").downField("_meta")
          val info = meta.downField("io.modelcontextprotocol/serverInfo")
          assertEquals(info.focus, Some(Json.obj("name" -> "view-srv".asJson, "version" -> "1.0".asJson)))
      }
    }

  test("HostContext.merge deep-merges styles.variables and styles.css, and filters unknown availableDisplayModes"):
    val initial = HostContext.fromJson(
      JsonObject(
        "styles" -> Json.obj(
          "variables" -> Json.obj("--color-text-primary" -> "#eee".asJson, "--color-bg" -> "#111".asJson),
          "css"       -> Json.obj("fonts" -> "@import url(a);".asJson)
        ),
        "availableDisplayModes" -> Json.arr("inline".asJson, "future-mode".asJson, "fullscreen".asJson)
      )
    )
    assertEquals(initial.availableDisplayModes, Some(List(DisplayMode.`inline`, DisplayMode.fullscreen)))

    val updatedVars = initial.merge(
      JsonObject("styles" -> Json.obj("variables" -> Json.obj("--color-text-primary" -> "#000".asJson, "--accent" -> "#09f".asJson)))
    )
    assertEquals(
      updatedVars.styles,
      Some(Styles(Map("--color-text-primary" -> "#000", "--color-bg" -> "#111", "--accent" -> "#09f"), Some("@import url(a);")))
    )

    val updatedFonts = updatedVars.merge(
      JsonObject("styles" -> Json.obj("css" -> Json.obj("fonts" -> "@import url(b);".asJson)))
    )
    assertEquals(
      updatedFonts.styles,
      Some(Styles(Map("--color-text-primary" -> "#000", "--color-bg" -> "#111", "--accent" -> "#09f"), Some("@import url(b);")))
    )

  test("HostTheming only sets CSS custom properties starting with --"):
    import scala.scalajs.js
    val g = js.Dynamic.global.globalThis
    val prevDoc = g.document
    val props = scala.collection.mutable.ListBuffer.empty[(String, String)]
    val fakeStyle = js.Dynamic.literal(
      setProperty = (k: String, v: String) => { props += ((k, v)); () }
    )
    val fakeRoot = js.Dynamic.literal(
      style = fakeStyle,
      setAttribute = (_: String, _: String) => ()
    )
    g.document = js.Dynamic.literal(documentElement = fakeRoot)
    val ctx = HostContext(
      styles = Some(Styles(Map("--color-bg" -> "#fff", "display" -> "none", "-webkit-foo" -> "bar")))
    )
    HostTheming[IO](ctx).guarantee(IO(g.document = prevDoc)).map { _ =>
      assertEquals(props.toList, List(("--color-bg", "#fff")))
    }

  test("AutoResize guards null document.body and cancels pending requestAnimationFrame on release"):
    import scala.scalajs.js
    val g = js.Dynamic.global.globalThis
    val prevDoc = g.document
    val prevWin = g.window
    val prevRO  = g.ResizeObserver
    var cancelledHandle = Option.empty[Int]
    var observedCount   = 0
    var disconnected    = false
    var pendingCb       = Option.empty[js.Function1[Double, Unit]]
    val fakeRoot = js.Dynamic.literal(
      style = js.Dynamic.literal(height = ""),
      getBoundingClientRect = () => js.Dynamic.literal(height = 100.0)
    )
    g.document = js.Dynamic.literal(documentElement = fakeRoot, body = null)
    g.window = js.Dynamic.literal(
      innerWidth = 400.0,
      requestAnimationFrame = (cb: js.Function1[Double, Unit]) => { pendingCb = Some(cb); 42 },
      cancelAnimationFrame = (h: Int) => { cancelledHandle = Some(h); () }
    )
    g.ResizeObserver = js.eval(
      """(function(onObs, onDisc) {
        |  return function ResizeObserver() {
        |    this.observe = function() { onObs(); };
        |    this.disconnect = function() { onDisc(); };
        |  };
        |})""".stripMargin
    ).asInstanceOf[js.Function2[js.Function0[Unit], js.Function0[Unit], js.Any]](
      () => { observedCount += 1 },
      () => { disconnected = true }
    )

    session()
      .use { s =>
        for
          _ <- s.host.fromView
          _ <- AutoResize[IO](s.view).use_
          // Even if a stale callback were invoked after release, it must not throw or send
          _ = pendingCb.foreach(_(0.0))
        yield ()
      }
      .guarantee(IO {
        g.document = prevDoc
        g.window = prevWin
        g.ResizeObserver = prevRO
      })
      .map { _ =>
        assertEquals(observedCount, 1, "only html observed when body is null")
        assert(disconnected)
        assertEquals(cancelledHandle, Some(42))
      }

  test("ViewTypes omit None fields and empty Styles.variables, and honor defaults on decode"):
    assertEquals(Styles().asJson, Json.obj())
    assertEquals(Styles(fonts = Some("@import url(x);")).asJson, Json.obj("css" -> Json.obj("fonts" -> "@import url(x);".asJson)))
    assertEquals(Styles(Map("--a" -> "1")).asJson, Json.obj("variables" -> Json.obj("--a" -> "1".asJson)))
    assertEquals(Json.obj().as[Styles], Right(Styles()))

    assertEquals(ListChanged().asJson, Json.obj())
    assertEquals(Json.obj().as[ListChanged], Right(ListChanged()))
    assertEquals(Modalities().asJson, Json.obj())
    assertEquals(Json.obj().as[Modalities], Right(Modalities()))
    assertEquals(HostCapabilities(openLinks = Some(JsonObject("extra" -> Json.Null))).asJson, Json.obj("openLinks" -> Json.obj("extra" -> Json.Null)))
    assertEquals(Json.obj().as[HostCapabilities], Right(HostCapabilities()))
    assertEquals(AppCapabilities().asJson, Json.obj())
    assertEquals(Json.obj().as[AppCapabilities], Right(AppCapabilities()))
    assertEquals(ContainerDimensions(width = Some(100)).asJson, Json.obj("width" -> 100.0.asJson))
    assertEquals(Json.obj().as[ContainerDimensions], Right(ContainerDimensions()))
    assertEquals(DeviceCapabilities(touch = Some(true)).asJson, Json.obj("touch" -> true.asJson))
    assertEquals(Json.obj().as[DeviceCapabilities], Right(DeviceCapabilities()))

    val tool = Tool(name = "ping", inputSchema = ObjectSchema.empty)
    val infoJson = ToolInfo(tool).asJson
    assert(infoJson.hcursor.downField("id").failed, s"expected id omitted, got $infoJson")
    assert(infoJson.hcursor.downField("tool").downField("description").failed, s"expected tool.description omitted, got $infoJson")
    val initJson = InitializeResult("2026-01-26", Implementation("h", "1"), HostCapabilities(), HostContext.empty).asJson
    assert(initJson.hcursor.downField("hostInfo").downField("title").failed, s"expected hostInfo.title omitted, got $initJson")

  test("callServerTool and createSamplingMessage preserve intentional nulls in arguments and metadata"):
    session().use { s =>
      for
        _        <- s.host.fromView
        call     <- s.view.callServerTool("patch", JsonObject("remove" -> Json.Null, "nested" -> Json.obj("x" -> Json.Null))).start
        callReq  <- s.host.fromView
        _        <- s.host.toView(respond(callReq, Json.obj("content" -> Json.arr())))
        _        <- call.joinWithNever
        sample   <- s.view.createSamplingMessage(
                      CreateMessageParams(
                        messages = List(SamplingMessage(Role.user, ContentBlock.Text("Hi"))),
                        maxTokens = 50,
                        metadata = Some(JsonObject("clear" -> Json.Null, "nested" -> Json.obj("k" -> Json.Null)))
                      )
                    ).start
        sampleReq <- s.host.fromView
        _        <- s.host.toView(
                      respond(sampleReq, Json.obj("role" -> "assistant".asJson, "content" -> Json.obj("type" -> "text".asJson, "text" -> "ok".asJson), "model" -> "m".asJson))
                    )
        _        <- sample.joinWithNever
      yield
        val args = callReq.hcursor.downField("params").downField("arguments")
        assertEquals(args.downField("remove").focus, Some(Json.Null))
        assertEquals(args.downField("nested").downField("x").focus, Some(Json.Null))
        val sp = sampleReq.hcursor.downField("params")
        assert(sp.downField("systemPrompt").failed, s"expected systemPrompt omitted, got ${sp.focus}")
        assertEquals(sp.downField("metadata").downField("clear").focus, Some(Json.Null))
        assertEquals(sp.downField("metadata").downField("nested").downField("k").focus, Some(Json.Null))
    }

  test("InitializeResult rejects invalid protocolVersion; HostCapabilities.sandbox decodes typed permissions and csp"):
    val badVersion = Json.obj(
      "protocolVersion" -> "not-a-date".asJson,
      "hostInfo"        -> Json.obj("name" -> "h".asJson, "version" -> "1.0".asJson)
    )
    assert(badVersion.as[InitializeResult].isLeft)
    val emptyVersion = Json.obj(
      "protocolVersion" -> "".asJson,
      "hostInfo"        -> Json.obj("name" -> "h".asJson, "version" -> "1.0".asJson)
    )
    assert(emptyVersion.as[InitializeResult].isLeft)

    val capsJson = Json.obj(
      "sandbox" -> Json.obj(
        "permissions" -> Json.obj("clipboardWrite" -> Json.obj()),
        "csp"         -> Json.obj("connectDomains" -> Json.arr("https://api.example.com".asJson)),
        "futureField" -> true.asJson
      )
    )
    val decoded = capsJson.as[HostCapabilities].fold(fail("sandbox decode failed", _), identity)
    assertEquals(
      decoded.sandbox,
      Some(
        SandboxCapabilities(
          permissions = Some(JsonObject("clipboardWrite" -> Json.obj())),
          csp = Some(JsonObject("connectDomains" -> Json.arr("https://api.example.com".asJson)))
        )
      )
    )
    assertEquals(SandboxCapabilities().asJson, Json.obj())
    assertEquals(Json.obj().as[SandboxCapabilities], Right(SandboxCapabilities()))

  test("sendSizeChanged enforces NonNegativeInt and downloadFile accepts Embedded and Link blocks"):
    assert(compileErrors("""val v: McpAppView[IO] = ???; v.sendSizeChanged(Some(-1), None)""").nonEmpty)
    assert(compileErrors("""val v: McpAppView[IO] = ???; v.downloadFile(List(new ContentBlock.Text("nope")))""").nonEmpty)
    assert(compileErrors("""val v: McpAppView[IO] = ???; v.callServerTool("")""").nonEmpty)
    assert(compileErrors("""val v: McpAppView[IO] = ???; v.readServerResource("")""").nonEmpty)
    assert(compileErrors("""val v: McpAppView[IO] = ???; v.openLink("")""").nonEmpty)
    assert(compileErrors("""val v: McpAppView[IO] = ???; v.listServerResources(Some(""))""").nonEmpty)

    session().use { s =>
      val embedded: ContentBlock.Embedded = new ContentBlock.Embedded(ResourceContents.Text("file:///report.txt", "hello", Some("text/plain")))
      val link: ContentBlock.Link         = new ContentBlock.Link(ironmcp.protocol.Resource("file:///other.txt", "other.txt"))
      for
        _        <- s.host.fromView
        _        <- s.view.sendSizeChanged(width = Some(0), height = Some(320))
        sizeMsg  <- s.host.fromView
        dl       <- s.view.downloadFile(List(embedded, link)).start
        dlReq    <- s.host.fromView
        _        <- s.host.toView(respond(dlReq, Json.obj()))
        dlOk     <- dl.joinWithNever
        ol       <- s.view.openLink("https://modelcontextprotocol.io/").start
        olReq    <- s.host.fromView
        _        <- s.host.toView(respond(olReq, Json.obj()))
        olOk     <- ol.joinWithNever
        list     <- s.view.listServerResources(Some("cursor-1")).start
        listReq  <- s.host.fromView
        _        <- s.host.toView(respond(listReq, Json.obj("resources" -> Json.arr())))
        _        <- list.joinWithNever
      yield
        assertEquals(sizeMsg.hcursor.downField("params").focus, Some(Json.obj("width" -> 0.asJson, "height" -> 320.asJson)))
        assertEquals(method(dlReq), Some("ui/download-file"))
        assertEquals(dlReq.hcursor.downField("params").downField("contents").as[List[Json]].map(_.size), Right(2))
        assert(dlOk)
        assertEquals(method(olReq), Some("ui/open-link"))
        assertEquals(olReq.hcursor.downField("params").get[String]("url"), Right("https://modelcontextprotocol.io/"))
        assert(olOk)
        assertEquals(listReq.hcursor.downField("params").get[String]("cursor"), Right("cursor-1"))
    }

  test("ViewStateCapability, SetViewStateParams, and HostContext.viewState preserve explicit nulls and 3-state semantics"):
    assertEquals(ViewStateCapability(65536).asJson, Json.obj("maxBytes" -> 65536.asJson))
    assertEquals(Json.obj("maxBytes" -> 65536.asJson).as[ViewStateCapability], Right(ViewStateCapability(65536)))
    val roCap = ViewStateCapability(65536, readOnly = Some(true))
    assertEquals(roCap.asJson, Json.obj("maxBytes" -> 65536.asJson, "readOnly" -> true.asJson))
    assertEquals(roCap.asJson.as[ViewStateCapability], Right(roCap))
    assertEquals(
      HostCapabilities(viewState = Some(roCap)).asJson,
      Json.obj("viewState" -> Json.obj("maxBytes" -> 65536.asJson, "readOnly" -> true.asJson))
    )
    assertEquals(
      Json.obj("viewState" -> Json.obj("maxBytes" -> 65536.asJson)).as[HostCapabilities],
      Right(HostCapabilities(viewState = Some(ViewStateCapability(65536))))
    )

    // SetViewStateParams: explicit null on clear, nested nulls preserved, missing/invalid rejected
    val clearParams = SetViewStateParams(None)
    assertEquals(clearParams.asJson, Json.obj("state" -> Json.Null))
    assertEquals(clearParams.asJson.as[SetViewStateParams], Right(clearParams))
    val saveParams = SetViewStateParams(Some(JsonObject("tab" -> "details".asJson, "draft" -> Json.Null)))
    assertEquals(saveParams.asJson, Json.obj("state" -> Json.obj("tab" -> "details".asJson, "draft" -> Json.Null)))
    assertEquals(saveParams.asJson.as[SetViewStateParams], Right(saveParams))
    assert(Json.obj().as[SetViewStateParams].isLeft)
    assert(Json.obj("state" -> "nope".asJson).as[SetViewStateParams].isLeft)
    assert(Json.obj("state" -> 42.asJson).as[SetViewStateParams].isLeft)

    // HostContext.viewState: absent (None) vs null (Some(None)) vs object (Some(Some(obj)))
    val absent = HostContext.fromJson(JsonObject("theme" -> "dark".asJson))
    assertEquals(absent.viewState, None)
    assert(absent.asJson.hcursor.downField("viewState").failed)

    val nothingSaved = HostContext.fromJson(JsonObject("theme" -> "dark".asJson, "viewState" -> Json.Null))
    assertEquals(nothingSaved.viewState, Some(None))
    assertEquals(nothingSaved.asJson.hcursor.downField("viewState").focus, Some(Json.Null))
    assertEquals(HostContext(viewState = Some(None)).asJson, Json.obj("viewState" -> Json.Null))

    val savedObj = JsonObject("tab" -> "overview".asJson, "cleared" -> Json.Null)
    val withSaved = HostContext(viewState = Some(Some(savedObj)))
    assertEquals(withSaved.asJson, Json.obj("viewState" -> Json.obj("tab" -> "overview".asJson, "cleared" -> Json.Null)))
    assertEquals(withSaved.asJson.as[HostContext].map(_.viewState), Right(Some(Some(savedObj))))

    // Advisory decode: malformed viewState does not fail HostContext decode
    assertEquals(HostContext.fromJson(JsonObject("viewState" -> 123.asJson)).viewState, None)

    // merge preserves explicit viewState (including null) and applies incoming viewState if sent
    val mergedNull = HostContext(viewState = Some(None)).merge(JsonObject("theme" -> "light".asJson))
    assertEquals(mergedNull.theme, Some(Theme.light))
    assertEquals(mergedNull.viewState, Some(None))
    assertEquals(mergedNull.raw("viewState"), Some(Json.Null))

    val mergedSaved = withSaved.merge(JsonObject("locale" -> "en-US".asJson))
    assertEquals(mergedSaved.locale, Some("en-US"))
    assertEquals(mergedSaved.viewState, Some(Some(savedObj)))

    val clearedByMerge = mergedSaved.merge(JsonObject("viewState" -> Json.Null))
    assertEquals(clearedByMerge.viewState, Some(None))

  private def initWithViewState(maxBytes: Int, readOnly: Option[Boolean], initial: Option[JsonObject]): Json =
    val cap = ViewStateCapability(maxBytes, readOnly)
    val ctx = HostContext(theme = Some(Theme.dark), viewState = Some(initial))
    InitializeResult("2026-01-26", Implementation("state-host", "2.2.0"), HostCapabilities(viewState = Some(cap)), ctx).asJson

  test("setViewState sends ui/set-view-state, preserves explicit null on clear, updates hostContext, and handles failures"):
    session(initializeResult = initWithViewState(65536, None, None)).use { s =>
      for
        _      <- s.host.fromView // ui/notifications/initialized
        initCtx <- s.view.hostContext.get
        _       = assertEquals(s.view.hostCapabilities.viewState, Some(ViewStateCapability(65536)))
        _       = assertEquals(initCtx.viewState, Some(None))

        // Save state with intentional nested null; host returns extensible result object
        savedState = JsonObject("version" -> 1.asJson, "tab" -> "details".asJson, "draft" -> Json.Null)
        save1     <- s.view.setViewState(Some(savedState)).start
        req1      <- s.host.fromView
        _         <- s.host.toView(respond(req1, Json.obj("someLaterField" -> 1.asJson)))
        _         <- save1.joinWithNever
        afterSave <- s.view.hostContext.get

        // Unrelated host-context-changed preserves the locally updated viewState
        _         <- s.host.toView(notification("ui/notifications/host-context-changed", Json.obj("theme" -> "light".asJson)))
        afterTheme <- s.view.hostContext.discrete.find(_.theme.contains(Theme.light)).compile.lastOrError.timeout(2.seconds)

        // Failed save raises McpAppViewError and leaves hostContext.viewState untouched
        failSave <- s.view.setViewState(Some(JsonObject("tab" -> "broken".asJson))).attempt.start
        reqFail  <- s.host.fromView
        _ <- s.host.toView(
               Json.obj(
                 "jsonrpc" -> "2.0".asJson,
                 "id"      -> reqFail.hcursor.downField("id").focus.getOrElse(fail("missing id")),
                 "error"   -> Json.obj("code" -> (-32603).asJson, "message" -> "Storage unavailable".asJson)
               )
             )
        failedRes <- failSave.joinWithNever
        afterFail <- s.view.hostContext.get

        // Clear state sends explicit {"state": null} and sets hostContext.viewState to Some(None)
        clear     <- s.view.setViewState(None).start
        reqClear  <- s.host.fromView
        _         <- s.host.toView(respond(reqClear, Json.obj()))
        _         <- clear.joinWithNever
        afterClear <- s.view.hostContext.get
      yield
        assertEquals(method(req1), Some("ui/set-view-state"))
        assertEquals(
          req1.hcursor.downField("params").focus,
          Some(Json.obj("state" -> Json.obj("version" -> 1.asJson, "tab" -> "details".asJson, "draft" -> Json.Null)))
        )
        assertEquals(afterSave.viewState, Some(Some(savedState)))
        assertEquals(afterTheme.viewState, Some(Some(savedState)))
        failedRes match
          case Left(McpAppViewError("ui/set-view-state", err)) =>
            assertEquals(err.code, ErrorCode.InternalError)
          case other => fail(s"expected McpAppViewError(-32603), got $other")
        assertEquals(afterFail.viewState, Some(Some(savedState)))
        assertEquals(method(reqClear), Some("ui/set-view-state"))
        assertEquals(reqClear.hcursor.downField("params").focus, Some(Json.obj("state" -> Json.Null)))
        assertEquals(afterClear.viewState, Some(None))
    }

  test("setViewState handles out-of-order responses without letting an older save overwrite a newer one"):
    session(initializeResult = initWithViewState(65536, None, None)).use { s =>
      for
        _     <- s.host.fromView
        f1    <- s.view.setViewState(Some(JsonObject("n" -> 1.asJson))).start
        req1  <- s.host.fromView
        f2    <- s.view.setViewState(Some(JsonObject("n" -> 2.asJson))).start
        req2  <- s.host.fromView
        // Newer save #2 finishes first, then older save #1 finishes late
        _     <- s.host.toView(respond(req2, Json.obj()))
        _     <- f2.joinWithNever
        _     <- s.host.toView(respond(req1, Json.obj()))
        _     <- f1.joinWithNever
        ctx1  <- s.view.hostContext.get

        // Now save #3 held, save #4 fails, then save #3 succeeds -> #3 becomes stored state
        f3    <- s.view.setViewState(Some(JsonObject("n" -> 3.asJson))).start
        req3  <- s.host.fromView
        f4    <- s.view.setViewState(Some(JsonObject("n" -> 4.asJson))).attempt.start
        req4  <- s.host.fromView
        _ <- s.host.toView(
               Json.obj(
                 "jsonrpc" -> "2.0".asJson,
                 "id"      -> req4.hcursor.downField("id").focus.getOrElse(fail("missing id4")),
                 "error"   -> Json.obj("code" -> (-32603).asJson, "message" -> "Storage unavailable".asJson)
               )
             )
        res4  <- f4.joinWithNever
        _     <- s.host.toView(respond(req3, Json.obj()))
        _     <- f3.joinWithNever
        ctx2  <- s.view.hostContext.get
      yield
        assertEquals(ctx1.viewState, Some(Some(JsonObject("n" -> 2.asJson))))
        assert(res4.isLeft)
        assertEquals(ctx2.viewState, Some(Some(JsonObject("n" -> 3.asJson))))
    }

  test("setViewState refuses to send when host does not advertise viewState or advertises readOnly"):
    val noCapCheck = session().use { s =>
      for
        _       <- s.host.fromView
        ctx     <- s.view.hostContext.get
        outcome <- s.view.setViewState(Some(JsonObject("tab" -> "a".asJson))).attempt
        nothing <- s.host.fromView.timeoutTo(100.millis, IO.pure(Json.Null))
      yield
        assertEquals(s.view.hostCapabilities.viewState, None)
        assertEquals(ctx.viewState, None)
        assert(outcome.left.toOption.exists(_.isInstanceOf[IllegalStateException]))
        assertEquals(nothing, Json.Null, "must not send ui/set-view-state without capability")
    }

    val saved = JsonObject("n" -> 1.asJson)
    val readOnlyCheck = session(initializeResult = initWithViewState(65536, Some(true), Some(saved))).use { s =>
      for
        _       <- s.host.fromView
        ctx     <- s.view.hostContext.get
        outcome <- s.view.setViewState(Some(JsonObject("n" -> 2.asJson))).attempt
        nothing <- s.host.fromView.timeoutTo(100.millis, IO.pure(Json.Null))
      yield
        assertEquals(s.view.hostCapabilities.viewState, Some(ViewStateCapability(65536, readOnly = Some(true))))
        assertEquals(ctx.viewState, Some(Some(saved)))
        assert(outcome.left.toOption.exists(_.isInstanceOf[IllegalStateException]))
        assertEquals(nothing, Json.Null, "must not send ui/set-view-state when readOnly")
    }

    noCapCheck >> readOnlyCheck

  test("AppCapabilities.availableDisplayModes is deprecated but still round-trips on the wire"):
    val wire = Json.obj("availableDisplayModes" -> Json.arr("inline".asJson, "fullscreen".asJson))
    val decoded = wire.as[AppCapabilities].fold(fail("AppCapabilities decode failed", _), identity)
    assertEquals(decoded.asJson, wire)
    assertEquals(AppCapabilities(tools = Some(ListChanged(Some(true)))).asJson, Json.obj("tools" -> Json.obj("listChanged" -> true.asJson)))
