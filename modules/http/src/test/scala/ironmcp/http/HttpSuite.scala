package ironmcp
package http

import cats.effect.IO
import io.circe.{Decoder, Json, parser}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.{Implementation}
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.typelevel.ci.CIString

class HttpSuite extends CatsEffectSuite:

  final case class EchoArgs(message: String :| Not[Empty]) derives Decoder, JsonSchemaOf

  private val echo = McpTool[EchoArgs]("echo", "Echoes.")(args => IO.pure(s"Echo: ${args.message: String}"))

  private val app = McpHttp
    .routes(McpServer[IO](info = Implementation(name = "http", version = "0.1.0"), tools = Some(ToolSet.of(echo))))
    .orNotFound

  private val meta = """{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}}"""

  private def call(name: String) =
    s"""{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"$name","arguments":{"message":"hi"},"_meta":$meta}}"""

  private val standard = List(
    "MCP-Protocol-Version" -> "2026-07-28",
    "Mcp-Method"           -> "tools/call",
    "Mcp-Name"             -> "echo",
    "Host"                 -> "localhost:5000"
  )

  private def post(body: String, headers: List[(String, String)] = standard, path: String = "/mcp"): IO[(Status, Json)] =
    val request = Request[IO](Method.POST, Uri.unsafeFromString(path))
      .withEntity(body)
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders(headers.map((k, v) => Header.Raw(CIString(k), v))*)
    app.run(request).flatMap { response =>
      response.as[String].map(text => (response.status, parser.parse(text).getOrElse(Json.Null)))
    }

  private def postWithHeaders(body: String, hdrs: List[(String, String)], path: String = "/mcp"): IO[Response[IO]] =
    val rawHeaders = Headers(Header.Raw(CIString("Content-Type"), "application/json") :: hdrs.map((k, v) => Header.Raw(CIString(k), v)))
    app.run(Request[IO](Method.POST, Uri.unsafeFromString(path), headers = rawHeaders, body = fs2.Stream.emits(body.getBytes(java.nio.charset.StandardCharsets.UTF_8))))

  private def code(json: Json) = json.hcursor.downField("error").get[Int]("code").toOption

  test("a tools/call with matching headers is answered as JSON"):
    post(call("echo")).map { (status, json) =>
      assertEquals(status, Status.Ok)
      assertEquals(json.hcursor.downField("result").downField("content").downArray.get[String]("text"), Right("Echo: hi"))
    }

  test("a missing MCP-Protocol-Version header is a header mismatch"):
    post(call("echo"), standard.filterNot(_._1 == "MCP-Protocol-Version")).map { (status, json) =>
      assertEquals(status, Status.BadRequest)
      assertEquals(code(json), Some(-32020))
    }

  test("an unsupported version lists what is supported"):
    post(call("echo"), standard.map((k, v) => if k == "MCP-Protocol-Version" then k -> "2025-11-25" else k -> v)).map { (status, json) =>
      assertEquals(status, Status.BadRequest)
      assertEquals(code(json), Some(-32022))
      assertEquals(json.hcursor.downField("error").downField("data").get[List[String]]("supported"), Right(List("2026-07-28")))
    }

  test("an Mcp-Name that disagrees with the body is refused"):
    post(call("echo"), standard.map((k, v) => if k == "Mcp-Name" then k -> "delete_everything" else k -> v)).map { (status, json) =>
      assertEquals(status, Status.BadRequest)
      assertEquals(code(json), Some(-32020))
    }

  test("Mcp-Name may be base64-encoded"):
    post(call("echo"), standard.map((k, v) => if k == "Mcp-Name" then k -> "=?base64?ZWNobw==?=" else k -> v)).map { (status, _) =>
      assertEquals(status, Status.Ok)
    }

  test("an unknown method is a 404 with -32601"):
    val body = s"""{"jsonrpc":"2.0","id":2,"method":"tasks/get","params":{"_meta":$meta}}"""
    val hdrs = standard.filterNot(_._1 == "Mcp-Name").map((k, v) => if k == "Mcp-Method" then k -> "tasks/get" else k -> v)
    post(body, hdrs).map { (status, json) =>
      assertEquals(status, Status.NotFound)
      assertEquals(code(json), Some(-32601))
    }

  test("a foreign Origin is forbidden"):
    post(call("echo"), ("Origin" -> "https://evil.example") :: standard).map((status, _) => assertEquals(status, Status.Forbidden))

  test("a loopback Origin is allowed"):
    post(call("echo"), ("Origin" -> "http://localhost:6274") :: standard).map((status, _) => assertEquals(status, Status.Ok))

  test("a non-loopback Host is forbidden (DNS rebinding)"):
    post(call("echo"), standard.map((k, v) => if k == "Host" then k -> "attacker.example" else k -> v))
      .map((status, _) => assertEquals(status, Status.Forbidden))

  test("a notification with valid headers is accepted with 202 and MCP-Protocol-Version"):
    val hdrs = List("MCP-Protocol-Version" -> "2026-07-28", "Mcp-Method" -> "notifications/cancelled", "Host" -> "localhost:5000")
    postWithHeaders("""{"jsonrpc":"2.0","method":"notifications/cancelled","params":{}}""", hdrs).map { response =>
      assertEquals(response.status, Status.Accepted)
      assertEquals(header(response, "MCP-Protocol-Version"), Some("2026-07-28"))
    }

  test("a notification runs header validation and serverFor authentication before returning 202"):
    val notifBody = """{"jsonrpc":"2.0","method":"notifications/cancelled","params":{}}"""
    val validHdrs = List("MCP-Protocol-Version" -> "2026-07-28", "Mcp-Method" -> "notifications/cancelled", "Host" -> "localhost:5000")
    for
      called <- cats.effect.Ref.of[IO, Int](0)
      guarded = McpHttp
                  .routesFor[IO](McpHttp.Config()) { req =>
                    called.update(_ + 1) *> IO.pure(
                      req.headers.get(CIString("Authorization")).map(_.head.value) match
                        case Some("Bearer ok") => Right(McpServer[IO](info = Implementation(name = "http", version = "0.1.0")))
                        case _                 => Left(Response[IO](Status.Unauthorized))
                    )
                  }
                  .orNotFound
      req = (hdrs: List[(String, String)]) =>
        Request[IO](
          Method.POST,
          uri"/mcp",
          headers = Headers(Header.Raw(CIString("Content-Type"), "application/json") :: hdrs.map((k, v) => Header.Raw(CIString(k), v))),
          body = fs2.Stream.emits(notifBody.getBytes(java.nio.charset.StandardCharsets.UTF_8))
        )
      badHeaders <- guarded.run(req(List("Mcp-Method" -> "notifications/cancelled")))
      afterBad   <- called.get
      unauth     <- guarded.run(req(validHdrs))
      authed     <- guarded.run(req(("Authorization" -> "Bearer ok") :: validHdrs))
      afterAll   <- called.get
    yield
      assertEquals(badHeaders.status, Status.BadRequest)
      assertEquals(afterBad, 0)
      assertEquals(unauth.status, Status.Unauthorized)
      assertEquals(header(unauth, "MCP-Protocol-Version"), Some("2026-07-28"))
      assertEquals(authed.status, Status.Accepted)
      assertEquals(header(authed, "MCP-Protocol-Version"), Some("2026-07-28"))
      assertEquals(afterAll, 2)

  test("unexpected Mcp-Name on methods with no mirrored name is rejected with 400 -32020"):
    val listBody     = s"""{"jsonrpc":"2.0","id":3,"method":"tools/list","params":{"_meta":$meta}}"""
    val discoverBody = s"""{"jsonrpc":"2.0","id":4,"method":"server/discover","params":{"_meta":$meta}}"""
    val listHdrs     = List("MCP-Protocol-Version" -> "2026-07-28", "Mcp-Method" -> "tools/list", "Mcp-Name" -> "echo", "Host" -> "localhost:5000")
    val discoverHdrs = List("MCP-Protocol-Version" -> "2026-07-28", "Mcp-Method" -> "server/discover", "Mcp-Name" -> "echo", "Host" -> "localhost:5000")
    for
      (s1, j1) <- post(listBody, listHdrs)
      (s2, j2) <- post(discoverBody, discoverHdrs)
    yield
      assertEquals(s1, Status.BadRequest)
      assertEquals(code(j1), Some(-32020))
      assertEquals(s2, Status.BadRequest)
      assertEquals(code(j2), Some(-32020))

  test("duplicate Origin, Host, MCP-Protocol-Version, Mcp-Method, and Mcp-Name headers are rejected"):
    val dupOrigin = postWithHeaders(call("echo"), ("Origin" -> "http://localhost:8080") :: ("Origin" -> "https://evil.example") :: standard)
    val dupHost   = postWithHeaders(call("echo"), ("Host" -> "attacker.example") :: standard)
    val dupProto  = postWithHeaders(call("echo"), ("MCP-Protocol-Version" -> "2026-07-28") :: standard)
    val dupMethod = postWithHeaders(call("echo"), ("Mcp-Method" -> "tools/call") :: standard)
    val dupName   = postWithHeaders(call("echo"), ("Mcp-Name" -> "echo") :: standard)
    val dupCorsPreflight = corsApp.run(
      Request[IO](
        Method.OPTIONS,
        uri"/mcp",
        headers = Headers(
          Header.Raw(CIString("Origin"), "http://localhost:8080"),
          Header.Raw(CIString("Origin"), "https://evil.example"),
          Header.Raw(CIString("Access-Control-Request-Method"), "POST")
        )
      )
    )
    for
      rOrigin <- dupOrigin
      rHost   <- dupHost
      rProto  <- dupProto
      rMethod <- dupMethod
      rName   <- dupName
      rCors   <- dupCorsPreflight
    yield
      assertEquals(rOrigin.status, Status.BadRequest)
      assertEquals(rHost.status, Status.BadRequest)
      assertEquals(rProto.status, Status.BadRequest)
      assertEquals(rMethod.status, Status.BadRequest)
      assertEquals(rName.status, Status.BadRequest)
      assertEquals(rCors.status, Status.Forbidden)
      assertEquals(header(rCors, "Access-Control-Allow-Origin"), None)

  test("POST requires Content-Type application/json and returns 415 otherwise"):
    val bodyBytes = fs2.Stream.emits(call("echo").getBytes(java.nio.charset.StandardCharsets.UTF_8))
    val baseHdrs  = standard.map((k, v) => Header.Raw(CIString(k), v))
    val noCt      = app.run(Request[IO](Method.POST, uri"/mcp", headers = Headers(baseHdrs), body = bodyBytes))
    val plainCt   = app.run(Request[IO](Method.POST, uri"/mcp", headers = Headers(Header.Raw(CIString("Content-Type"), "text/plain") :: baseHdrs), body = bodyBytes))
    val jsonUtf8  = app.run(Request[IO](Method.POST, uri"/mcp", headers = Headers(Header.Raw(CIString("Content-Type"), "application/json; charset=utf-8") :: baseHdrs), body = bodyBytes))
    val dupCt = app.run(
      Request[IO](
        Method.POST,
        uri"/mcp",
        headers = Headers(
          Header.Raw(CIString("Content-Type"), "application/json") :: Header.Raw(CIString("Content-Type"), "text/plain") :: baseHdrs
        ),
        body = bodyBytes
      )
    )
    for
      rNo    <- noCt
      rPlain <- plainCt
      rUtf8  <- jsonUtf8
      rDup   <- dupCt
    yield
      assertEquals(rNo.status, Status.UnsupportedMediaType)
      assertEquals(header(rNo, "MCP-Protocol-Version"), Some("2026-07-28"))
      assertEquals(rPlain.status, Status.UnsupportedMediaType)
      assertEquals(rUtf8.status, Status.Ok)
      assertEquals(header(rUtf8, "MCP-Protocol-Version"), Some("2026-07-28"))
      assertEquals(rDup.status, Status.UnsupportedMediaType)

  test("Loopback.host validates IPv6 brackets and ports strictly"):
    assert(McpHttp.Loopback.host("localhost"))
    assert(McpHttp.Loopback.host("LOCALHOST:5000"))
    assert(McpHttp.Loopback.host("127.0.0.1"))
    assert(McpHttp.Loopback.host("127.0.0.1:8080"))
    assert(McpHttp.Loopback.host("[::1]"))
    assert(McpHttp.Loopback.host("[::1]:5000"))
    assert(!McpHttp.Loopback.host("[::1"))
    assert(!McpHttp.Loopback.host("[::1]evil"))
    assert(!McpHttp.Loopback.host("[::1]:"))
    assert(!McpHttp.Loopback.host("localhost:abc"))
    assert(!McpHttp.Loopback.host("attacker.example"))
    assert(!McpHttp.Loopback.host(""))

  test("an oversized body is refused before parsing"):
    val small = McpHttp
      .routes(McpServer[IO](info = Implementation(name = "http", version = "0.1.0")), McpHttp.Config(maxBodyBytes = 16))
      .orNotFound
    small
      .run(Request[IO](Method.POST, uri"/mcp").withEntity(call("echo")).withContentType(`Content-Type`(MediaType.application.json)))
      .map(r => assertEquals(r.status, Status.PayloadTooLarge))

  test("GET and DELETE are 405: this revision has no stream or session to open"):
    for
      get    <- app.run(Request[IO](Method.GET, uri"/mcp"))
      delete <- app.run(Request[IO](Method.DELETE, uri"/mcp"))
    yield
      assertEquals(get.status, Status.MethodNotAllowed)
      assertEquals(delete.status, Status.MethodNotAllowed)

  test("other paths are not the endpoint"):
    post(call("echo"), path = "/other").map((status, _) => assertEquals(status, Status.NotFound))

  private val corsApp = McpHttp
    .routes(McpServer[IO](info = Implementation(name = "http", version = "0.1.0"), tools = Some(ToolSet.of(echo))), McpHttp.Config(cors = true))
    .orNotFound

  private def header(response: Response[IO], name: String): Option[String] =
    response.headers.get(CIString(name)).map(_.head.value)

  private def preflight(origin: String) =
    Request[IO](Method.OPTIONS, uri"/mcp").putHeaders(
      Header.Raw(CIString("Origin"), origin),
      Header.Raw(CIString("Access-Control-Request-Method"), "POST"),
      Header.Raw(CIString("Access-Control-Request-Headers"), "content-type, mcp-protocol-version, mcp-method, mcp-name")
    )

  test("with cors, a preflight from an allowed origin gets 204 and what it asked to send"):
    corsApp.run(preflight("http://localhost:8080")).map { response =>
      assertEquals(response.status, Status.NoContent)
      assertEquals(header(response, "Access-Control-Allow-Origin"), Some("http://localhost:8080"))
      assertEquals(header(response, "Access-Control-Allow-Methods"), Some("POST, OPTIONS"))
      assertEquals(header(response, "Access-Control-Allow-Headers"), Some("content-type, mcp-protocol-version, mcp-method, mcp-name"))
    }

  test("with cors, a preflight from a foreign origin is forbidden and names no origin"):
    corsApp.run(preflight("https://evil.example")).map { response =>
      assertEquals(response.status, Status.Forbidden)
      assertEquals(header(response, "Access-Control-Allow-Origin"), None)
    }

  test("with cors, a reply to an allowed origin carries the CORS and MCP-Protocol-Version headers"):
    val request = Request[IO](Method.POST, uri"/mcp")
      .withEntity(call("echo"))
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders((("Origin" -> "http://localhost:8080") :: standard).map((k, v) => Header.Raw(CIString(k), v))*)
    corsApp.run(request).map { response =>
      assertEquals(response.status, Status.Ok)
      assertEquals(header(response, "Access-Control-Allow-Origin"), Some("http://localhost:8080"))
      assertEquals(header(response, "Access-Control-Expose-Headers"), Some("WWW-Authenticate, MCP-Protocol-Version"))
      assertEquals(header(response, "MCP-Protocol-Version"), Some("2026-07-28"))
    }

  test("without cors, OPTIONS is 405 and replies carry no CORS headers"):
    for
      options <- app.run(preflight("http://localhost:8080"))
      reply <- app.run(
                 Request[IO](Method.POST, uri"/mcp")
                   .withEntity(call("echo"))
                   .withContentType(`Content-Type`(MediaType.application.json))
                   .putHeaders((("Origin" -> "http://localhost:8080") :: standard).map((k, v) => Header.Raw(CIString(k), v))*)
               )
    yield
      assertEquals(options.status, Status.MethodNotAllowed)
      assertEquals(header(reply, "Access-Control-Allow-Origin"), None)

class HttpProgressSuite extends CatsEffectSuite:
  import cats.syntax.all.*
  import io.circe.syntax.*
  import io.github.iltotore.iron.autoRefine

  final case class Steps(steps: Int :| Interval.Closed[1, 10]) derives Decoder, JsonSchemaOf

  private val countdown = McpTool.reporting[IO, Steps]("countdown", "Counts down.") { (args, emit) =>
    val total: Int = args.steps
    (1 to total).toList.traverse_(i => emit.progress(i.toDouble, Some(total.toDouble))).as(s"Done after $total steps.")
  }

  private val app = McpHttp.routes(McpServer[IO](Implementation("http-progress", "0"), tools = Some(ToolSet.of(countdown)))).orNotFound

  private def body(withToken: Boolean) =
    val token = if withToken then ""","progressToken":"p1"""" else ""
    s"""{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"countdown","arguments":{"steps":2},"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}$token}}}"""

  private def post(withToken: Boolean, accept: String): IO[Response[IO]] =
    app.run(
      Request[IO](Method.POST, Uri.unsafeFromString("/mcp"))
        .withEntity(body(withToken))
        .withContentType(`Content-Type`(MediaType.application.json))
        .putHeaders(
          Header.Raw(CIString("MCP-Protocol-Version"), "2026-07-28"),
          Header.Raw(CIString("Mcp-Method"), "tools/call"),
          Header.Raw(CIString("Mcp-Name"), "countdown"),
          Header.Raw(CIString("Accept"), accept),
          Header.Raw(CIString("Host"), "localhost:5000")
        )
    )

  private def isStream(r: Response[IO]) = r.contentType.exists(_.mediaType.satisfies(MediaType.`text/event-stream`))

  test("progress turns the reply into an SSE stream: the notifications, then the response"):
    post(withToken = true, accept = "application/json, text/event-stream").flatMap { response =>
      assertEquals(response.status, Status.Ok)
      assert(isStream(response), response.contentType.toString)
      assertEquals(response.headers.get(CIString("MCP-Protocol-Version")).map(_.head.value), Some("2026-07-28"))
      response.body.through(ServerSentEvent.decoder[IO]).compile.toList.map { events =>
        val messages = events.flatMap(_.data).map(parser.parse(_).fold(fail("an event is not JSON", _), identity))
        assertEquals(messages.map(_.hcursor.get[String]("method").toOption), List(Some("notifications/progress"), Some("notifications/progress"), None))
        assertEquals(messages.last.hcursor.get[Int]("id"), Right(4))
        assertEquals(messages.last.hcursor.downField("result").downField("content").downArray.get[String]("text"), Right("Done after 2 steps."))
      }
    }

  test("no progressToken, nothing emitted: plain JSON even when SSE is accepted"):
    post(withToken = false, accept = "application/json, text/event-stream").flatMap { response =>
      assert(!isStream(response))
      response.as[String].map(text => assertEquals(parser.parse(text).flatMap(_.hcursor.get[Int]("id")), Right(4)))
    }

  test("a client that does not accept SSE gets plain JSON, without the notifications"):
    post(withToken = true, accept = "application/json").flatMap { response =>
      assert(!isStream(response))
      response.as[String].map(text => assert(text.contains("Done after 2 steps."), text))
    }

  test("Accept with q=0 for text/event-stream does not trigger SSE; positive q does"):
    for
      q0         <- post(withToken = true, accept = "text/event-stream;q=0")
      jsonAndQ0  <- post(withToken = true, accept = "application/json, text/event-stream;q=0")
      wildAndQ0  <- post(withToken = true, accept = "*/*, text/event-stream;q=0")
      specPos    <- post(withToken = true, accept = "text/*;q=0, text/event-stream;q=0.5")
      qPos       <- post(withToken = true, accept = "text/event-stream;q=0.5")
    yield
      assert(!isStream(q0))
      assert(!isStream(jsonAndQ0))
      assert(!isStream(wildAndQ0))
      assert(isStream(specPos))
      assert(isStream(qPos))

  test("McpHttpClient hands the streamed progress to onNotification"):
    import ironmcp.client.McpClient
    for
      seen   <- cats.effect.Ref.of[IO, Int](0)
      c      <- McpClient[IO](McpHttpClient.transport(org.http4s.client.Client.fromHttpApp(app), Uri.unsafeFromString("http://localhost:5000/mcp"), IO.pure(Headers.empty), _ => seen.update(_ + 1)))
      result <- c.callTool("countdown", io.circe.JsonObject("steps" -> 3.asJson), progressToken = Some(ironmcp.protocol.ProgressToken.Num(9)))
      count  <- seen.get
    yield
      assert(result.isInstanceOf[ironmcp.protocol.CallToolResult])
      assertEquals(count, 3)

  test("rejects malformed JSON, client responses, and header mismatches"):
    import ironmcp.protocol.*
    def send(body: String, hdrs: (String, String)*): IO[Response[IO]] =
      val hs = Headers(hdrs.map((k, v) => Header.Raw(CIString(k), v))*)
      app.run(Request[IO](org.http4s.Method.POST, Uri.unsafeFromString("/mcp"), headers = hs).withEntity(body).withContentType(`Content-Type`(MediaType.application.json)))

    val baseHdrs = Seq(
      "MCP-Protocol-Version" -> LatestProtocolVersion,
      "Mcp-Method"           -> "tools/call",
      "Mcp-Name"             -> McpHeaders.encode("countdown")
    )
    val callBody = """{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"countdown","arguments":{"steps":1}}}"""
    val metaMismatchBody =
      s"""{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"countdown","_meta":{"${ReservedMeta.ProtocolVersion}":"1999-01-01"}}}"""
    val clientReply = """{"jsonrpc":"2.0","id":1,"result":{}}"""
    for
      badJson     <- send("{not json", baseHdrs*)
      cReply      <- send(clientReply, baseHdrs*)
      badMetaVer  <- send(metaMismatchBody, baseHdrs*)
      noMethod    <- send(callBody, "MCP-Protocol-Version" -> LatestProtocolVersion)
      wrongMethod <- send(callBody, "MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/list")
      noName      <- send(callBody, "MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/call")
      badNameB64  <- send(callBody, "MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/call", "Mcp-Name" -> "!!!not-base64!!!")
      unclosedB64 <- send(callBody, "MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/call", "Mcp-Name" -> "=?base64?Y291bnRkb3du")
      badUtf8B64  <- send(callBody, "MCP-Protocol-Version" -> LatestProtocolVersion, "Mcp-Method" -> "tools/call", "Mcp-Name" -> "=?base64?/w==?=")
      badProto    <- send(callBody, "MCP-Protocol-Version" -> "1999-01-01", "Mcp-Method" -> "tools/call", "Mcp-Name" -> McpHeaders.encode("countdown"))
    yield
      assertEquals(badJson.status, Status.BadRequest)
      assertEquals(cReply.status, Status.BadRequest)
      assertEquals(badMetaVer.status, Status.BadRequest)
      assertEquals(noMethod.status, Status.BadRequest)
      assertEquals(wrongMethod.status, Status.BadRequest)
      assertEquals(noName.status, Status.BadRequest)
      assertEquals(badNameB64.status, Status.BadRequest)
      assertEquals(unclosedB64.status, Status.BadRequest)
      assertEquals(badUtf8B64.status, Status.BadRequest)
      assertEquals(badProto.status, Status.BadRequest)

  test("server returning None yields 202 Accepted"):
    import ironmcp.protocol.*
    val emptyHandler = new ironmcp.server.ServerHandler[IO]:
      def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = IO.pure(None)
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] = IO.pure(None)
    val routes = McpHttp.routes(emptyHandler).orNotFound
    routes.run(
      Request[IO](
        org.http4s.Method.POST,
        Uri.unsafeFromString("/mcp"),
        headers = Headers(Header.Raw(CIString("MCP-Protocol-Version"), LatestProtocolVersion), Header.Raw(CIString("Mcp-Method"), "ping"))
      ).withEntity("""{"jsonrpc":"2.0","id":1,"method":"ping"}""").withContentType(`Content-Type`(MediaType.application.json))
    ).map(r => assertEquals(r.status, Status.Accepted))
