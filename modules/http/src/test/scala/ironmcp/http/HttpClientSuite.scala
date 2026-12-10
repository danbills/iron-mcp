package ironmcp
package http

import cats.effect.{IO, Ref}
import io.circe.{Decoder, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.client.{McpClient, McpClientError}
import ironmcp.protocol.{
  CacheScope, CallToolResult, ContentBlock, ErrorCode, Implementation, InputRequiredResult, JsonRpcMessage,
  ListResourcesParams, ListResourcesResult, ReadResourceParams, ReadResourceResult, ResourceContents
}
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.client.Client
import org.http4s.implicits.*
import org.typelevel.ci.CIString

/** The HTTP client against the real server routes, in memory. The server checks
  * every mirrored header against the body, so a call that succeeds proves the
  * client sent the right ones.
  */
class HttpClientSuite extends CatsEffectSuite:

  final case class EchoArgs(message: String :| Not[Empty]) derives Decoder, JsonSchemaOf

  private val resources = new ResourceProvider[IO]:
    def list(params: ListResourcesParams): IO[ListResourcesResult] = IO.pure(ListResourcesResult(Nil, 0L, CacheScope.`private`))
    def read(params: ReadResourceParams): IO[ReadResourceResult | InputRequiredResult] =
      IO.pure(ReadResourceResult(List(ResourceContents.Text(params.uri, s"read ${params.uri: String}")), 0L, CacheScope.`private`))

  private val server = McpServer[IO](
    info = Implementation(name = "http-client-suite", version = "0.1.0"),
    tools = Some(ToolSet.of(McpTool[EchoArgs]("echo", "Echoes.")(args => IO.pure(s"Echo: ${args.message: String}")))),
    resources = Some(resources)
  )

  private val endpoint = uri"http://localhost/mcp"

  private def connect(app: HttpApp[IO], headers: IO[Headers] = IO.pure(Headers.empty)) =
    McpClient[IO](McpHttpClient.transport(Client.fromHttpApp(app), endpoint, headers, _ => IO.unit))

  private def text(result: CallToolResult | InputRequiredResult) = result match
    case r: CallToolResult => r.content.collectFirst { case ContentBlock.Text(t, _, _) => t }.getOrElse("")
    case other             => fail(s"unexpected $other")

  test("the spec's encoding examples for header values"):
    assertEquals(McpHeaders.encode("us-west1"), "us-west1")
    assertEquals(McpHeaders.encode("Hello, 世界"), "=?base64?SGVsbG8sIOS4lueVjA==?=")
    assertEquals(McpHeaders.encode(" padded "), "=?base64?IHBhZGRlZCA=?=")
    assertEquals(McpHeaders.encode("line1\nline2"), "=?base64?bGluZTEKbGluZTI=?=")
    assertEquals(McpHeaders.encode("=?base64?literal?="), "=?base64?PT9iYXNlNjQ/bGl0ZXJhbD89?=")
    assertEquals(McpHeaders.decode(McpHeaders.encode("Hello, 世界")), Some("Hello, 世界"))
    assertEquals(McpHeaders.decode(McpHeaders.encode("=?base64?unclosed")), Some("=?base64?unclosed"))
    assertEquals(McpHeaders.decode(McpHeaders.encode("")), Some(""))

  test("McpHeaders.decode rejects unclosed base64 sentinels, invalid base64, and invalid UTF-8"):
    assertEquals(McpHeaders.decode("=?base64?ZWNobw=="), None)
    assertEquals(McpHeaders.decode("=?base64?"), None)
    assertEquals(McpHeaders.decode("=?base64?="), None)
    assertEquals(McpHeaders.decode("=?base64?!!!?="), None)
    // 0xFF is invalid UTF-8
    assertEquals(McpHeaders.decode("=?base64?/w==?="), None)
    // 0xC0 0x80 is overlong UTF-8
    assertEquals(McpHeaders.decode("=?base64?wIA=?="), None)
    // 0xED 0xA0 0x80 is a UTF-16 surrogate in UTF-8
    assertEquals(McpHeaders.decode("=?base64?7aCA?="), None)

  test("a tool call through the server's header checks"):
    connect(McpHttp.routes(server).orNotFound).flatMap(_.callTool("echo", JsonObject("message" -> "hi".asJson))).map { r =>
      assertEquals(text(r), "Echo: hi")
    }

  test("a non-ASCII resource URI travels base64-encoded in Mcp-Name"):
    connect(McpHttp.routes(server).orNotFound).flatMap(_.readResource("file:///notes/café.md")).map {
      case r: ReadResourceResult => assertEquals(r.contents, List(ResourceContents.Text("file:///notes/café.md", "read file:///notes/café.md")))
      case other                 => fail(s"unexpected $other")
    }

  test("a 404 with -32601 is an Rpc error, not an HTTP one"):
    connect(McpHttp.routes(server).orNotFound).flatMap(_.listPrompts().attempt).map {
      case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.MethodNotFound)
      case other                           => fail(s"unexpected $other")
    }

  /** A resource server in miniature: 401 without a token, 403 for a token without the scope. */
  private val guarded = McpHttp.routesFor[IO](McpHttp.Config()) { request =>
    val challenge = (error: String, extra: String) =>
      Header.Raw(CIString("WWW-Authenticate"), s"""Bearer error="$error"$extra, resource_metadata="http://localhost/.well-known/oauth-protected-resource/mcp"""")
    IO.pure(request.headers.get(CIString("Authorization")).map(_.head.value) match
      case Some("Bearer admin") => Right(server)
      case Some("Bearer reader") => Left(Response[IO](Status.Forbidden).putHeaders(challenge("insufficient_scope", """, scope="reports:read reports:admin"""")))
      case _                     => Left(Response[IO](Status.Unauthorized).putHeaders(challenge("invalid_request", ""))))
  }.orNotFound

  test("401 and 403 come back as Http errors whose challenges parse"):
    for
      anonymous <- connect(guarded).flatMap(_.callTool("echo", JsonObject("message" -> "x".asJson)).attempt)
      reader    <- connect(guarded, IO.pure(Headers(Header.Raw(CIString("Authorization"), "Bearer reader")))).flatMap(_.callTool("echo").attempt)
    yield
      anonymous match
        case Left(e: McpClientError.Http) =>
          assertEquals(e.status, 401)
          assertEquals(McpHttpClient.challenges(e).flatMap(_.params.get("resource_metadata")),
            List("http://localhost/.well-known/oauth-protected-resource/mcp"))
        case other => fail(s"unexpected $other")
      reader match
        case Left(e: McpClientError.Http) =>
          assertEquals(e.status, 403)
          val bearer = McpHttpClient.challenges(e).head
          assertEquals(bearer.scheme, "Bearer")
          assertEquals(bearer.params.get("error"), Some("insufficient_scope"))
          assertEquals(bearer.params.get("scope"), Some("reports:read reports:admin"))
        case other => fail(s"unexpected $other")

  test("headers are evaluated per request, so a token can change between calls"):
    for
      token  <- Ref.of[IO, String]("reader")
      client <- connect(guarded, token.get.map(t => Headers(Header.Raw(CIString("Authorization"), s"Bearer $t"))))
      before <- client.callTool("echo", JsonObject("message" -> "x".asJson)).attempt
      _      <- token.set("admin")
      after  <- client.callTool("echo", JsonObject("message" -> "x".asJson))
    yield
      assert(before.isLeft)
      assertEquals(text(after), "Echo: x")

  test("an SSE reply: notifications go to the callback, then the response with our id"):
    val sse = HttpApp[IO] { _ =>
      val body =
        """event: message
          |data: {"jsonrpc":"2.0","method":"notifications/progress","params":{"progressToken":"t","progress":0.5}}
          |
          |data: {"jsonrpc":"2.0","id":99,"result":{"content":[{"type":"text","text":"someone else's"}],"resultType":"complete"}}
          |
          |data: {"jsonrpc":"2.0","id":1,"result":{"content":[{"type":"text","text":"streamed"}],"resultType":"complete"}}
          |
          |""".stripMargin
      IO.pure(Response[IO](Status.Ok).withEntity(body).withContentType(headers.`Content-Type`(MediaType.`text/event-stream`)))
    }
    for
      seen   <- Ref.of[IO, List[String]](Nil)
      client <- McpClient[IO](McpHttpClient.transport(Client.fromHttpApp(sse), endpoint, IO.pure(Headers.empty),
                  (n: JsonRpcMessage.Notification) => seen.update(_ :+ (n.method: String))))
      result <- client.callTool("anything")
      got    <- seen.get
    yield
      assertEquals(text(result), "streamed")
      assertEquals(got, List("notifications/progress"))

  test("a 5xx without a JSON-RPC body is an Http error"):
    connect(HttpApp[IO](_ => IO.pure(Response[IO](Status.BadGateway).withEntity("upstream down")))).flatMap(_.discover.attempt).map {
      case Left(McpClientError.Http(502, Nil, "upstream down")) => ()
      case other                                                 => fail(s"unexpected $other")
    }

  test("notify success/failure, 200 non-JSON-RPC body, and SSE stream ending without response or with Failure"):
    import ironmcp.protocol.*
    val okApp = HttpApp[IO] { _ => IO.pure(Response[IO](Status.Accepted)) }
    val failApp = HttpApp[IO] { _ => IO.pure(Response[IO](Status.InternalServerError).withEntity("err")) }
    val weirdOk = HttpApp[IO] { _ => IO.pure(Response[IO](Status.Ok).withEntity("not json")) }
    val emptySse = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.Ok).withEntity("data: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\"}\n\n").withContentType(headers.`Content-Type`(MediaType.`text/event-stream`)))
    }
    val failSse = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.Ok).withEntity("data: {\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"code\":-32601,\"message\":\"nope\"}}\n\n").withContentType(headers.`Content-Type`(MediaType.`text/event-stream`)))
    }
    val tOk      = McpHttpClient.transport(Client.fromHttpApp(okApp), endpoint)
    val tFail    = McpHttpClient.transport(Client.fromHttpApp(failApp), endpoint)
    val tWeird   = McpHttpClient.transport(Client.fromHttpApp(weirdOk), endpoint)
    val tEmpty   = McpHttpClient.transport(Client.fromHttpApp(emptySse), endpoint)
    val tFailSse = McpHttpClient.transport(Client.fromHttpApp(failSse), endpoint)
    val notif    = new JsonRpcMessage.Notification("notifications/initialized", None)
    val req      = new JsonRpcMessage.Request(RequestId.Num(1L), "ping", None)
    for
      _     <- tOk.notify(notif)
      nFail <- tFail.notify(notif).attempt
      wErr  <- tWeird.request(req).attempt
      eErr  <- tEmpty.request(req).attempt
      fSse  <- tFailSse.request(req)
    yield
      assert(nFail.left.exists(_.isInstanceOf[McpClientError.Http]))
      assert(wErr.left.exists(_.isInstanceOf[McpClientError.Malformed]))
      assert(eErr.left.exists(_.isInstanceOf[McpClientError.Closed]))
      assert(fSse.isInstanceOf[JsonRpcMessage.Failure])

  test("non-SSE JSON responses verify id == message.id"):
    import ironmcp.protocol.*
    val req = new JsonRpcMessage.Request(RequestId.Num(1L), "ping", None)
    val wrongSuccess = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.Ok).withEntity("""{"jsonrpc":"2.0","id":99,"result":{}}"""))
    }
    val wrongFailure = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.Ok).withEntity("""{"jsonrpc":"2.0","id":99,"error":{"code":-32602,"message":"bad"}}"""))
    }
    val nullId200 = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.Ok).withEntity("""{"jsonrpc":"2.0","id":null,"error":{"code":-32600,"message":"bad"}}"""))
    }
    val wrongId400 = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.BadRequest).withEntity("""{"jsonrpc":"2.0","id":99,"error":{"code":-32020,"message":"mismatch"}}"""))
    }
    val nullId400 = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.BadRequest).withEntity("""{"jsonrpc":"2.0","id":null,"error":{"code":-32700,"message":"parse"}}"""))
    }
    val matchId400 = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.BadRequest).withEntity("""{"jsonrpc":"2.0","id":1,"error":{"code":-32020,"message":"mismatch"}}"""))
    }
    for
      rWrongSuccess <- McpHttpClient.transport(Client.fromHttpApp(wrongSuccess), endpoint).request(req).attempt
      rWrongFailure <- McpHttpClient.transport(Client.fromHttpApp(wrongFailure), endpoint).request(req).attempt
      rNull200      <- McpHttpClient.transport(Client.fromHttpApp(nullId200), endpoint).request(req).attempt
      rWrong400     <- McpHttpClient.transport(Client.fromHttpApp(wrongId400), endpoint).request(req).attempt
      rNull400      <- McpHttpClient.transport(Client.fromHttpApp(nullId400), endpoint).request(req)
      rMatch400     <- McpHttpClient.transport(Client.fromHttpApp(matchId400), endpoint).request(req)
    yield
      assert(rWrongSuccess.left.exists(_.isInstanceOf[McpClientError.Malformed]), rWrongSuccess.toString)
      assert(rWrongFailure.left.exists(_.isInstanceOf[McpClientError.Malformed]), rWrongFailure.toString)
      assert(rNull200.left.exists(_.isInstanceOf[McpClientError.Malformed]), rNull200.toString)
      assert(rWrong400.left.exists(_.isInstanceOf[McpClientError.Malformed]), rWrong400.toString)
      assert(rNull400.isInstanceOf[JsonRpcMessage.Failure])
      assert(rMatch400.isInstanceOf[JsonRpcMessage.Failure])

  test("401, 403, and 500 with JSON-RPC error bodies remain McpClientError.Http preserving WWW-Authenticate"):
    val rpcBody = """{"jsonrpc":"2.0","id":1,"error":{"code":-32600,"message":"unauthorized"}}"""
    val app401 = HttpApp[IO] { _ =>
      IO.pure(
        Response[IO](Status.Unauthorized)
          .withEntity(rpcBody)
          .putHeaders(Header.Raw(CIString("WWW-Authenticate"), """Bearer error="invalid_token""""))
      )
    }
    val app403 = HttpApp[IO] { _ =>
      IO.pure(
        Response[IO](Status.Forbidden)
          .withEntity(rpcBody)
          .putHeaders(Header.Raw(CIString("WWW-Authenticate"), """Bearer error="insufficient_scope", scope="admin""""))
      )
    }
    val app500 = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.InternalServerError).withEntity(rpcBody))
    }
    for
      r401 <- connect(app401).flatMap(_.callTool("echo").attempt)
      r403 <- connect(app403).flatMap(_.callTool("echo").attempt)
      r500 <- connect(app500).flatMap(_.callTool("echo").attempt)
    yield
      r401 match
        case Left(e: McpClientError.Http) =>
          assertEquals(e.status, 401)
          assertEquals(e.wwwAuthenticate, List("""Bearer error="invalid_token""""))
        case other => fail(s"expected 401 Http error, got $other")
      r403 match
        case Left(e: McpClientError.Http) =>
          assertEquals(e.status, 403)
          assertEquals(e.wwwAuthenticate, List("""Bearer error="insufficient_scope", scope="admin""""))
        case other => fail(s"expected 403 Http error, got $other")
      r500 match
        case Left(e: McpClientError.Http) =>
          assertEquals(e.status, 500)
        case other => fail(s"expected 500 Http error, got $other")
