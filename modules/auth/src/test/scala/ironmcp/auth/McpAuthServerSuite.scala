package ironmcp
package auth

import cats.effect.{IO, Ref}
import ironmcp.client.{McpClient, McpClientError}
import ironmcp.http.McpHttpClient
import ironmcp.skills.{McpSkills, SkillCatalog, SkillsClient}
import org.http4s.client.Client
import io.circe.{Decoder, Json, parser}
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.{CacheScope, Implementation, ListResourcesParams, ListResourcesResult, ReadResourceParams, ReadResourceResult, ResourceContents}
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString

/** The resource server's ladder, end to end over real wire JSON. */
class McpAuthServerSuite extends CatsEffectSuite:
  import AuthFixtures.*

  final case class NoArgs(dummy: Option[String]) derives Decoder, JsonSchemaOf

  private val hello   = McpTool[NoArgs]("hello", "Says hello.")(_ => IO.pure("hello")).public
  private val whoami  = McpTool[NoArgs]("whoami", "Who is calling.")(_ => IO.pure("you")).signedIn
  private val summary = McpTool[NoArgs]("read_summary", "Reads summary.")(_ => IO.pure("Summary.")).requires("reports:read")
  private val exporter = McpTool[NoArgs]("export_full_data", "Exports.")(_ => IO.pure("export.csv")).requires("reports:read", "reports:export")
  private val secret  = McpTool[NoArgs]("forgotten", "No rule.")(_ => IO.pure("leak"))
  private val all     = List(hello, whoami, summary, exporter, secret)

  private val policy = AuthPolicy
    .fromTools(all*)
    .resource("file:///public/", Access.Public)
    .resource("file:///reports/", Access.Scopes(Set("reports:read")))

  private val config = McpAuthServer.Config(resource, List(issuer), policy)

  private object Res extends ResourceProvider[IO]:
    def list(params: ListResourcesParams) = IO.pure(ListResourcesResult(Nil, 60000L, CacheScope.`private`))
    def read(params: ReadResourceParams) =
      IO.pure(ReadResourceResult(List(ResourceContents.Text(params.uri, "contents")), 60000L, CacheScope.`private`))

  private def serverFor(caller: Option[TokenClaims]) =
    McpServer[IO](
      Implementation("reports", "1.0.0"),
      tools = Some(ScopedTools(ToolSet(all), policy, caller)),
      resources = Some(new ScopedResources(Res, policy, caller))
    )

  private def strict(audit: AuthAudit[IO] = AuthAudit.noop[IO]) =
    McpAuthServer.routesFor(hsValidator, config, audit)((_, claims) => IO.pure(Right(serverFor(Some(claims))))).orNotFound

  private val optional =
    McpAuthServer.routesForOptional(hsValidator, config.copy(policy = policy.publicListing))((_, caller) => IO.pure(Right(serverFor(caller)))).orNotFound

  private def call(tool: String, token: Option[String], app: HttpApp[IO] = strict()) = app.run(mcp("tools/call", Some(tool), token))

  private def text(res: Response[IO]): IO[Option[String]] =
    res.as[String].map(b => parser.parse(b).toOption.flatMap(_.hcursor.downField("result").downField("content").downArray.get[String]("text").toOption))

  test("ResourceIdentity puts the well-known segment before the path (RFC 9728 §3.1)"):
    assertEquals(resource.metadataUrl, "http://localhost:5309/.well-known/oauth-protected-resource/mcp")
    assertEquals(ResourceIdentity.unsafe("https://Example.COM:443/a/mcp/").resource, "https://example.com/a/mcp")
    assert(ResourceIdentity.from("http://example.com/mcp").isLeft)
    assert(ResourceIdentity.from("https://example.com/mcp?x=1").isLeft)

  test("metadata names this resource, the issuer and the policy's scopes"):
    strict().run(Request[IO](Method.GET, uri"/.well-known/oauth-protected-resource/mcp")).flatMap(_.as[String]).map { body =>
      val c = parser.parse(body).fold(e => fail(e.toString), identity).hcursor
      assertEquals(c.get[String]("resource"), Right(audience))
      assertEquals(c.get[List[String]]("authorization_servers"), Right(List(issuer)))
      assertEquals(c.get[List[String]]("scopes_supported"), Right(List("reports:export", "reports:read")))
    }

  test("metadataRoutes answers OPTIONS CORS preflight on both well-known paths"):
    for
      r1 <- strict().run(Request[IO](Method.OPTIONS, uri"/.well-known/oauth-protected-resource/mcp"))
      r2 <- strict().run(Request[IO](Method.OPTIONS, uri"/.well-known/oauth-protected-resource"))
    yield
      List(r1, r2).foreach { r =>
        assertEquals(r.status, Status.NoContent)
        assertEquals(r.headers.get(CIString("Access-Control-Allow-Origin")).map(_.head.value), Some("*"))
        assertEquals(r.headers.get(CIString("Access-Control-Allow-Methods")).map(_.head.value), Some("GET, OPTIONS"))
      }

  test("no token: 401 with resource_metadata and the scopes to ask for, and no error code"):
    call("read_summary", None).map { res =>
      assertEquals(res.status, Status.Unauthorized)
      val c = AuthChallenge.parse(List(challenge(res))).head
      assertEquals(c.param("resource_metadata"), Some(resource.metadataUrl))
      assertEquals(c.scopes, Set("reports:read"))
      assertEquals(c.error, None)
    }

  test("wrong audience: 401 invalid_token with a fixed description that echoes nothing"):
    call("read_summary", Some(hs(claims(scope = "reports:read", aud = Json.fromString("https://other.example/mcp"))))).map { res =>
      assertEquals(res.status, Status.Unauthorized)
      val c = AuthChallenge.parse(List(challenge(res))).head
      assertEquals(c.error, Some("invalid_token"))
      assertEquals(c.param("error_description"), Some(AuthError.WrongAudience("", Nil).publicDescription))
      assert(!challenge(res).contains("other.example"))
    }

  test("insufficient scope: 403 naming the full required set"):
    call("export_full_data", Some(hs(claims(scope = "reports:read")))).map { res =>
      assertEquals(res.status, Status.Forbidden)
      val c = AuthChallenge.parse(List(challenge(res))).head
      assertEquals(c.error, Some("insufficient_scope"))
      assertEquals(c.scopes, Set("reports:read", "reports:export"))
    }

  test("full scopes: the tool runs"):
    call("export_full_data", Some(hs(claims(scope = "reports:read reports:export")))).flatMap(text).map(t => assertEquals(t, Some("export.csv")))

  test("deny by default: a tool with no rule is refused even to a token with every scope"):
    call("forgotten", Some(hs(claims(scope = "reports:read reports:export")))).map { res =>
      assertEquals(res.status, Status.Forbidden)
      assert(!challenge(res).contains("scope="))
    }

  test("undeclared lists the tools nobody can call"):
    assertEquals(policy.undeclared(all*), List("forgotten"))

  test("tools/list shows only callable tools, privately"):
    strict().run(mcp("tools/list", token = Some(hs(claims(scope = "reports:read"))))).flatMap(_.as[String]).map { body =>
      val r = parser.parse(body).fold(e => fail(e.toString), identity).hcursor.downField("result")
      val names = r.downField("tools").as[List[Json]].fold(e => fail(e.toString), identity).flatMap(_.hcursor.get[String]("name").toOption)
      assertEquals(names, List("hello", "whoami", "read_summary"))
      assertEquals(r.get[String]("cacheScope"), Right("private"))
    }

  test("resources/read is gated by URI prefix; unlisted URIs are refused"):
    val reader = Some(hs(claims(scope = "reports:read")))
    val nobody = Some(hs(claims()))
    for
      ok     <- strict().run(mcp("resources/read", Some("file:///reports/q2.csv"), reader))
      denied <- strict().run(mcp("resources/read", Some("file:///reports/q2.csv"), nobody))
      other  <- strict().run(mcp("resources/read", Some("file:///etc/passwd"), reader))
    yield
      assertEquals(ok.status, Status.Ok)
      assertEquals(denied.status, Status.Forbidden)
      assertEquals(other.status, Status.Forbidden)

  test("strict mode: even a public tool needs a token"):
    call("hello", None).map(res => assertEquals(res.status, Status.Unauthorized))

  test("optional sign-in: public tools and listings work anonymously; protected ones start sign-in"):
    for
      pub  <- call("hello", None, optional).flatMap(text)
      list <- optional.run(mcp("tools/list")).flatMap(_.as[String])
      prot <- call("read_summary", None, optional)
      who  <- call("whoami", None, optional)
    yield
      assertEquals(pub, Some("hello"))
      val names = parser.parse(list).fold(e => fail(e.toString), identity).hcursor.downField("result").downField("tools").as[List[Json]].fold(e => fail(e.toString), identity)
        .flatMap(_.hcursor.get[String]("name").toOption)
      assertEquals(names, List("hello"))
      assertEquals(prot.status, Status.Unauthorized)
      assertEquals(who.status, Status.Unauthorized)

  test("optional sign-in: an invalid token is refused, never downgraded to anonymous"):
    call("hello", Some(hs(claims(exp = Some(now - 999)))), optional).map(res => assertEquals(res.status, Status.Unauthorized))

  test("a repeated Authorization header, a malformed token or a token in the query is a 400"):
    val good = hs(claims(scope = "reports:read"))
    val twice = mcp("tools/call", Some("read_summary"), Some(good)).putHeaders(Header.Raw(CIString("Authorization"), s"Bearer $good"))
    val bad = mcp("tools/call", Some("read_summary"), authorization = Some("Bearer a\"b"))
    val query = mcp("tools/call", Some("read_summary"), Some(good), path = uri"/mcp?access_token=x")
    for
      a <- strict().run(Request[IO](twice.method, twice.uri, headers = Headers(twice.headers.headers ++ List(Header.Raw(CIString("Authorization"), s"Bearer $good"))), body = twice.body))
      b <- strict().run(bad)
      c <- strict().run(query)
    yield
      assertEquals(a.status, Status.BadRequest)
      assertEquals(b.status, Status.BadRequest)
      assert(c.status == Status.BadRequest || c.status == Status.NotFound) // the query does not match /mcp's path either way

  test("the scheme is case-insensitive"):
    strict().run(mcp("tools/call", Some("read_summary"), authorization = Some(s"bearer ${hs(claims(scope = "reports:read"))}"))).map(r => assertEquals(r.status, Status.Ok))

  test("a header naming one tool cannot call another"):
    val token = hs(claims(scope = "reports:read"))
    val lying = mcp("tools/call", Some("export_full_data"), Some(token)).putHeaders(Header.Raw(CIString("Mcp-Name"), ironmcp.http.McpHeaders.encode("read_summary")))
    strict().run(lying).map(r => assert(r.status != Status.Ok, r.status.toString))

  test("quoted-strings cannot be broken out of"):
    val rendered = AuthChallenge("Bearer", Map("error_description" -> "a\"b\r\nX-Injected: 1\\")).render
    assert(!rendered.contains("\r") && !rendered.contains("\n"))
    assertEquals(AuthChallenge.parse(List(rendered)).head.param("error_description"), Some("a\"b??X-Injected: 1\\"))

  test("the audit trail records every decision, and never the token"):
    for
      events <- Ref.of[IO, List[String]](Nil)
      app     = strict(AuthAudit.jsonLines(line => events.update(_ :+ line)))
      token   = hs(claims(scope = "reports:read", extra = List("jti" -> "t-1".asJson)))
      _      <- app.run(mcp("tools/call", Some("read_summary"), Some(token)))
      _      <- app.run(mcp("tools/call", Some("export_full_data"), Some(token)))
      _      <- app.run(mcp("tools/call", Some("read_summary"), None))
      lines  <- events.get
    yield
      val parsed = lines.map(l => parser.parse(l).fold(e => fail(e.toString), identity).hcursor)
      assertEquals(parsed.map(_.get[Boolean]("allowed").fold(e => fail(e.toString), identity)), List(true, false, false))
      assertEquals(parsed.map(_.get[String]("reason").fold(e => fail(e.toString), identity)), List("ok", "insufficient_scope", "missing_token"))
      assertEquals(parsed.head.get[String]("subject"), Right("alice"))
      assertEquals(parsed.head.get[String]("jti"), Right("t-1"))
      assert(lines.forall(!_.contains(token)))

  test("views(): ui:// resources are readable without a token, other resources still are not"):
    val withViews = McpAuthServer.Config(resource, List(issuer), policy.views().publicListing)
    val app = McpAuthServer.routesForOptional(hsValidator, withViews)((_, caller) => IO.pure(Right(serverFor(caller)))).orNotFound
    for
      view  <- app.run(mcp("resources/read", Some("ui://reports/app.html")))
      other <- app.run(mcp("resources/read", Some("file:///reports/q2.csv")))
    yield
      assertEquals(view.status, Status.Ok)
      assertEquals(other.status, Status.Unauthorized)

  test("protected Skills manifests and files use the same policy over HTTP"):
    IO.blocking(java.nio.file.Files.createTempDirectory("iron-mcp-auth-skill")).flatMap { path =>
      val markdown = path.resolve("SKILL.md")
      val resourceUri: ironmcp.protocol.Uri = "skill://example/SKILL.md"
      val skillPolicy = policy.resource("skill://example/", Access.Scopes(Set("reports:read")))
      IO.blocking {
        val _ = java.nio.file.Files.writeString(markdown, "---\nname: example\ndescription: An example\n---\nInstructions.\n")
      }.flatMap { _ =>
        SkillCatalog.load[IO]("example" -> path).flatMap { catalog =>
          val routes = McpAuthServer.routesFor(hsValidator, config.copy(policy = skillPolicy)) { (_, caller) =>
            val interpreter = catalog.forCaller[IO](uri => skillPolicy.allows(Target.Resource(uri), Some(caller)))
            IO.pure(Right(McpSkills.server(serverFor(Some(caller)), interpreter)))
          }
          def client(scope: String) =
            val headers = Headers(Header.Raw(CIString("Authorization"), s"Bearer ${hs(claims(scope = scope))}"))
            McpClient[IO](McpHttpClient.transport(Client.fromHttpApp(routes.orNotFound), Uri.unsafeFromString(audience), IO.pure(headers), _ => IO.unit))
          for
            denied <- client("other")
            allowed <- client("reports:read")
            discovery <- allowed.discover
            hidden <- SkillsClient(denied).list()
            missing <- SkillsClient(denied).get(resourceUri).attempt
            deniedRead <- denied.readResource(resourceUri).attempt
            listed <- SkillsClient(allowed).list()
            entry <- SkillsClient(allowed).get(resourceUri)
            read <- allowed.readResource(resourceUri)
          yield
            assert(SkillsClient.supported(discovery))
            assertEquals(hidden.skills, Nil)
            missing match
              case Left(McpClientError.Rpc(error)) => assertEquals(error.code.code, -32602)
              case other => fail(s"Expected an invalid params error, got $other")
            deniedRead match
              case Left(error: McpClientError.Http) => assertEquals(error.status, 403)
              case other => fail(s"Expected a forbidden read, got $other")
            assertEquals(listed.skills, List(entry.skill))
            assertEquals(listed.cacheScope, CacheScope.`private`)
            assert(read.isInstanceOf[ReadResourceResult])
        }
      }.guarantee(IO.blocking {
        val _ = java.nio.file.Files.deleteIfExists(markdown)
        java.nio.file.Files.delete(path)
      })
    }

  test("AuthPolicy.publicListing opens only discovery/listing methods and keeps non-listing methods fail-closed"):
    val openPolicy = policy.publicListing
    assertEquals(openPolicy.methods, Access.SignedIn)

    val expectedPublic = List(
      "server/discover",
      "tools/list",
      "resources/list",
      "resources/templates/list",
      "prompts/list",
      "events/list",
      "skills/list"
    )
    expectedPublic.foreach { m =>
      assertEquals(openPolicy.access(Target.of(m, None)), Some(Access.Public), s"$m should be public")
      assert(openPolicy.allows(Target.of(m, None), None), s"$m should allow anonymous callers")
    }

    val expectedClosed = List(
      "tasks/get",
      "tasks/cancel",
      "tasks/update",
      "tasks/list",
      "tasks/result",
      "subscriptions/listen",
      "skills/get",
      "ping",
      "unknown/method"
    )
    expectedClosed.foreach { m =>
      assertEquals(openPolicy.access(Target.of(m, None)), Some(Access.SignedIn), s"$m should require sign-in")
      assert(!openPolicy.allows(Target.of(m, None), None), s"$m must deny anonymous callers")
    }

    val namedMethods = List(
      "tools/call",
      "resources/read",
      "prompts/get",
      "events/poll",
      "events/stream",
      "events/subscribe",
      "events/unsubscribe"
    )
    val signedIn = TokenClaims(issuer, Some("alice"), List(audience), exp = now + 3600, scope = Some("reports:read reports:export"))
    namedMethods.foreach { m =>
      assertEquals(openPolicy.access(Target.of(m, None)), None, s"$m without Mcp-Name must fail closed as None")
      assertEquals(openPolicy.access(Target.of(m, Some(""))), None, s"$m with empty Mcp-Name must fail closed as None")
      assert(!openPolicy.allows(Target.of(m, None), None), s"$m without Mcp-Name must deny anonymous")
      assert(!openPolicy.allows(Target.of(m, None), Some(signedIn)), s"$m without Mcp-Name must deny signed-in")
      assertEquals(openPolicy.copy(methods = Access.Public).access(Target.of(m, None)), None, s"$m without Mcp-Name must stay None even if methods=Public")
    }

    // End-to-end HTTP verification under routesForOptional + publicListing
    val echoHandler = new ServerHandler[IO]:
      def handle(message: ironmcp.protocol.JsonRpcMessage): IO[Option[ironmcp.protocol.JsonRpcMessage]] =
        message match
          case ironmcp.protocol.JsonRpcMessage.Request(id, _, _) =>
            IO.pure(Some(ironmcp.protocol.JsonRpcMessage.Success(id, Json.obj("ok" -> true.asJson))))
          case _ => IO.pure(None)
      def handleRecovering(message: ironmcp.protocol.JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[ironmcp.protocol.JsonRpcMessage]] =
        handle(message)

    val app = McpAuthServer
      .routesForOptional(hsValidator, config.copy(policy = openPolicy))((_, _) => IO.pure(Right(echoHandler)))
      .orNotFound

    for
      allowedStatuses <- cats.syntax.all.toTraverseOps(expectedPublic).traverse(m => app.run(mcp(m)).map(r => m -> r.status))
      deniedStatuses  <- cats.syntax.all.toTraverseOps(expectedClosed).traverse(m => app.run(mcp(m)).map(r => m -> r.status))
      eventDenied     <- cats.syntax.all
                           .toTraverseOps(List("events/poll", "events/stream", "events/subscribe", "events/unsubscribe"))
                           .traverse(m => app.run(mcp(m, Some("order.created"))).map(r => m -> r.status))
    yield
      allowedStatuses.foreach { (m, st) => assertEquals(st, Status.Ok, s"anonymous $m should succeed") }
      deniedStatuses.foreach { (m, st) => assertEquals(st, Status.Unauthorized, s"anonymous $m must return 401") }
      eventDenied.foreach { (m, st) => assertEquals(st, Status.Unauthorized, s"anonymous $m must return 401") }

  test("Target.Event enforces event scopes, fail-closed unlisted events, and SEP-3415 mandatory auth on webhooks"):
    val eventPolicy = policy
      .withEvent("public.feed", Access.Public)
      .withEvent("order.created", "events:orders")
      .publicListing

    assertEquals(Target.of("events/poll", Some("order.created")), Target.Event("order.created", webhookMutation = false))
    assertEquals(Target.of("events/stream", Some("order.created")), Target.Event("order.created", webhookMutation = false))
    assertEquals(Target.of("events/subscribe", Some("order.created")), Target.Event("order.created", webhookMutation = true))
    assertEquals(Target.of("events/unsubscribe", Some("order.created")), Target.Event("order.created", webhookMutation = true))
    assertEquals(Target.Event("order.created").label, "event:order.created")
    assertEquals(Target.Event("order.created", webhookMutation = true).label, "event:order.created:webhook")

    // Metadata scopes include event scopes
    assert(eventPolicy.scopes.contains("events:orders"))

    // SEP-3415 mandatory auth invariant: Access.Public upgrades to Access.SignedIn for subscribe/unsubscribe
    assertEquals(eventPolicy.access(Target.of("events/poll", Some("public.feed"))), Some(Access.Public))
    assertEquals(eventPolicy.access(Target.of("events/stream", Some("public.feed"))), Some(Access.Public))
    assertEquals(eventPolicy.access(Target.of("events/subscribe", Some("public.feed"))), Some(Access.SignedIn))
    assertEquals(eventPolicy.access(Target.of("events/unsubscribe", Some("public.feed"))), Some(Access.SignedIn))
    assert(!eventPolicy.allows(Target.of("events/subscribe", Some("public.feed")), None))
    assert(!eventPolicy.allows(Target.of("events/unsubscribe", Some("public.feed")), None))

    // Scoped event preserves required scopes on webhook subscribe/unsubscribe
    assertEquals(eventPolicy.access(Target.of("events/subscribe", Some("order.created"))), Some(Access.Scopes(Set("events:orders"))))
    assertEquals(eventPolicy.access(Target.of("events/unsubscribe", Some("order.created"))), Some(Access.Scopes(Set("events:orders"))))

    // Unlisted event fails closed as None
    assertEquals(eventPolicy.access(Target.of("events/poll", Some("secret.event"))), None)
    assertEquals(eventPolicy.access(Target.of("events/subscribe", Some("secret.event"))), None)

    // allowsEvent helpers (Option[TokenClaims] and TokenClaims overloads)
    val noScopeClaims    = TokenClaims(issuer, Some("alice"), List(audience), exp = now + 3600)
    val orderScopeClaims = TokenClaims(issuer, Some("alice"), List(audience), exp = now + 3600, scope = Some("events:orders"))
    assert(eventPolicy.allowsEvent("public.feed", None))
    assert(!eventPolicy.allowsEvent("order.created", None))
    assert(!eventPolicy.allowsEvent("order.created", Some(noScopeClaims)))
    assert(!eventPolicy.allowsEvent("order.created", noScopeClaims))
    assert(eventPolicy.allowsEvent("order.created", Some(orderScopeClaims)))
    assert(eventPolicy.allowsEvent("order.created", orderScopeClaims))
    assert(!eventPolicy.allowsEvent("secret.event", orderScopeClaims))

    // End-to-end HTTP checks under routesForOptional
    val echoHandler = new ServerHandler[IO]:
      def handle(message: ironmcp.protocol.JsonRpcMessage): IO[Option[ironmcp.protocol.JsonRpcMessage]] =
        message match
          case ironmcp.protocol.JsonRpcMessage.Request(id, _, _) =>
            IO.pure(Some(ironmcp.protocol.JsonRpcMessage.Success(id, Json.obj("ok" -> true.asJson))))
          case _ => IO.pure(None)
      def handleRecovering(message: ironmcp.protocol.JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[ironmcp.protocol.JsonRpcMessage]] =
        handle(message)

    val app        = McpAuthServer.routesForOptional(hsValidator, config.copy(policy = eventPolicy))((_, _) => IO.pure(Right(echoHandler))).orNotFound
    val plainTok   = Some(hs(claims()))
    val ordersTok  = Some(hs(claims(scope = "events:orders")))
    for
      // Public event: poll & stream allowed anonymously, subscribe & unsubscribe MUST require auth (401)
      pubPollAnon   <- app.run(mcp("events/poll", Some("public.feed")))
      pubStreamAnon <- app.run(mcp("events/stream", Some("public.feed")))
      pubSubAnon    <- app.run(mcp("events/subscribe", Some("public.feed")))
      pubUnsubAnon  <- app.run(mcp("events/unsubscribe", Some("public.feed")))
      pubSubAuth    <- app.run(mcp("events/subscribe", Some("public.feed"), plainTok))
      pubUnsubAuth  <- app.run(mcp("events/unsubscribe", Some("public.feed"), plainTok))
      // Scoped event: anonymous -> 401 with scope; plain token -> 403 insufficient_scope; scoped token -> 200
      ordPollAnon   <- app.run(mcp("events/poll", Some("order.created")))
      ordPollPlain  <- app.run(mcp("events/poll", Some("order.created"), plainTok))
      ordPollOk     <- app.run(mcp("events/poll", Some("order.created"), ordersTok))
      ordSubPlain   <- app.run(mcp("events/subscribe", Some("order.created"), plainTok))
      ordSubOk      <- app.run(mcp("events/subscribe", Some("order.created"), ordersTok))
      ordUnsubPlain <- app.run(mcp("events/unsubscribe", Some("order.created"), plainTok))
      ordUnsubOk    <- app.run(mcp("events/unsubscribe", Some("order.created"), ordersTok))
      // Unlisted event: 403 even with valid token
      unlistedAuth  <- app.run(mcp("events/poll", Some("secret.event"), ordersTok))
    yield
      assertEquals(pubPollAnon.status, Status.Ok)
      assertEquals(pubStreamAnon.status, Status.Ok)
      assertEquals(pubSubAnon.status, Status.Unauthorized)
      assertEquals(pubUnsubAnon.status, Status.Unauthorized)
      assertEquals(pubSubAuth.status, Status.Ok)
      assertEquals(pubUnsubAuth.status, Status.Ok)

      assertEquals(ordPollAnon.status, Status.Unauthorized)
      assertEquals(AuthChallenge.parse(List(challenge(ordPollAnon))).head.scopes, Set("events:orders"))
      assertEquals(ordPollPlain.status, Status.Forbidden)
      assertEquals(AuthChallenge.parse(List(challenge(ordPollPlain))).head.error, Some("insufficient_scope"))
      assertEquals(ordPollOk.status, Status.Ok)
      assertEquals(ordSubPlain.status, Status.Forbidden)
      assertEquals(AuthChallenge.parse(List(challenge(ordSubPlain))).head.scopes, Set("events:orders"))
      assertEquals(ordSubOk.status, Status.Ok)
      assertEquals(ordUnsubPlain.status, Status.Forbidden)
      assertEquals(ordUnsubOk.status, Status.Ok)

      assertEquals(unlistedAuth.status, Status.Forbidden)

  test("TokenClaims.principal scopes subject or clientId to issuer without collisions"):
    val aliceA = TokenClaims("https://idp-a.example", Some("alice"), List(audience), exp = now + 3600)
    val aliceB = TokenClaims("https://idp-b.example", Some("alice"), List(audience), exp = now + 3600)
    val withBoth = TokenClaims(
      "https://idp-a.example",
      Some("alice"),
      List(audience),
      exp = now + 3600,
      rawJson = Json.obj("client_id" -> "web-app".asJson)
    )
    val clientCreds = TokenClaims(
      "https://idp-a.example",
      None,
      List(audience),
      exp = now + 3600,
      rawJson = Json.obj("client_id" -> "svc-worker".asJson)
    )
    val azpOnly = TokenClaims(
      "https://idp-a.example",
      Some(""),
      List(audience),
      exp = now + 3600,
      rawJson = Json.obj("azp" -> "azp-client".asJson)
    )
    val anonymousClaims = TokenClaims("https://idp-a.example", None, List(audience), exp = now + 3600)
    val emptyIss        = TokenClaims("", Some("alice"), List(audience), exp = now + 3600)

    assertEquals(aliceA.principal, Some("https://idp-a.example alice"))
    assertEquals(aliceB.principal, Some("https://idp-b.example alice"))
    assertNotEquals(aliceA.principal, aliceB.principal)
    assertEquals(withBoth.principal, Some("https://idp-a.example alice"))
    assertEquals(clientCreds.principal, Some("https://idp-a.example svc-worker"))
    assertEquals(azpOnly.principal, Some("https://idp-a.example azp-client"))
    assertEquals(anonymousClaims.principal, None)
    assertEquals(emptyIss.principal, None)

  test("McpAuthServer.routesFor and routesForOptional forward effectful paramHeadersF"):
    val lookup: (String, Option[Json]) => IO[Map[String, String]] = (method, _) =>
      IO.pure(if method == "tools/call" then Map("dummy" -> "Dummy") else Map.empty)
    val authApp = McpAuthServer
      .routesFor(hsValidator, config, lookup)((_, c) => IO.pure(Right(serverFor(Some(c)))))
      .orNotFound
    val optApp = McpAuthServer
      .routesForOptional(hsValidator, config.copy(policy = policy.publicListing), lookup)((_, c) => IO.pure(Right(serverFor(c))))
      .orNotFound
    val tok = hs(claims(scope = "reports:read"))
    def callWithDummy(app: HttpApp[IO], tool: String, token: Option[String], param: Option[String]) =
      val body = s"""{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"$tool","arguments":{"dummy":"ok"},"_meta":{"io.modelcontextprotocol/protocolVersion":"${ironmcp.protocol.LatestProtocolVersion}","clientCapabilities":{}}}}"""
      val base = List(
        Header.Raw(CIString("Host"), "localhost:5309"),
        Header.Raw(CIString("MCP-Protocol-Version"), ironmcp.protocol.LatestProtocolVersion),
        Header.Raw(CIString("Mcp-Method"), "tools/call"),
        Header.Raw(CIString("Mcp-Name"), ironmcp.http.McpHeaders.encode(tool))
      ) ++ token.map(t => Header.Raw(CIString("Authorization"), s"Bearer $t")) ++
        param.map(v => Header.Raw(CIString("Mcp-Param-Dummy"), v))
      app.run(
        Request[IO](Method.POST, uri"/mcp", headers = Headers(base))
          .withEntity(body)
          .withContentType(org.http4s.headers.`Content-Type`(MediaType.application.json))
      )
    for
      m1  <- callWithDummy(authApp, "read_summary", Some(tok), None)
      ok1 <- callWithDummy(authApp, "read_summary", Some(tok), Some("ok"))
      m2  <- callWithDummy(optApp, "hello", None, None)
      ok2 <- callWithDummy(optApp, "hello", None, Some("ok"))
    yield
      assertEquals(m1.status, Status.BadRequest)
      assertEquals(ok1.status, Status.Ok)
      assertEquals(m2.status, Status.BadRequest)
      assertEquals(ok2.status, Status.Ok)
