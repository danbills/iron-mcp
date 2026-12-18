package ironmcp
package servercard

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.autoRefine
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.typelevel.ci.CIString

class ServerCardClientSuite extends CatsEffectSuite:

  private val sampleJwk: JsonObject = JsonObject(
    "kty" -> Json.fromString("OKP"),
    "crv" -> Json.fromString("Ed25519"),
    "kid" -> Json.fromString("2026-10"),
    "x"   -> Json.fromString("11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo")
  )

  private val sampleRemote: Remote = Remote
    .streamableHttp("https://mcp.example.com/mcp")
    .withEventsInfo(EventsExtensionInfo.webhooks(signingKeys = List(sampleJwk)))

  private val sampleCard: ServerCard = ServerCard(
    name = "com.example/weather",
    version = "1.0.0",
    description = "Weather forecasts and alerts.",
    remotes = Some(List(sampleRemote))
  )

  test("fetchFromEndpoint fetches ServerCard and revalidates with ETag (304 Not Modified)"):
    val routes = ServerCardRoutes.routes[IO](sampleCard)
    for
      seenAccept <- Ref.of[IO, Option[String]](None)
      app = HttpApp[IO] { req =>
        seenAccept.set(req.headers.get(CIString("Accept")).map(_.head.value)) *> routes.orNotFound.run(req)
      }
      client = Client.fromHttpApp(app)
      first <- ServerCardClient.fetchFromEndpoint(client, uri"https://mcp.example.com/mcp")
      accept <- seenAccept.get
      (card, etag) = first match
        case ServerCardFetchResult.Card(c, Some(e), cc, src) =>
          assertEquals(cc, Some("public, max-age=3600"))
          assertEquals(src, uri"https://mcp.example.com/mcp/server-card")
          (c, e)
        case other => fail(s"expected Card with ETag, got $other")
      second <- ServerCardClient.fetchFromEndpoint(client, uri"https://mcp.example.com/mcp/", ifNoneMatch = Some(etag))
    yield
      assertEquals(accept, Some("application/mcp-server-card+json, application/json;q=0.9"))
      assertEquals(card, sampleCard)
      second match
        case ServerCardFetchResult.NotModified(e, cc) =>
          assertEquals(e, Some(etag))
          assertEquals(cc, Some("public, max-age=3600"))
        case other => fail(s"expected NotModified, got $other")

  test("serverCardUri and aiCatalogUri validate schemes, loopback HTTP, and credentials"):
    assertEquals(
      ServerCardClient.serverCardUri(uri"https://mcp.example.com/mcp?foo=1#bar"),
      Right(uri"https://mcp.example.com/mcp/server-card")
    )
    assertEquals(
      ServerCardClient.serverCardUri(uri"http://localhost:8080/mcp/"),
      Right(uri"http://localhost:8080/mcp/server-card")
    )
    assertEquals(
      ServerCardClient.serverCardUri(uri"http://127.0.0.1:8080/mcp"),
      Right(uri"http://127.0.0.1:8080/mcp/server-card")
    )
    assertEquals(
      ServerCardClient.aiCatalogUri(uri"https://example.com/some/path"),
      Right(uri"https://example.com/.well-known/ai-catalog.json")
    )

    // Non-loopback HTTP is rejected by default
    assert(ServerCardClient.validateUri(uri"http://example.com/mcp/server-card").isLeft)
    // Loopback HTTP is rejected when allowLoopbackHttp = false
    assert(
      ServerCardClient
        .validateUri(uri"http://localhost/mcp/server-card", ServerCardClient.Config(allowLoopbackHttp = false))
        .isLeft
    )
    // Non-HTTP schemes, missing host, and userinfo are rejected
    assert(ServerCardClient.validateUri(uri"ftp://example.com/mcp/server-card").isLeft)
    assert(ServerCardClient.validateUri(uri"/mcp/server-card").isLeft)
    assert(ServerCardClient.validateUri(uri"https://user:pass@example.com/mcp/server-card").isLeft)

  test("fetch rejects 3xx redirects instead of following them"):
    val redirectApp = HttpApp[IO] { _ =>
      IO.pure(Response[IO](Status.Found).putHeaders(Header.Raw(CIString("Location"), "https://evil.example.com/card")))
    }
    val client = Client.fromHttpApp(redirectApp)
    ServerCardClient.fetch(client, uri"https://mcp.example.com/mcp/server-card").attempt.map {
      case Left(ServerCardError.RedirectNotAllowed(_, 302, Some("https://evil.example.com/card"))) => ()
      case other => fail(s"expected RedirectNotAllowed, got $other")
    }

  test("fetch enforces maxBodyBytes cap"):
    val routes = ServerCardRoutes.routes[IO](sampleCard)
    val client = Client.fromHttpApp(routes.orNotFound)
    ServerCardClient
      .fetch(client, uri"https://mcp.example.com/mcp/server-card", config = ServerCardClient.Config(maxBodyBytes = 32))
      .attempt
      .map {
        case Left(ServerCardError.BodyTooLarge(_, 32)) => ()
        case other                                     => fail(s"expected BodyTooLarge, got $other")
      }

  test("fetch rejects unexpected Content-Type, malformed JSON, and non-200 statuses"):
    val htmlClient = Client.fromHttpApp(HttpApp[IO](_ => IO.pure(Response[IO](Status.Ok).withEntity("<html></html>").withContentType(`Content-Type`(MediaType.text.html)))))
    val badJsonClient = Client.fromHttpApp(HttpApp[IO](_ => IO.pure(Response[IO](Status.Ok).withEntity("""{"name":"no-schema"}""").withContentType(`Content-Type`(MediaType.application.json)))))
    val errClient = Client.fromHttpApp(HttpApp[IO](_ => IO.pure(Response[IO](Status.NotFound).withEntity("not found"))))

    for
      rHtml <- ServerCardClient.fetch(htmlClient, uri"https://mcp.example.com/mcp/server-card").attempt
      rJson <- ServerCardClient.fetch(badJsonClient, uri"https://mcp.example.com/mcp/server-card").attempt
      r404  <- ServerCardClient.fetch(errClient, uri"https://mcp.example.com/mcp/server-card").attempt
    yield
      assert(rHtml.left.exists(_.isInstanceOf[ServerCardError.UnexpectedContentType]), s"got $rHtml")
      assert(rJson.left.exists(_.isInstanceOf[ServerCardError.InvalidJson]), s"got $rJson")
      assert(r404.left.exists {
        case ServerCardError.UnexpectedStatus(_, 404, "not found") => true
        case _                                                     => false
      }, s"got $r404")

  test("fetchCatalog discovers Server Card URLs and fetches the card end-to-end"):
    val catalog = AiCatalog(
      entries = List(
        AiCatalogEntry.serverCardUrl("urn:air:example.com:mcp:weather", "https://mcp.example.com/mcp/server-card")
      )
    )
    val routes = ServerCardRoutes.aiCatalogRoutes[IO](catalog) <+> ServerCardRoutes.routes[IO](sampleCard)
    val client = Client.fromHttpApp(routes.orNotFound)

    for
      discovered <- ServerCardClient.fetchCatalog(client, uri"https://mcp.example.com/.well-known/ai-catalog.json")
      entry = discovered.serverCardEntries.headOption.getOrElse(fail("missing server card entry"))
      urlStr = entry.url.getOrElse(fail("missing url")): String
      cardUri = Uri.fromString(urlStr).fold(e => fail(s"bad uri: $e"), identity)
      fetched <- ServerCardClient.fetch(client, cardUri)
    yield fetched match
      case ServerCardFetchResult.Card(card, _, _, _) => assertEquals(card, sampleCard)
      case other                                     => fail(s"expected Card, got $other")

  test("isSameOriginHttps and trustedExtensionsInfo enforce same-origin HTTPS trust rule"):
    assert(ServerCardClient.isSameOriginHttps(uri"https://mcp.example.com/mcp/server-card", uri"https://mcp.example.com/mcp"))
    assert(ServerCardClient.isSameOriginHttps(uri"https://MCP.EXAMPLE.COM:443/mcp/server-card", uri"https://mcp.example.com/mcp"))
    assert(!ServerCardClient.isSameOriginHttps(uri"https://other.example.com/mcp/server-card", uri"https://mcp.example.com/mcp"))
    assert(!ServerCardClient.isSameOriginHttps(uri"https://mcp.example.com:8443/mcp/server-card", uri"https://mcp.example.com/mcp"))
    assert(!ServerCardClient.isSameOriginHttps(uri"http://mcp.example.com/mcp/server-card", uri"https://mcp.example.com/mcp"))

    assert(ServerCardClient.trustedExtensionsInfo(uri"https://mcp.example.com/mcp/server-card", sampleRemote).isDefined)
    assertEquals(ServerCardClient.trustedExtensionsInfo(uri"https://catalog.other.com/card", sampleRemote), None)
    assertEquals(ServerCardClient.trustedExtensionsInfo(uri"http://mcp.example.com/mcp/server-card", sampleRemote), None)

    // Templated remote requires resolvedRemoteUri
    val templated = sampleRemote.copy(url = "https://{tenant}.example.com/mcp")
    assertEquals(ServerCardClient.trustedExtensionsInfo(uri"https://acme.example.com/mcp/server-card", templated), None)
    assert(
      ServerCardClient
        .trustedExtensionsInfo(
          uri"https://acme.example.com/mcp/server-card",
          templated,
          resolvedRemoteUri = Some(uri"https://acme.example.com/mcp")
        )
        .isDefined
    )
