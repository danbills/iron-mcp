package ironmcp
package servercard

import cats.effect.{IO, Ref}
import io.circe.{Json, JsonObject, parser}
import io.github.iltotore.iron.autoRefine
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString

class ServerCardRoutesSuite extends CatsEffectSuite:

  private val sampleCard: ServerCard = ServerCard(
    name = "com.example/weather",
    version = "1.0.0",
    description = "Weather forecasts and alerts.",
    remotes = Some(List(Remote.streamableHttp("https://weather.example.com/mcp")))
  )

  private def headerValue(response: Response[IO], name: String): Option[String] =
    response.headers.get(CIString(name)).map(_.head.value)

  test("GET /mcp/server-card returns 200 with normative media type, ETag, Cache-Control, and CORS"):
    val app = ServerCardRoutes.routes[IO](sampleCard).orNotFound
    val req = Request[IO](Method.GET, uri"/mcp/server-card")
      .putHeaders(Header.Raw(CIString("Accept"), "application/mcp-server-card+json"))

    for
      res  <- app.run(req)
      body <- res.bodyText.compile.string
    yield
      assertEquals(res.status, Status.Ok)
      assertEquals(res.contentType.map(_.mediaType), Some(ServerCardRoutes.ServerCardMediaType))
      val etag = headerValue(res, "ETag").getOrElse(fail("missing ETag"))
      assert(etag.startsWith("\"") && etag.endsWith("\""), s"expected strong quoted ETag, got $etag")
      assertEquals(headerValue(res, "Cache-Control"), Some("public, max-age=3600"))
      assertEquals(headerValue(res, "Vary"), Some("Accept"))
      assertEquals(headerValue(res, "Access-Control-Allow-Origin"), Some("*"))
      assertEquals(headerValue(res, "Access-Control-Allow-Methods"), Some("GET, HEAD"))
      assertEquals(headerValue(res, "Access-Control-Allow-Headers"), Some("Accept, Content-Type, If-None-Match"))
      assertEquals(headerValue(res, "Access-Control-Expose-Headers"), Some("ETag"))
      val decoded = parser.decode[ServerCard](body).fold(e => fail(s"decode failed: $e"), identity)
      assertEquals(decoded, sampleCard)

  test("Accept content negotiation selects application/mcp-server-card+json, application/json, or 406"):
    val app = ServerCardRoutes.routes[IO](sampleCard).orNotFound

    for
      noAccept   <- app.run(Request[IO](Method.GET, uri"/mcp/server-card"))
      wildcard   <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("Accept"), "*/*")))
      bothPrefer <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("Accept"), "application/mcp-server-card+json, application/json;q=0.9")))
      jsonOnly   <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("Accept"), "application/json")))
      htmlOnly   <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("Accept"), "text/html")))
    yield
      assertEquals(noAccept.contentType.map(_.mediaType), Some(ServerCardRoutes.ServerCardMediaType))
      assertEquals(wildcard.contentType.map(_.mediaType), Some(ServerCardRoutes.ServerCardMediaType))
      assertEquals(bothPrefer.contentType.map(_.mediaType), Some(ServerCardRoutes.ServerCardMediaType))
      assertEquals(jsonOnly.contentType.map(_.mediaType), Some(MediaType.application.json))
      assertEquals(htmlOnly.status, Status.NotAcceptable)

  test("If-None-Match returns 304 Not Modified for exact, weak, list, and wildcard ETags"):
    val app = ServerCardRoutes.routes[IO](sampleCard).orNotFound

    for
      first <- app.run(Request[IO](Method.GET, uri"/mcp/server-card"))
      etag = headerValue(first, "ETag").getOrElse(fail("missing ETag"))
      exact    <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("If-None-Match"), etag)))
      weak     <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("If-None-Match"), s"W/$etag")))
      listTag  <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("If-None-Match"), s""""other", $etag""")))
      star     <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("If-None-Match"), "*")))
      mismatch <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("If-None-Match"), "\"stale-tag\"")))
      body304  <- exact.bodyText.compile.string
    yield
      assertEquals(exact.status, Status.NotModified)
      assertEquals(body304, "")
      assertEquals(headerValue(exact, "ETag"), Some(etag))
      assertEquals(headerValue(exact, "Cache-Control"), Some("public, max-age=3600"))
      assertEquals(headerValue(exact, "Access-Control-Expose-Headers"), Some("ETag"))
      assertEquals(weak.status, Status.NotModified)
      assertEquals(listTag.status, Status.NotModified)
      assertEquals(star.status, Status.NotModified)
      assertEquals(mismatch.status, Status.Ok)

  test("HEAD returns headers with Content-Length and empty body, and honors If-None-Match"):
    val app = ServerCardRoutes.routes[IO](sampleCard).orNotFound

    for
      getRes  <- app.run(Request[IO](Method.GET, uri"/mcp/server-card"))
      getBody <- getRes.body.compile.to(Array)
      headRes <- app.run(Request[IO](Method.HEAD, uri"/mcp/server-card"))
      headLen <- headRes.body.compile.count
      etag = headerValue(headRes, "ETag").getOrElse(fail("missing ETag"))
      head304 <- app.run(Request[IO](Method.HEAD, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("If-None-Match"), etag)))
    yield
      assertEquals(headRes.status, Status.Ok)
      assertEquals(headLen, 0L)
      assertEquals(headRes.contentLength, Some(getBody.length.toLong))
      assertEquals(headerValue(headRes, "ETag"), headerValue(getRes, "ETag"))
      assertEquals(head304.status, Status.NotModified)

  test("OPTIONS preflight and 405 Method Not Allowed respect cors config"):
    val corsApp   = ServerCardRoutes.routes[IO](sampleCard).orNotFound
    val noCorsApp = ServerCardRoutes.routes[IO](sampleCard, ServerCardRoutes.Config(cors = false, cacheControl = "no-cache")).orNotFound

    for
      optCors   <- corsApp.run(Request[IO](Method.OPTIONS, uri"/mcp/server-card"))
      postCors  <- corsApp.run(Request[IO](Method.POST, uri"/mcp/server-card"))
      delCors   <- corsApp.run(Request[IO](Method.DELETE, uri"/mcp/server-card"))
      optNoCors <- noCorsApp.run(Request[IO](Method.OPTIONS, uri"/mcp/server-card"))
      getNoCors <- noCorsApp.run(Request[IO](Method.GET, uri"/mcp/server-card"))
      otherPath <- corsApp.run(Request[IO](Method.GET, uri"/other"))
    yield
      assertEquals(optCors.status, Status.NoContent)
      assertEquals(headerValue(optCors, "Access-Control-Allow-Origin"), Some("*"))
      assertEquals(postCors.status, Status.MethodNotAllowed)
      assertEquals(headerValue(postCors, "Allow"), Some("GET, HEAD"))
      assertEquals(delCors.status, Status.MethodNotAllowed)
      assertEquals(optNoCors.status, Status.MethodNotAllowed)
      assertEquals(headerValue(getNoCors, "Access-Control-Allow-Origin"), None)
      assertEquals(headerValue(getNoCors, "Cache-Control"), Some("no-cache"))
      assertEquals(otherPath.status, Status.NotFound)

  test("Config.forMcpPath derives <mcpPath>/server-card cleanly"):
    assertEquals(ServerCardRoutes.Config.forMcpPath("/mcp").path: String, "/mcp/server-card")
    assertEquals(ServerCardRoutes.Config.forMcpPath("/api/v1/mcp/").path: String, "/api/v1/mcp/server-card")
    assertEquals(ServerCardRoutes.Config.forMcpPath("/").path: String, "/server-card")

  test("dynamicRoutes updates ETag when card changes (e.g., signing key rotation)"):
    val jwk1 = JsonObject("kty" -> Json.fromString("OKP"), "crv" -> Json.fromString("Ed25519"), "kid" -> Json.fromString("k1"), "x" -> Json.fromString("aaa"))
    val jwk2 = JsonObject("kty" -> Json.fromString("OKP"), "crv" -> Json.fromString("Ed25519"), "kid" -> Json.fromString("k2"), "x" -> Json.fromString("bbb"))
    def cardWith(jwk: JsonObject): ServerCard =
      sampleCard.copy(
        remotes = Some(
          List(Remote.streamableHttp("https://weather.example.com/mcp").withEventsInfo(EventsExtensionInfo.webhooks(signingKeys = List(jwk))))
        )
      )

    for
      ref <- Ref.of[IO, ServerCard](cardWith(jwk1))
      app = ServerCardRoutes.dynamicRoutes[IO](ref.get).orNotFound
      r1 <- app.run(Request[IO](Method.GET, uri"/mcp/server-card"))
      etag1 = headerValue(r1, "ETag").getOrElse(fail("missing ETag 1"))
      r1Cached <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("If-None-Match"), etag1)))
      _        <- ref.set(cardWith(jwk2))
      r2       <- app.run(Request[IO](Method.GET, uri"/mcp/server-card").putHeaders(Header.Raw(CIString("If-None-Match"), etag1)))
      etag2 = headerValue(r2, "ETag").getOrElse(fail("missing ETag 2"))
    yield
      assertEquals(r1Cached.status, Status.NotModified)
      assertEquals(r2.status, Status.Ok)
      assertNotEquals(etag1, etag2)

  test("aiCatalogRoutes serves /.well-known/ai-catalog.json with application/ai-catalog+json and ETag"):
    val catalog = AiCatalog(
      entries = List(AiCatalogEntry.serverCardUrl("urn:air:example.com:mcp:weather", "https://example.com/mcp/server-card"))
    )
    val app = ServerCardRoutes.aiCatalogRoutes[IO](catalog).orNotFound

    for
      res  <- app.run(Request[IO](Method.GET, uri"/.well-known/ai-catalog.json"))
      body <- res.bodyText.compile.string
      etag = headerValue(res, "ETag").getOrElse(fail("missing ETag"))
      res304 <- app.run(Request[IO](Method.GET, uri"/.well-known/ai-catalog.json").putHeaders(Header.Raw(CIString("If-None-Match"), etag)))
    yield
      assertEquals(res.status, Status.Ok)
      assertEquals(res.contentType.map(_.mediaType), Some(ServerCardRoutes.AiCatalogMediaType))
      assertEquals(res304.status, Status.NotModified)
      assertEquals(parser.decode[AiCatalog](body), Right(catalog))
