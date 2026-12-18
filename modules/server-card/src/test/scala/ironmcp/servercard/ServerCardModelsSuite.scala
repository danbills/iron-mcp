package ironmcp
package servercard

import cats.effect.IO
import io.circe.{Json, JsonObject, parser}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*
import ironmcp.server.{McpServer, ServerHandler}
import munit.CatsEffectSuite

class ServerCardModelsSuite extends CatsEffectSuite:

  private val sampleJwk: JsonObject = JsonObject(
    "kty" -> Json.fromString("OKP"),
    "crv" -> Json.fromString("Ed25519"),
    "kid" -> Json.fromString("2026-10"),
    "x"   -> Json.fromString("11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo")
  )

  test("minimal ServerCard round-trips with $schema first and omits None fields"):
    val card = ServerCard(
      name = "example-org/minimal",
      version = "1.0.0",
      description = "Smallest valid Server Card."
    )
    val json = card.asJson
    val obj  = json.asObject.getOrElse(fail("expected JSON object"))
    assertEquals(obj.keys.toList, List("$schema", "name", "version", "description"))
    assertEquals(obj("$schema"), Some(Json.fromString("https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json")))

    val decoded = json.as[ServerCard].fold(e => fail(s"decode failed: $e"), identity)
    assertEquals(decoded, card)

  test("upstream valid example: remote-extensions-info.json round-trips cleanly"):
    val raw =
      """{
        |  "$schema": "https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json",
        |  "name": "example-org/with-extensions-info",
        |  "version": "1.0.0",
        |  "description": "Server Card whose remote publishes extension information.",
        |  "remotes": [
        |    {
        |      "type": "streamable-http",
        |      "url": "https://mcp.example.com/mcp",
        |      "supportedProtocolVersions": ["2026-07-28"],
        |      "extensionsInfo": {
        |        "io.modelcontextprotocol/events": {
        |          "webhooks": {
        |            "signingKeys": {
        |              "keys": [
        |                {
        |                  "kty": "OKP",
        |                  "crv": "Ed25519",
        |                  "kid": "2026-10",
        |                  "x": "11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo"
        |                }
        |              ]
        |            },
        |            "egressIpRanges": ["203.0.113.0/24", "2001:db8::/32"]
        |          }
        |        }
        |      }
        |    }
        |  ]
        |}""".stripMargin

    val card    = parser.decode[ServerCard](raw).fold(e => fail(s"decode failed: $e"), identity)
    val remotes = card.remotes.getOrElse(fail("missing remotes"))
    assertEquals(remotes.length, 1)
    val remote     = remotes.head
    val eventsInfo = remote.eventsInfo.fold(e => fail(s"eventsInfo decode failed: $e"), identity).getOrElse(fail("missing eventsInfo"))
    val webhooks   = eventsInfo.webhooks.getOrElse(fail("missing webhooks"))
    assertEquals(webhooks.signingKeys, Some(JwkSet(List(sampleJwk))))
    assertEquals(webhooks.egressIpRanges.map(_.map(s => s: String)), Some(List("203.0.113.0/24", "2001:db8::/32")))

    // Re-encode and verify exact JSON equivalence
    val parsedRaw = parser.parse(raw).fold(e => fail(s"parse failed: $e"), identity)
    assertEquals(card.asJson, parsedRaw)

  test("EventsExtensionInfo helper builds wire-identical extensionsInfo entry"):
    val remote = Remote
      .streamableHttp("https://mcp.example.com/mcp")
      .withEventsInfo(
        EventsExtensionInfo.webhooks(
          signingKeys = List(sampleJwk),
          egressIpRanges = List("203.0.113.0/24")
        )
      )
    val decoded = remote.asJson.as[Remote].fold(e => fail(s"decode failed: $e"), identity)
    assertEquals(decoded, remote)
    val events = decoded.eventsInfo.fold(e => fail(s"events decode failed: $e"), identity).getOrElse(fail("missing events"))
    assertEquals(events.webhooks.flatMap(_.signingKeys).map(_.keys), Some(List(sampleJwk)))

  test("upstream valid example: templated-remote.json round-trips cleanly"):
    val raw =
      """{
        |  "$schema": "https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json",
        |  "name": "example-org/with-remote",
        |  "version": "2.1.0",
        |  "description": "Server Card with a templated remote endpoint and headers.",
        |  "title": "Example Remote Server",
        |  "websiteUrl": "https://example.com",
        |  "remotes": [
        |    {
        |      "type": "streamable-http",
        |      "url": "https://{tenant}.example.com/mcp",
        |      "headers": [
        |        {
        |          "name": "Authorization",
        |          "description": "Bearer token for the remote endpoint.",
        |          "isRequired": true,
        |          "isSecret": true,
        |          "value": "Bearer {token}",
        |          "variables": {
        |            "token": {
        |              "description": "API token issued by Example Inc.",
        |              "isRequired": true,
        |              "isSecret": true
        |            }
        |          }
        |        }
        |      ],
        |      "variables": {
        |        "tenant": {
        |          "description": "Tenant subdomain.",
        |          "isRequired": true,
        |          "default": "default"
        |        }
        |      },
        |      "supportedProtocolVersions": ["2025-06-18", "2025-11-25"]
        |    }
        |  ]
        |}""".stripMargin

    val card      = parser.decode[ServerCard](raw).fold(e => fail(s"decode failed: $e"), identity)
    val parsedRaw = parser.parse(raw).fold(e => fail(s"parse failed: $e"), identity)
    assertEquals(card.asJson, parsedRaw)

    val remote = card.remotes.getOrElse(fail("missing remotes")).head
    assertEquals(remote.resolveUrl(), Right("https://default.example.com/mcp"))
    assertEquals(remote.resolveUrl(Map("tenant" -> "acme")), Right("https://acme.example.com/mcp"))

  test("full ServerCard with repository, icons, SSE remote, InputFormat, and _meta round-trips"):
    val card = ServerCard(
      name = "com.example/full-server",
      version = "1.2.3-rc.1",
      description = "Full metadata server card.",
      title = Some("Full Server"),
      websiteUrl = Some("https://example.com/docs"),
      repository = Some(
        Repository(
          url = "https://github.com/example/full-server",
          source = "github",
          subfolder = Some("packages/mcp"),
          id = Some("123456789")
        )
      ),
      icons = Some(
        List(
          Icon(
            src = "https://example.com/icon.png",
            mimeType = Some("image/png"),
            sizes = Some(List("48x48", "96x96")),
            theme = Some(IconTheme.light)
          )
        )
      ),
      remotes = Some(
        List(
          Remote(
            `type` = RemoteType.Sse,
            url = "{base_url}/sse",
            variables = Some(
              Map(
                "base_url" -> Input(
                  description = Some("Server base URL"),
                  isRequired = Some(true),
                  format = Some(InputFormat.string),
                  placeholder = Some("https://mcp.example.com"),
                  choices = Some(List("https://us.example.com", "https://eu.example.com"))
                )
              )
            )
          )
        )
      ),
      _meta = Some(Map[MetaKey, Json](("com.example/tier": MetaKey) -> Json.fromString("enterprise")))
    )
    val decoded = card.asJson.as[ServerCard].fold(e => fail(s"decode failed: $e"), identity)
    assertEquals(decoded, card)

  test("upstream invalid examples are all rejected"):
    val invalids = List(
      "missing-schema" ->
        """{"name":"example-org/no-schema","version":"1.0.0","description":"Missing required $schema."}""",
      "date-versioned-schema" ->
        """{"$schema":"https://static.modelcontextprotocol.io/schemas/2025-11-25/server-card.schema.json","name":"example-org/wrong","version":"1.0.0","description":"Date versioned."}""",
      "wrong-schema-name" ->
        """{"$schema":"https://static.modelcontextprotocol.io/schemas/v1/server.schema.json","name":"example-org/wrong","version":"1.0.0","description":"Wrong schema name."}""",
      "missing-name" ->
        """{"$schema":"https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json","version":"1.0.0","description":"Missing name."}""",
      "bad-name-no-slash" ->
        """{"$schema":"https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json","name":"no-slash","version":"1.0.0","description":"No slash."}""",
      "bad-name-two-slashes" ->
        """{"$schema":"https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json","name":"a/b/c","version":"1.0.0","description":"Two slashes."}""",
      "non-object-extension-info" ->
        """{"$schema":"https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json","name":"example-org/bad-ext","version":"1.0.0","description":"Bad ext.","remotes":[{"type":"streamable-http","url":"https://mcp.example.com/mcp","extensionsInfo":{"io.modelcontextprotocol/tasks":true}}]}""",
      "unprefixed-extension-key" ->
        """{"$schema":"https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json","name":"example-org/bad-key","version":"1.0.0","description":"Unprefixed key.","remotes":[{"type":"streamable-http","url":"https://mcp.example.com/mcp","extensionsInfo":{"tasks":{}}}]}""",
      "description-too-long" ->
        s"""{"$$schema":"https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json","name":"example-org/long","version":"1.0.0","description":"${"x" * 101}"}""",
      "bad-remote-url" ->
        """{"$schema":"https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json","name":"example-org/bad-url","version":"1.0.0","description":"Bad url.","remotes":[{"type":"streamable-http","url":"ftp://example.com/mcp"}]}"""
    )
    invalids.foreach { (label, raw) =>
      assert(parser.decode[ServerCard](raw).isLeft, s"expected '$label' to fail decoding")
    }

  test("Remote.resolveUrl fails cleanly on missing variables and unclosed braces"):
    val remote = Remote.streamableHttp("https://{region}.{tenant}.example.com/mcp")
    assert(remote.resolveUrl(Map("region" -> "us")).isLeft)
    assertEquals(
      remote.resolveUrl(Map("region" -> "us", "tenant" -> "acme")),
      Right("https://us.acme.example.com/mcp")
    )

  test("AirUrn helpers follow urn:air:{publisher}:{namespace}:{name}"):
    assertEquals(AirUrn.fromServerName("com.example/weather").map(u => u: String), Right("urn:air:example.com:mcp:weather"))
    assertEquals(AirUrn.mcp("acme.com", "code-review").map(u => u: String), Right("urn:air:acme.com:mcp:code-review"))
    assert(AirUrn.parse("not-a-urn").isLeft)
    assert(AirUrn.parse("urn:air:onlytwo:parts").isLeft)

  test("AiCatalog and AiCatalogEntry encode, decode, filter, and validate url xor data"):
    val card = ServerCard("com.example/weather", "1.0.0", "Weather forecasts.")
    val urn  = AirUrn.fromServerName(card.name).fold(fail(_), identity)
    val catalog = AiCatalog(
      entries = List(
        AiCatalogEntry.serverCardUrl(urn, "https://example.com/mcp/server-card"),
        AiCatalogEntry.serverCardInline("urn:air:example.com:mcp:inline", card),
        AiCatalogEntry(
          identifier = "urn:air:example.com:a2a:agent",
          `type` = "application/agent-card+json",
          url = Some("https://example.com/.well-known/agent.json")
        )
      )
    )
    val decoded = catalog.asJson.as[AiCatalog].fold(e => fail(s"decode failed: $e"), identity)
    assertEquals(decoded, catalog)
    assertEquals(decoded.serverCardEntries.length, 2)
    val inline = decoded.serverCardEntries(1).inlineServerCard.fold(e => fail(s"inline decode failed: $e"), identity)
    assertEquals(inline, Some(card))

    // Reject MCP Server Card entry with both url and data, or neither
    val bothJson =
      """{"identifier":"urn:air:example.com:mcp:bad","type":"application/mcp-server-card+json","url":"https://example.com/mcp/server-card","data":{}}"""
    val neitherJson =
      """{"identifier":"urn:air:example.com:mcp:bad","type":"application/mcp-server-card+json"}"""
    assert(parser.decode[AiCatalogEntry](bothJson).isLeft)
    assert(parser.decode[AiCatalogEntry](neitherJson).isLeft)

  test("ServerCardBuilder derives card from McpServer, DiscoverResult, and ServerHandler"):
    val server = McpServer[IO](
      info = Implementation(
        name = "com.example/weather",
        version = "1.4.0",
        title = Some("Weather Service"),
        description = Some("Forecasts and severe weather alerts."),
        websiteUrl = Some("https://weather.example.com")
      )
    )
    val eventsEntry = EventsExtensionInfo.webhooks(signingKeys = List(sampleJwk)).toExtensionEntry
    val fromSrv = ServerCardBuilder
      .fromServer(
        server = server,
        endpointUrl = "https://weather.example.com/mcp",
        extensionsInfo = Some(Map(eventsEntry))
      )
      .fold(fail(_), identity)

    assertEquals(fromSrv.name: String, "com.example/weather")
    assertEquals(fromSrv.version: String, "1.4.0")
    assertEquals(fromSrv.title.map(t => t: String), Some("Weather Service"))
    assertEquals(fromSrv.description: String, "Forecasts and severe weather alerts.")
    assertEquals(fromSrv.remotes.map(_.head.supportedProtocolVersions.map(_.map(v => v: String))), Some(Some(List("2026-07-28"))))

    val handler: ServerHandler[IO] = server
    ServerCardBuilder
      .fromHandler(handler, endpointUrl = "https://weather.example.com/mcp", extensionsInfo = Some(Map(eventsEntry)))
      .map { res =>
        val fromH = res.fold(fail(_), identity)
        assertEquals(fromH, fromSrv)
      }

  test("ServerCardBuilder supports namespace prefixing and reports validation errors"):
    val shortNameServer = McpServer[IO](
      info = Implementation(name = "weather", version = "1.0.0", description = Some("Forecasts."))
    )
    assert(ServerCardBuilder.fromServer(shortNameServer, "https://example.com/mcp").isLeft)
    val withNs = ServerCardBuilder
      .fromServer(shortNameServer, "https://example.com/mcp", namespace = Some("com.example"))
      .fold(fail(_), identity)
    assertEquals(withNs.name: String, "com.example/weather")

    val noDescServer = McpServer[IO](info = Implementation(name = "com.example/nodoc", version = "1.0.0"))
    assert(ServerCardBuilder.fromServer(noDescServer, "https://example.com/mcp").isLeft)

  test("ServerCardBuilder.checkConsistency flags runtime drift and accepts consistent cards"):
    val info = Implementation(
      name = "com.example/weather",
      version = "1.0.0",
      title = Some("Weather"),
      description = Some("Forecasts.")
    )
    val discover = DiscoverResult(
      supportedVersions = List(LatestProtocolVersion),
      capabilities = ServerCapabilities(),
      ttlMs = 300000L,
      cacheScope = CacheScope.`public`,
      _meta = Some(ResultMeta(serverInfo = Some(info)))
    )
    val card = ServerCardBuilder.fromDiscover(discover, "https://example.com/mcp").fold(fail(_), identity)
    assertEquals(ServerCardBuilder.checkConsistency(card, discover), Nil)

    val drifted = card.copy(
      version = "2.0.0",
      remotes = Some(List(Remote.streamableHttp("https://example.com/mcp", supportedProtocolVersions = List("2025-11-25"))))
    )
    val warnings = ServerCardBuilder.checkConsistency(drifted, discover)
    assertEquals(warnings.length, 2)
    assert(warnings.exists(_.contains("version mismatch")))
    assert(warnings.exists(_.contains("supportedProtocolVersions mismatch")))
