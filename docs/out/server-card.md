# MCP Server Cards (`io.modelcontextprotocol/server-card`)

**MCP Server Cards** (SEP-2127, `ext-server-card` v1) publish static, pre-connection metadata about a remote MCP server at `<streamable-http-url>/server-card` (and domain-level discovery via `/.well-known/ai-catalog.json`). Clients, registries, and webhook receivers can discover a server's identity, transport endpoints, supported protocol versions, and extension metadata (such as webhook signing keys and egress IP ranges) before opening an MCP session.

Server Cards intentionally omit capabilities and primitive listings (tools, resources, prompts): those stay authoritative at runtime via `server/discover` and list operations.

`iron-mcp-server-card` is a JVM-only, reflection-free module built on `iron-mcp-core` and `iron-mcp-http`:

```scala
libraryDependencies += "io.github.danbills" %% "iron-mcp-server-card" % "<version>"
```

---

## 1. Building a `ServerCard` (`ServerCardBuilder`)

`ServerCardBuilder` derives a card from your live `McpServer`, `Implementation`, `DiscoverResult`, or any `ServerHandler` (`fromHandler` queries `server/discover`), so identity and supported protocol versions stay in one place.

To publish webhook verification keys and egress IP ranges under `remotes[].extensionsInfo["io.modelcontextprotocol/events"]`, pass `Ed25519WebhookSigner.toJwk` (from `iron-mcp-events-http`) into `EventsExtensionInfo.webhooks`:

```scala
import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.events.http.Ed25519WebhookSigner
import ironmcp.http.McpHttp
import ironmcp.protocol.*
import ironmcp.server.*
import ironmcp.servercard.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.implicits.*

val webhookSigner = Ed25519WebhookSigner.generate(kid = "orders-2026-01")
val webhookJwk    = Ed25519WebhookSigner.toJwk(webhookSigner.kid, webhookSigner.publicKey)

val eventsInfo = EventsExtensionInfo.webhooks(
  signingKeys = List(webhookJwk),
  egressIpRanges = List("203.0.113.0/24")
)

val mcpServer = McpServer[IO](
  info = Implementation(
    name = "com.example/orders",
    version = "1.2.0",
    title = Some("Orders MCP"),
    description = Some("Order lookup and real-time order events.")
  )
)

val card: ServerCard = ServerCardBuilder
  .fromServer(
    server = mcpServer,
    endpointUrl = "https://mcp.example.com/mcp",
    extensionsInfo = Some(Map(eventsInfo.toExtensionEntry)),
    repository = Some(
      Repository(
        url = "https://github.com/example/orders-mcp",
        source = "github"
      )
    )
  )
  .fold(err => throw new IllegalStateException(err), identity)
```

```scala
println(s"schema:  ${card.schema}")
// schema:  https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json
println(s"name:    ${card.name}")
// name:    com.example/orders
println(s"remotes: ${card.remotes.map(_.map(_.url)).getOrElse(Nil)}")
// remotes: List(https://mcp.example.com/mcp)
println(s"jwk kid: ${webhookJwk("kid").flatMap(_.asString).getOrElse("")}")
// jwk kid: orders-2026-01
```

Every field constraint from the upstream v1 JSON Schema (`ServerName`, `ServerVersion`, `ServerDescription`, `ServerTitle`, `RemoteUrl`, `ExtensionKey`, and the required `$schema` URL) is enforced by Iron refinement types at compile time or decode time.

To verify at test or startup time that a static card matches runtime `server/discover`, run `ServerCardBuilder.checkConsistency(card, discoverResult)` (empty list means consistent).

---

## 2. Serving the Card and AI Catalog (`ServerCardRoutes`)

Mount `ServerCardRoutes.routes` alongside `McpHttp.routes`. By default it serves `GET`/`HEAD` at `/mcp/server-card` (or derive the path from any endpoint with `ServerCardRoutes.Config.forMcpPath`), negotiates `application/mcp-server-card+json` and `application/json`, computes a deterministic SHA-256 `ETag` with RFC 9110 `If-None-Match` (`304 Not Modified`), sets `Cache-Control: public, max-age=3600`, and enables CORS headers (`OPTIONS` returns `204`).

For runtime key rotation, use `ServerCardRoutes.dynamicRoutes(loadCard: F[ServerCard])`.

To advertise one or more Server Cards at the domain level (`/.well-known/ai-catalog.json`), construct an `AiCatalog` with `AirUrn.fromServerName` and mount `ServerCardRoutes.aiCatalogRoutes`:

```scala
val airUrn: AirUrn = AirUrn
  .fromServerName(card.name)
  .fold(err => throw new IllegalStateException(err), identity)

val catalog = AiCatalog(
  entries = List(
    AiCatalogEntry.serverCardUrl(
      identifier = airUrn,
      url = "https://mcp.example.com/mcp/server-card"
    )
  )
)

val cardConfig = ServerCardRoutes.Config.forMcpPath("/mcp")

val allRoutes: HttpRoutes[IO] =
  McpHttp.routes(mcpServer) <+>
    ServerCardRoutes.routes[IO](card, cardConfig) <+>
    ServerCardRoutes.aiCatalogRoutes[IO](catalog)
```

```scala
println(s"airUrn:   $airUrn")
// airUrn:   urn:air:example.com:mcp:orders
println(s"cardPath: ${cardConfig.path}")
// cardPath: /mcp/server-card
```

---

## 3. Discovering and Verifying Cards (`ServerCardClient`)

`ServerCardClient` fetches Server Cards and AI Catalogs over any http4s `Client[F]`. It enforces HTTPS by default (loopback `http://` is allowed for local development), refuses `3xx` redirects, bounds response bodies (`maxBodyBytes`, 256 KiB default), checks `Content-Type`, and supports conditional `If-None-Match` revalidation.

Security-sensitive `Remote.extensionsInfo` entries (such as webhook signing keys and egress IP ranges) must only be trusted when the card was fetched from the exact same HTTPS origin as the remote endpoint. `ServerCardClient.trustedExtensionsInfo` (and `isSameOriginHttps`) enforces that check:

```scala
val httpClient: Client[IO] = Client.fromHttpApp(allRoutes.orNotFound)
val endpointUri            = uri"https://mcp.example.com/mcp"

val firstFetch = ServerCardClient
  .fetchFromEndpoint(httpClient, endpointUri)
  .unsafeRunSync()

val (fetchedCard, etag, sourceUri) = firstFetch match
  case ServerCardFetchResult.Card(c, tag, _, src) => (c, tag, src)
  case other => throw new IllegalStateException(s"unexpected result: $other")

val revalidated = ServerCardClient
  .fetchFromEndpoint(httpClient, endpointUri, ifNoneMatch = etag)
  .unsafeRunSync()

val fetchedCatalog = ServerCardClient
  .fetchCatalog(httpClient, uri"https://mcp.example.com/.well-known/ai-catalog.json")
  .unsafeRunSync()

val remote = fetchedCard.remotes.toList.flatten.head
val sameOriginInfo = ServerCardClient.trustedExtensionsInfo(sourceUri, remote)
val crossOriginInfo =
  ServerCardClient.trustedExtensionsInfo(uri"https://registry.other.example/card", remote)

val decodedEventsInfo = remote.eventsInfo.fold(e => throw e, identity)
```

```scala
println(s"fetched:         ${fetchedCard.name} v${fetchedCard.version}")
// fetched:         com.example/orders v1.2.0
println(s"revalidated:     ${revalidated.isInstanceOf[ServerCardFetchResult.NotModified]}")
// revalidated:     true
println(s"catalog entries: ${fetchedCatalog.serverCardEntries.size}")
// catalog entries: 1
println(s"same-origin ok:  ${sameOriginInfo.isDefined}")
// same-origin ok:  true
println(s"cross-origin:    ${crossOriginInfo.isDefined}")
// cross-origin:    false
println(s"egress ranges:   ${decodedEventsInfo.flatMap(_.webhooks).flatMap(_.egressIpRanges).getOrElse(Nil)}")
// egress ranges:   List(203.0.113.0/24)
```

If a remote URL uses `{variable}` templates (e.g., `https://{tenant}.example.com/mcp`), resolve the concrete URI first with `remote.resolveUrl(Map("tenant" -> "acme"))` and pass it as `resolvedRemoteUri` to `ServerCardClient.trustedExtensionsInfo`.
