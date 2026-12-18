# Events Extension (`io.modelcontextprotocol/events`)

The **Events Extension** (SEP-3415, Beta) adds asynchronous event subscriptions to stateless MCP `2026-07-28`. Servers advertise typed event catalogs with derived input and payload schemas, and clients consume occurrences over whichever delivery modes an event type supports:

- **Poll (`events/poll`)** — stateless cursor-based pagination with `maxAgeMs`, `maxEvents`, `hasMore`, `truncated`, and server-guided `nextPollMs`.
- **Push (`events/stream`)** — long-lived incremental notifications (`active`, `event`, `heartbeat`, `error`, `terminated`) tied to the request's `subscriptionId` over Streamable HTTP SSE or concurrent stdio.
- **Webhook (`events/subscribe` / `events/unsubscribe`)** — outbound HTTPS callbacks signed with Standard Webhooks (`v1` HMAC-SHA256 and optional `v1a` Ed25519), protected by endpoint verification and delivery-time SSRF controls.

`iron-mcp` splits the extension into two reflection-free modules:

- `iron-mcp-events` (cross-built for JVM and Scala Native): wire models, typed `McpEvent` definitions, `ReplayBuffer`, `EventSet` / `DynamicEventSet`, `EventsServer`, `EventsClient`, `WebhookSigning`, event-sourced `WebhookStore` (plus `FileWebhookStore` on the JVM), and `WebhookDispatcher`.
- `iron-mcp-events-http` (JVM-only): `SsrfGuard`, `HttpWebhookTransport`, `Ed25519WebhookSigner`, `WebhookReceiverRoutes`, and `EventsHttp` (`Mcp-Name` and `Mcp-Param-*` header wiring).

```scala
libraryDependencies += "io.github.danbills" %% "iron-mcp-events"      % "<version>" // JVM & Scala Native
libraryDependencies += "io.github.danbills" %% "iron-mcp-events-http" % "<version>" // JVM-only HTTP & webhooks
```

---

## 1. Defining Typed Events (`McpEvent`)

Like `McpTool`, `McpEvent` derives both `inputSchema` and `payloadSchema` at compile time from Scala 3 mirrors and Iron refinement types. Top-level scalar input properties can declare `"x-mcp-header"` mappings via `headerParams` so Streamable HTTP mirrors them into `Mcp-Param-*` headers for routing and policy inspection.

```scala mdoc
import cats.data.NonEmptyList
import cats.effect.{IO, Resource}
import cats.effect.std.SecureRandom
import cats.effect.unsafe.implicits.global
import io.circe.*
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.events.*
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import scala.concurrent.duration.*

final case class OrderFilter(
    tenant: String :| (Not[Empty] DescribedAs "Tenant identifier"),
    region: String :| (Not[Empty] DescribedAs "Deployment region")
) derives Encoder.AsObject, Decoder, JsonSchemaOf

final case class OrderPlaced(
    orderId: String :| (Not[Empty] DescribedAs "Order identifier"),
    totalCents: Int :| (Positive DescribedAs "Total amount in cents")
) derives Encoder.AsObject, Decoder, JsonSchemaOf

val orderBuffer: ReplayBuffer[IO] =
  ReplayBuffer.inMemory[IO](maxRetained = 256).unsafeRunSync()

val orderEventBuilder = McpEvent[OrderFilter, OrderPlaced](
  name = "orders.placed",
  description = "Emitted whenever a customer order is placed.",
  delivery = NonEmptyList.of(
    EventDeliveryMode.Poll,
    EventDeliveryMode.Push,
    EventDeliveryMode.Webhook
  ),
  headerParams = Map("tenant" -> "Tenant", "region" -> "Region")
)

val orderEvent: McpEvent[IO] = orderEventBuilder.fromBuffer[IO](
  bufferFor = _ => IO.pure(orderBuffer),
  defaultNextPollMs = 50L,
  authorize = Some((principal, filter) =>
    // Allow unauthenticated local demos or principals matching the requested tenant.
    IO.pure(principal.forall(_ == (filter.tenant: String)))
  )
)

println(s"headerParams: ${orderEvent.headerParams}")
println(s"schemaEpoch:  ${orderEvent.schemaEpoch}")
```

`fromBuffer` wires `poll`, `stream`, and `webhook` handlers for whichever modes `delivery` declares. For custom backends (such as a database log or message broker), use `orderEventBuilder.build[IO](poll = ..., stream = ..., webhook = ..., authorize = ...)` instead. Use `ReplayBuffer.nonReplayable[IO]` for live-only streams where historical replay is not supported (`cursor = None`, `truncated = false`).

---

## 2. Server Setup (`EventSet`, `DynamicEventSet`, `EventsServer`)

Wrap any `ServerHandler[F]` with `EventsServer`. It advertises `io.modelcontextprotocol/events` in `server/discover` capabilities, dispatches all five event RPC methods, enforces per-principal concurrent stream limits, and emits periodic heartbeats on open push streams.

Use `EventSet.of(...)` for a fixed catalog, or `EventSet.dynamic[IO](...)` (`DynamicEventSet`) when event types are registered or removed at runtime. A `DynamicEventSet` advertises `listChanged: true` and bridges catalog mutations onto `subscriptions/listen` when clients subscribe with `SubscriptionFilter(eventsListChanged = Some(true))`:

```scala mdoc
val dynamicCatalog: DynamicEventSet[IO] =
  EventSet.dynamic[IO](initial = List(orderEvent)).unsafeRunSync()

val baseServer: McpServer[IO] = McpServer[IO](
  info = Implementation(name = "orders-service", version = "1.0.0")
)

val eventsServer: EventsServer[IO] = EventsServer[IO](
  underlying = baseServer,
  provider = dynamicCatalog,
  config = EventsServer.Config[IO](
    defaultHeartbeatMs = 5000L,
    minHeartbeatMs = 100L,
    maxConcurrentStreamsPerPrincipal = Some(4)
  )
)
```

For multi-tenant or authenticated transports (and mandatory for webhook subscriptions), bind the caller's identity per request with `forPrincipal`. The returned view shares the underlying stream concurrency limiter with zero extra allocations:

```scala mdoc:silent
val acmeServer: EventsServer[IO] = eventsServer.forPrincipal(Some("acme"))
```

If an authenticated transport (`iron-mcp-auth`) builds a per-request scoped server, declare event scopes on `AuthPolicy` with `policy.withEvent("orders.placed", "events:orders:read")` (webhook `events/subscribe` and `events/unsubscribe` always require authentication even if an event is `Access.Public`), filter the catalog per caller so hidden event types never leak in `events/list` or cursors, and bind `claims.principal`:

```scala
val scopedEvents = eventsServer
  .withUnderlying(scopedMcp)
  .withProvider(dynamicCatalog.filter(et => policy.allowsEvent(et.name, claims)))
  .forPrincipal(claims.principal)
```

---

## 3. Consuming Events (`EventsClient`)

`EventsClient` declares `io.modelcontextprotocol/events` in `RequestMeta.clientCapabilities.extensions`, validates `x-mcp-header` annotations on every `EventType` returned by `events/list`, and provides both untyped and typed APIs for polling, push streaming, and webhooks.

### Discovery & Listing

```scala mdoc
val discoveryDemo: IO[(Boolean, Boolean, List[String])] = for {
  client   <- EventsClient.inProcess[IO](acmeServer)
  discover <- client.discover
  catalog  <- client.listAllEvents()
} yield (
  client.supportsEvents(discover.capabilities),
  client.supportsListChanged(discover.capabilities),
  catalog.map(et => et.name: String)
)

val (supportsEvents, supportsListChanged, eventNames) = discoveryDemo.unsafeRunSync()
println(s"events=$supportsEvents, listChanged=$supportsListChanged, catalog=$eventNames")
```

### Stateless Polling (`poll` / `pollStream`)

Polling starts by bootstrapping a cursor (`cursor = None`), then passes the returned cursor on subsequent requests. `pollStream` / `pollStreamTyped` runs that loop as an `fs2.Stream`, re-polling immediately when `hasMore` is `true`, sleeping at least `minPollFloorMs` otherwise, and invoking `onTruncated` if bounded retention skipped events:

```scala mdoc
val acmeFilter = OrderFilter(tenant = "acme", region = "us-east")

val pollDemo: IO[List[OrderPlaced]] = for {
  client <- EventsClient.inProcess[IO](acmeServer)
  boot   <- client.pollTyped[OrderFilter, OrderPlaced]("orders.placed", acmeFilter)
  _      <- orderBuffer.publish(
              orderEventBuilder.occurrence(
                eventId = "evt-100",
                timestamp = "2026-12-18T12:00:00Z",
                payload = OrderPlaced(orderId = "ord-100", totalCents = 4200)
              )
            )
  _      <- orderBuffer.publish(
              orderEventBuilder.occurrence(
                eventId = "evt-101",
                timestamp = "2026-12-18T12:00:01Z",
                payload = OrderPlaced(orderId = "ord-101", totalCents = 8900)
              )
            )
  items  <- client
              .pollStreamTyped[OrderFilter, OrderPlaced](
                name = "orders.placed",
                arguments = acmeFilter,
                initialCursor = boot.cursor,
                minPollFloorMs = 10L
              )
              .take(2)
              .map(_.data)
              .compile
              .toList
} yield items

val polledOrders = pollDemo.unsafeRunSync()
println(s"polled: $polledOrders")
```

### Incremental Push Streams (`stream` & `streamResilient`)

`stream` opens an `events/stream` request and routes notifications incrementally by `_meta["io.modelcontextprotocol/subscriptionId"]`. Once `Active` arrives with `heartbeatMs`, the client enforces a `3 * heartbeatMs` liveness watchdog (raising `StreamStalledException` on silence) and emits `notifications/cancelled` when the consumer stops early so stdio servers release immediately.

`streamResilient` wraps `stream` with bounded exponential backoff + jitter (`ReconnectPolicy`), automatically resuming from the latest observed cursor after stalls or transient transport errors while failing fast on non-retryable RPC errors (`NotFound`, `Forbidden`, `InvalidParams`, `Unsupported`, etc.):

```scala mdoc
val streamDemo: IO[List[OrderPlaced]] = for {
  client <- EventsClient.inProcess[IO](acmeServer)
  start  <- orderBuffer.currentCursor
  _      <- orderBuffer.publish(
              orderEventBuilder.occurrence(
                eventId = "evt-102",
                timestamp = "2026-12-18T12:00:02Z",
                payload = OrderPlaced(orderId = "ord-102", totalCents = 1500)
              )
            )
  seen   <- client
              .streamResilientTyped[OrderFilter, OrderPlaced](
                name = "orders.placed",
                arguments = acmeFilter,
                cursor = start,
                heartbeatMs = Some(200L),
                policy = ReconnectPolicy(
                  initialBackoff = 50.millis,
                  maxBackoff = 2.seconds,
                  maxReconnectAttempts = Some(3)
                )
              )
              .collect { case TypedEventStreamNotification.Event(occ, _) => occ.data }
              .take(1)
              .compile
              .toList
} yield seen

println(s"streamed: ${streamDemo.unsafeRunSync()}")
```

---

## 4. Webhooks, Durability & Security

Webhook delivery spans both modules: `iron-mcp-events` owns signing, durable state, and the delivery engine (`WebhookDispatcher`), while `iron-mcp-events-http` provides SSRF-hardened outbound delivery (`SsrfGuard` + `HttpWebhookTransport`), optional Ed25519 asymmetric signing (`Ed25519WebhookSigner`), and receiver routes (`WebhookReceiverRoutes`).

### Outbound SSRF Guard & Asymmetric Signing

`SsrfGuard` resolves hostnames at delivery/verification time, blocks any resolution containing a non-globally-routable IANA IPv4 or IPv6 address (loopback, RFC 1918, CGNAT, link-local / cloud metadata, documentation, multicast, IPv4-mapped IPv6, etc.), pins the TCP socket to the validated IP while preserving TLS SNI, certificate hostname checks, and the original `Host` header, never follows `3xx` redirects, and sanitizes failures into `WebhookErrorCategory`.

```scala mdoc
import ironmcp.events.http.*
import java.net.InetAddress

val publicOk  = SsrfGuard.isGloballyRoutable(InetAddress.getByName("93.184.216.34"))
val metaOk    = SsrfGuard.isGloballyRoutable(InetAddress.getByName("169.254.169.254"))
val privateOk = SsrfGuard.isGloballyRoutable(InetAddress.getByName("10.0.0.1"))
println(s"public=$publicOk, metadata=$metaOk, private=$privateOk")

// Production outbound transport (resolves DNS per delivery, blocks private IPs):
val prodTransport: WebhookTransport[IO] = HttpWebhookTransport.default[IO]

// Optional Ed25519 signer ("v1a,<base64>") + Server Card JWK:
val ed25519Signer = Ed25519WebhookSigner.generate(kid = "orders-2026-01")
println(s"Server Card JWK kty=${ed25519Signer.jwk("kty")}, crv=${ed25519Signer.jwk("crv")}")
```

### Durable Webhook Store, Receiver Routes & End-to-End Delivery

On the JVM, `FileWebhookStore.open(dir)` journals subscriptions (including no-expiry subscriptions and secret-rotation grace windows) and per-`(principal, url)` verification records through `iron-mcp-eventlog`. After a restart, call `dispatcher.recover(provider)` to reattach active delivery fibers—subscriptions whose event type disappeared or whose `schemaEpoch` changed are automatically terminated with `WebhookBody.Terminated`.

On the receiving side, `WebhookReceiverRoutes` enforces a `256 KiB` body limit (`413`), verifies Standard Webhooks signatures strictly over raw HTTP body bytes (300 s timestamp window, dual-secret rotation, optional Ed25519 `v1a`), answers `WebhookBody.Verification(challenge)` handshakes against pending unbound secrets, returns `503` (or configurable `425`) when a delivery races ahead of `events/subscribe`, and serves `GET /.well-known/mcp-webhook-receiver.json`:

```scala mdoc
import cats.effect.Deferred
import cats.syntax.all.*
import java.nio.file.Files
import org.http4s.implicits.*

val webhookDemo: IO[(SubscribeEventsResult, WebhookBody)] = {
  val dir = Files.createTempDirectory("orders-webhooks")

  val program = for {
    journal <- FileWebhookStore.open[IO](dir)
    store   <- WebhookStore.journaled[IO](journal)
    random  <- Resource.eval(SecureRandom.javaSecuritySecureRandom[IO])
    secrets <- Resource.eval(SecretLookup.inMemory[IO])
    gotBody <- Resource.eval(Deferred[IO, WebhookBody])

    receiverApp = (
      WebhookReceiverRoutes.wellKnownRoutes[IO](List("/webhooks/mcp")) <+>
        WebhookReceiverRoutes.routes[IO](
          secrets = secrets,
          config = WebhookReceiverRoutes.Config[IO](
            path = "/webhooks/mcp",
            verifyAsymmetric = Some(Ed25519WebhookSigner.asymmetricVerifier(List(ed25519Signer.publicKey))),
            onVerificationBound = Some((subId, sec) => secrets.bind(subId, sec))
          )
        )(delivery => gotBody.complete(delivery.body).void)
    ).orNotFound

    // Offline hermetic transport backed by the receiver HttpApp (enforces https://, no redirects).
    transport = HttpWebhookTransport.fromHttpApp[IO](receiverApp)

    dispatcher <- WebhookDispatcher.resource[IO](
                    store = store,
                    transport = transport,
                    random = random,
                    config = WebhookDispatcher.Config[IO](
                      allowNoExpiry = true,
                      asymmetricSigner = Some(ed25519Signer.asDispatcherSigner[IO]),
                      maxSubscriptionsPerPrincipal = Some(10)
                    )
                  )
  } yield (dispatcher, secrets, gotBody)

  program.use { case (dispatcher, secrets, gotBody) =>
    val server = EventsServer[IO](
      underlying = baseServer,
      provider = dynamicCatalog,
      webhookDispatcher = Some(dispatcher)
    ).forPrincipal(Some("acme"))

    val secret = WebhookSecret
      .fromBytes(Array.fill[Byte](32)(42.toByte))
      .fold(err => sys.error(err), identity)
    val callbackUrl: WebhookUrl = "https://receiver.example.com/webhooks/mcp"

    for {
      _      <- secrets.addPending(secret)
      client <- EventsClient.inProcess[IO](server)
      sub    <- client.subscribe(
                  name = "orders.placed",
                  arguments = Some(acmeFilter.asJsonObject),
                  delivery = WebhookDelivery(callbackUrl, secret),
                  ttl = TtlSpec.Millis(300_000L)
                )
      _      <- secrets.bind(sub.id, secret)
      _      <- orderBuffer.publish(
                  orderEventBuilder.occurrence(
                    eventId = "evt-200",
                    timestamp = "2026-12-18T12:01:00Z",
                    payload = OrderPlaced(orderId = "ord-200", totalCents = 9900)
                  )
                )
      body   <- gotBody.get.timeout(5.seconds)
      _      <- client.unsubscribe("orders.placed", Some(acmeFilter.asJsonObject), callbackUrl)
    } yield (sub, body)
  }
}

val (subscription, receivedWebhook) = webhookDemo.unsafeRunSync()
println(s"subscribed id=${subscription.id}, delivered=$receivedWebhook")
```

Notice how `WebhookDispatcher` verifies endpoints in five ordered steps before activating a subscription: cached per-`(principal, url)` record, `allowlist`, `outOfBandVerified`, `/.well-known/mcp-webhook-receiver.json`, and finally a synchronous signed `WebhookBody.Verification(challenge)` POST.

---

## 5. Streamable HTTP Header Mirroring (`EventsHttp`)

Over Streamable HTTP (`iron-mcp-http`), the four named event methods (`events/poll`, `events/stream`, `events/subscribe`, `events/unsubscribe` — never `events/list`) mirror `params.name` in the `Mcp-Name` header. Any scalar input argument annotated with `"x-mcp-header": "<Suffix>"` is also mirrored in `Mcp-Param-<Suffix>` (using RFC-style `=?base64?...?=` encoding when needed), and `McpHttp` rejects mismatches with `-32020 HeaderMismatch`.

`EventsHttp` bridges `EventProvider` / `EventType` definitions onto `McpHttp.Config` and `McpHttpClient`:

```scala mdoc
import ironmcp.http.{McpHttp, McpHttpClient}
import org.http4s.{Headers, Uri}
import org.http4s.client.Client

val httpDemo: IO[PollEventsResult] = for {
  httpConfig <- EventsHttp.withEventParamHeadersForProvider[IO](
                  McpHttp.Config(allowHost = _ => true, allowOrigin = _ => true),
                  dynamicCatalog
                )
  routes      = McpHttp.routes[IO](acmeServer, httpConfig)
  httpClient  = Client.fromHttpApp(routes.orNotFound)
  endpoint    = Uri.unsafeFromString("http://localhost/mcp")
  paramLookup = EventsHttp.paramHeaders(List(orderEvent.definition))
  client     <- EventsClient.withTransport[IO](router =>
                  McpHttpClient.transport[IO](
                    client = httpClient,
                    endpoint = endpoint,
                    headers = IO.pure(Headers.empty),
                    onNotification = router,
                    paramHeaders = paramLookup
                  )
                )
  res        <- client.poll("orders.placed", arguments = Some(acmeFilter.asJsonObject))
} yield res

val httpPoll = httpDemo.unsafeRunSync()
println(s"HTTP poll cursor=${httpPoll.cursor}, nextPollMs=${httpPoll.nextPollMs}")
```

In production HTTP clients, pass `paramHeaders`, an `onNotification` router (for SSE `events/stream` push notifications and progress), and an `idleConnectionTime` above `3 * heartbeatMs` (or `Duration.Inf`) so Ember does not close quiet SSE streams:

```scala
val transportRes = McpHttpClient.ember[IO](
  endpoint = endpoint,
  paramHeaders = paramLookup,
  onNotification = Some(router),
  idleConnectionTime = Some(Duration.Inf)
)
```

---

## 6. Protocol Wire Reference

### `events/poll` Response
```json
{
  "jsonrpc": "2.0",
  "id": "evt-2",
  "result": {
    "resultType": "complete",
    "events": [
      {
        "eventId": "evt-100",
        "name": "orders.placed",
        "timestamp": "2026-12-18T12:00:00Z",
        "data": { "orderId": "ord-100", "totalCents": 4200 }
      }
    ],
    "cursor": "1",
    "truncated": false,
    "hasMore": false,
    "nextPollMs": 1000
  }
}
```

### `notifications/events/active` & `notifications/events/event`
```json
{
  "jsonrpc": "2.0",
  "method": "notifications/events/active",
  "params": {
    "cursor": "1",
    "truncated": false,
    "heartbeatMs": 30000,
    "_meta": { "io.modelcontextprotocol/subscriptionId": "evt-3" }
  }
}
```
```json
{
  "jsonrpc": "2.0",
  "method": "notifications/events/event",
  "params": {
    "eventId": "evt-102",
    "name": "orders.placed",
    "timestamp": "2026-12-18T12:00:02Z",
    "data": { "orderId": "ord-102", "totalCents": 1500 },
    "cursor": "2",
    "_meta": { "io.modelcontextprotocol/subscriptionId": "evt-3" }
  }
}
```

### SEP-3415 Error Codes

| Code | Name | Typical Cause |
| --- | --- | --- |
| `-32023` | `NotFound` | Unknown event name (`data.kind = "event"`) or webhook subscription (`data.kind = "subscription"`) |
| `-32024` | `Forbidden` | Missing principal for webhooks or `McpEvent.authorize` returned `false` |
| `-32025` | `ResourceExhausted` | Per-principal concurrent stream or webhook subscription quota reached |
| `-32026` | `Unsupported` | Event does not support requested delivery mode, or incompatible `schema_changed` on recovery |
| `-32027` | `CallbackEndpointError` | Outbound webhook endpoint verification failed (categorized in `data.reason`) |
