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

```scala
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
// orderBuffer: ReplayBuffer[[A >: Nothing <: Any] =>> IO[A]] = ironmcp.events.ReplayBuffer$$anon$1@60af27a3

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
// orderEventBuilder: Builder[OrderFilter, OrderPlaced] = ironmcp.events.McpEvent$Builder@ad9fb9a

val orderEvent: McpEvent[IO] = orderEventBuilder.fromBuffer[IO](
  bufferFor = _ => IO.pure(orderBuffer),
  defaultNextPollMs = 50L,
  authorize = Some((principal, filter) =>
    // Allow unauthenticated local demos or principals matching the requested tenant.
    IO.pure(principal.forall(_ == (filter.tenant: String)))
  )
)
// orderEvent: McpEvent[[A >: Nothing <: Any] =>> IO[A]] = McpEvent(
//   definition = EventType(
//     name = "orders.placed",
//     description = "Emitted whenever a customer order is placed.",
//     delivery = NonEmptyList(head = Poll, tail = List(Push, Webhook)),
//     inputSchema = ObjectSchema(
//       properties = ListMap(
//         "tenant" -> JObject(
//           object[description -> "Tenant identifier",minLength -> 1,type -> "string",x-mcp-header -> "Tenant"]
//         ),
//         "region" -> JObject(
//           object[description -> "Deployment region",minLength -> 1,type -> "string",x-mcp-header -> "Region"]
//         )
//       ),
//       required = List("tenant", "region"),
//       additional = object[]
//     ),
//     payloadSchema = object[type -> "object",properties -> {
//   "orderId" : {
//     "description" : "Order identifier",
//     "minLength" : 1,
//     "type" : "string"
//   },
//   "totalCents" : {
//     "description" : "Total amount in cents",
//     "exclusiveMinimum" : 0,
//     "type" : "integer"
//   }
// },required -> [
//   "orderId",
//   "totalCents"
// ]],
//     title = None,
//     _meta = None
//   ),
//   schemaEpoch = "9fb9d47df09ab1fb",
//   validateArgs = ironmcp.events.McpEvent$Builder$$Lambda/0x0000000062a767a8@49e83721,
//   authorize = ironmcp.events.McpEvent$Builder$$Lambda/0x0000000062a76b80@b8f94b1,
//   pollHandler = Some(
//     ironmcp.events.McpEvent$Builder$$Lambda/0x0000000062a77510@2f8625a1
//   ),
//   streamHandler = Some(
//     ironmcp.events.McpEvent$Builder$$Lambda/0x0000000062a77b40@e141985
//   ),
//   webhookSource = Some(
// ...

println(s"headerParams: ${orderEvent.headerParams}")
// headerParams: ListMap(tenant -> Tenant, region -> Region)
println(s"schemaEpoch:  ${orderEvent.schemaEpoch}")
// schemaEpoch:  9fb9d47df09ab1fb
```

`fromBuffer` wires `poll`, `stream`, and `webhook` handlers for whichever modes `delivery` declares. For custom backends (such as a database log or message broker), use `orderEventBuilder.build[IO](poll = ..., stream = ..., webhook = ..., authorize = ...)` instead. Use `ReplayBuffer.nonReplayable[IO]` for live-only streams where historical replay is not supported (`cursor = None`, `truncated = false`).

---

## 2. Server Setup (`EventSet`, `DynamicEventSet`, `EventsServer`)

Wrap any `ServerHandler[F]` with `EventsServer`. It advertises `io.modelcontextprotocol/events` in `server/discover` capabilities, dispatches all five event RPC methods, enforces per-principal concurrent stream limits, and emits periodic heartbeats on open push streams.

Use `EventSet.of(...)` for a fixed catalog, or `EventSet.dynamic[IO](...)` (`DynamicEventSet`) when event types are registered or removed at runtime. A `DynamicEventSet` advertises `listChanged: true` and bridges catalog mutations onto `subscriptions/listen` when clients subscribe with `SubscriptionFilter(eventsListChanged = Some(true))`:

```scala
val dynamicCatalog: DynamicEventSet[IO] =
  EventSet.dynamic[IO](initial = List(orderEvent)).unsafeRunSync()
// dynamicCatalog: DynamicEventSet[[A >: Nothing <: Any] =>> IO[A]] = ironmcp.events.DynamicEventSet@60fb972

val baseServer: McpServer[IO] = McpServer[IO](
  info = Implementation(name = "orders-service", version = "1.0.0")
)
// baseServer: McpServer[[A >: Nothing <: Any] =>> IO[A]] = ironmcp.server.McpServer@77605b5c

val eventsServer: EventsServer[IO] = EventsServer[IO](
  underlying = baseServer,
  provider = dynamicCatalog,
  config = EventsServer.Config[IO](
    defaultHeartbeatMs = 5000L,
    minHeartbeatMs = 100L,
    maxConcurrentStreamsPerPrincipal = Some(4)
  )
)
// eventsServer: EventsServer[[A >: Nothing <: Any] =>> IO[A]] = ironmcp.events.EventsServer@52b5477a
```

For multi-tenant or authenticated transports (and mandatory for webhook subscriptions), bind the caller's identity per request with `forPrincipal`. The returned view shares the underlying stream concurrency limiter with zero extra allocations:

```scala
val acmeServer: EventsServer[IO] = eventsServer.forPrincipal(Some("acme"))
```

If an authenticated transport also builds a per-request scoped `McpServer`, combine `eventsServer.withUnderlying(scopedMcp).forPrincipal(Some(claims.subject))`.

---

## 3. Consuming Events (`EventsClient`)

`EventsClient` declares `io.modelcontextprotocol/events` in `RequestMeta.clientCapabilities.extensions`, validates `x-mcp-header` annotations on every `EventType` returned by `events/list`, and provides both untyped and typed APIs for polling, push streaming, and webhooks.

### Discovery & Listing

```scala
val discoveryDemo: IO[(Boolean, Boolean, List[String])] = for {
  client   <- EventsClient.inProcess[IO](acmeServer)
  discover <- client.discover
  catalog  <- client.listAllEvents()
} yield (
  client.supportsEvents(discover.capabilities),
  client.supportsListChanged(discover.capabilities),
  catalog.map(et => et.name: String)
)
// discoveryDemo: IO[Tuple3[Boolean, Boolean, List[String]]] = FlatMap(
//   ioe = FlatMap(
//     ioe = Delay(
//       thunk = cats.effect.IO$$$Lambda/0x00000000629aa218@528185a1,
//       event = cats.effect.tracing.TracingEvent$StackTrace
//     ),
//     f = ironmcp.events.EventsClient$$$Lambda/0x0000000062a95798@23d3bd00,
//     event = cats.effect.tracing.TracingEvent$StackTrace
//   ),
//   f = repl.MdocSession$MdocApp$$Lambda/0x0000000062a4e780@46048d72,
//   event = cats.effect.tracing.TracingEvent$StackTrace
// )

val (supportsEvents, supportsListChanged, eventNames) = discoveryDemo.unsafeRunSync()
// supportsEvents: Boolean = true
// supportsListChanged: Boolean = true
// eventNames: List[String] = List("orders.placed")
println(s"events=$supportsEvents, listChanged=$supportsListChanged, catalog=$eventNames")
// events=true, listChanged=true, catalog=List(orders.placed)
```

### Stateless Polling (`poll` / `pollStream`)

Polling starts by bootstrapping a cursor (`cursor = None`), then passes the returned cursor on subsequent requests. `pollStream` / `pollStreamTyped` runs that loop as an `fs2.Stream`, re-polling immediately when `hasMore` is `true`, sleeping at least `minPollFloorMs` otherwise, and invoking `onTruncated` if bounded retention skipped events:

```scala
val acmeFilter = OrderFilter(tenant = "acme", region = "us-east")
// acmeFilter: OrderFilter = OrderFilter(tenant = "acme", region = "us-east")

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
// pollDemo: IO[List[OrderPlaced]] = FlatMap(
//   ioe = FlatMap(
//     ioe = Delay(
//       thunk = cats.effect.IO$$$Lambda/0x00000000629aa218@344d05f1,
//       event = cats.effect.tracing.TracingEvent$StackTrace
//     ),
//     f = ironmcp.events.EventsClient$$$Lambda/0x0000000062a95798@6abf2254,
//     event = cats.effect.tracing.TracingEvent$StackTrace
//   ),
//   f = repl.MdocSession$MdocApp$$Lambda/0x0000000062af4450@54baa9be,
//   event = cats.effect.tracing.TracingEvent$StackTrace
// )

val polledOrders = pollDemo.unsafeRunSync()
// polledOrders: List[OrderPlaced] = List(
//   OrderPlaced(orderId = "ord-100", totalCents = 4200),
//   OrderPlaced(orderId = "ord-101", totalCents = 8900)
// )
println(s"polled: $polledOrders")
// polled: List(OrderPlaced(ord-100,4200), OrderPlaced(ord-101,8900))
```

### Incremental Push Streams (`stream` & `streamResilient`)

`stream` opens an `events/stream` request and routes notifications incrementally by `_meta["io.modelcontextprotocol/subscriptionId"]`. Once `Active` arrives with `heartbeatMs`, the client enforces a `3 * heartbeatMs` liveness watchdog (raising `StreamStalledException` on silence) and emits `notifications/cancelled` when the consumer stops early so stdio servers release immediately.

`streamResilient` wraps `stream` with bounded exponential backoff + jitter (`ReconnectPolicy`), automatically resuming from the latest observed cursor after stalls or transient transport errors while failing fast on non-retryable RPC errors (`NotFound`, `Forbidden`, `InvalidParams`, `Unsupported`, etc.):

```scala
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
// streamDemo: IO[List[OrderPlaced]] = FlatMap(
//   ioe = FlatMap(
//     ioe = Delay(
//       thunk = cats.effect.IO$$$Lambda/0x00000000629aa218@3637d146,
//       event = cats.effect.tracing.TracingEvent$StackTrace
//     ),
//     f = ironmcp.events.EventsClient$$$Lambda/0x0000000062a95798@6a0928fc,
//     event = cats.effect.tracing.TracingEvent$StackTrace
//   ),
//   f = repl.MdocSession$MdocApp$$Lambda/0x0000000062b54c10@79371a6b,
//   event = cats.effect.tracing.TracingEvent$StackTrace
// )

println(s"streamed: ${streamDemo.unsafeRunSync()}")
// streamed: List(OrderPlaced(ord-102,1500))
```

---

## 4. Webhooks, Durability & Security

Webhook delivery spans both modules: `iron-mcp-events` owns signing, durable state, and the delivery engine (`WebhookDispatcher`), while `iron-mcp-events-http` provides SSRF-hardened outbound delivery (`SsrfGuard` + `HttpWebhookTransport`), optional Ed25519 asymmetric signing (`Ed25519WebhookSigner`), and receiver routes (`WebhookReceiverRoutes`).

### Outbound SSRF Guard & Asymmetric Signing

`SsrfGuard` resolves hostnames at delivery/verification time, blocks any resolution containing a non-globally-routable IANA IPv4 or IPv6 address (loopback, RFC 1918, CGNAT, link-local / cloud metadata, documentation, multicast, IPv4-mapped IPv6, etc.), pins the TCP socket to the validated IP while preserving TLS SNI, certificate hostname checks, and the original `Host` header, never follows `3xx` redirects, and sanitizes failures into `WebhookErrorCategory`.

```scala
import ironmcp.events.http.*
import java.net.InetAddress

val publicOk  = SsrfGuard.isGloballyRoutable(InetAddress.getByName("93.184.216.34"))
// publicOk: Boolean = true
val metaOk    = SsrfGuard.isGloballyRoutable(InetAddress.getByName("169.254.169.254"))
// metaOk: Boolean = false
val privateOk = SsrfGuard.isGloballyRoutable(InetAddress.getByName("10.0.0.1"))
// privateOk: Boolean = false
println(s"public=$publicOk, metadata=$metaOk, private=$privateOk")
// public=true, metadata=false, private=false

// Production outbound transport (resolves DNS per delivery, blocks private IPs):
val prodTransport: WebhookTransport[IO] = HttpWebhookTransport.default[IO]
// prodTransport: WebhookTransport[[A >: Nothing <: Any] =>> IO[A]] = ironmcp.events.http.HttpWebhookTransport$$anon$1@4d2ea907

// Optional Ed25519 signer ("v1a,<base64>") + Server Card JWK:
val ed25519Signer = Ed25519WebhookSigner.generate(kid = "orders-2026-01")
// ed25519Signer: Ed25519WebhookSigner = ironmcp.events.http.Ed25519WebhookSigner@5aad240f
println(s"Server Card JWK kty=${ed25519Signer.jwk("kty")}, crv=${ed25519Signer.jwk("crv")}")
// Server Card JWK kty=Some("OKP"), crv=Some("Ed25519")
```

### Durable Webhook Store, Receiver Routes & End-to-End Delivery

On the JVM, `FileWebhookStore.open(dir)` journals subscriptions (including no-expiry subscriptions and secret-rotation grace windows) and per-`(principal, url)` verification records through `iron-mcp-eventlog`. After a restart, call `dispatcher.recover(provider)` to reattach active delivery fibers—subscriptions whose event type disappeared or whose `schemaEpoch` changed are automatically terminated with `WebhookBody.Terminated`.

On the receiving side, `WebhookReceiverRoutes` enforces a `256 KiB` body limit (`413`), verifies Standard Webhooks signatures strictly over raw HTTP body bytes (300 s timestamp window, dual-secret rotation, optional Ed25519 `v1a`), answers `WebhookBody.Verification(challenge)` handshakes against pending unbound secrets, returns `503` (or configurable `425`) when a delivery races ahead of `events/subscribe`, and serves `GET /.well-known/mcp-webhook-receiver.json`:

```scala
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
// webhookDemo: IO[Tuple2[SubscribeEventsResult, WebhookBody]] = Uncancelable(
//   body = cats.effect.IO$$$Lambda/0x0000000062b26418@7841bbaa,
//   event = cats.effect.tracing.TracingEvent$StackTrace
// )

val (subscription, receivedWebhook) = webhookDemo.unsafeRunSync()
// subscription: SubscribeEventsResult = SubscribeEventsResult(
//   id = "sub_bb31ec6ca92b3167",
//   refreshBefore = Some("2026-12-18T14:36:18.927Z"),
//   cursor = Some("3"),
//   truncated = false,
//   deliveryStatus = None,
//   resultType = Complete,
//   _meta = None
// )
// receivedWebhook: WebhookBody = Event(
//   EventOccurrence(
//     eventId = "evt-200",
//     name = "orders.placed",
//     timestamp = "2026-12-18T12:01:00Z",
//     data = object[orderId -> "ord-200",totalCents -> 9900],
//     cursor = Some("4"),
//     _meta = None
//   )
// )
println(s"subscribed id=${subscription.id}, delivered=$receivedWebhook")
// subscribed id=sub_bb31ec6ca92b3167, delivered=Event(EventOccurrence(evt-200,orders.placed,2026-12-18T12:01:00Z,object[orderId -> "ord-200",totalCents -> 9900],Some(4),None))
```

Notice how `WebhookDispatcher` verifies endpoints in five ordered steps before activating a subscription: cached per-`(principal, url)` record, `allowlist`, `outOfBandVerified`, `/.well-known/mcp-webhook-receiver.json`, and finally a synchronous signed `WebhookBody.Verification(challenge)` POST.

---

## 5. Streamable HTTP Header Mirroring (`EventsHttp`)

Over Streamable HTTP (`iron-mcp-http`), the four named event methods (`events/poll`, `events/stream`, `events/subscribe`, `events/unsubscribe` — never `events/list`) mirror `params.name` in the `Mcp-Name` header. Any scalar input argument annotated with `"x-mcp-header": "<Suffix>"` is also mirrored in `Mcp-Param-<Suffix>` (using RFC-style `=?base64?...?=` encoding when needed), and `McpHttp` rejects mismatches with `-32020 HeaderMismatch`.

`EventsHttp` bridges `EventProvider` / `EventType` definitions onto `McpHttp.Config` and `McpHttpClient`:

```scala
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
// httpDemo: IO[PollEventsResult] = FlatMap(
//   ioe = Map(
//     ioe = Delay(
//       thunk = cats.effect.kernel.SyncRef$$Lambda/0x0000000062adf888@70f4f805,
//       event = cats.effect.tracing.TracingEvent$StackTrace
//     ),
//     f = ironmcp.events.http.EventsHttp$$$Lambda/0x0000000062d21630@5319602f,
//     event = cats.effect.tracing.TracingEvent$StackTrace
//   ),
//   f = repl.MdocSession$MdocApp$$Lambda/0x0000000062d1c7b0@123ccc65,
//   event = cats.effect.tracing.TracingEvent$StackTrace
// )

val httpPoll = httpDemo.unsafeRunSync()
// httpPoll: PollEventsResult = PollEventsResult(
//   events = List(),
//   cursor = Some("4"),
//   truncated = false,
//   hasMore = false,
//   nextPollMs = 50L,
//   resultType = Complete,
//   _meta = None
// )
println(s"HTTP poll cursor=${httpPoll.cursor}, nextPollMs=${httpPoll.nextPollMs}")
// HTTP poll cursor=Some(4), nextPollMs=50
```

In production HTTP clients, pass the same `paramHeaders` lookup to `McpHttpClient.ember(endpoint, paramHeaders = paramLookup)`.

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
