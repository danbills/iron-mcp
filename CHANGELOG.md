# Changelog

All notable changes to iron-mcp. Versions follow [Semantic Versioning](https://semver.org); before 1.0, a minor version may break the API, and such changes are listed under **Breaking**. Artifacts are on Maven Central as `io.github.danbills:iron-mcp-*`.

## [Unreleased]

### Fixed

- **`iron-mcp-core`**: Reading a resource that does not exist answers `-32602` (Invalid Params) with the URI in `data`, as revision 2026-07-28 requires (SEP-2164), instead of the `-32002` of earlier revisions. This covers every server that wraps `McpServer` (tasks, events, skills, OpenTelemetry) and Views served by `UiResources`. Providers need no change: they still raise `McpException.resourceNotFound`, and `ResourceProvider.all` still tries the next provider. **If your client compares the code with `ErrorCode.ResourceNotFound`, use `error.isResourceNotFound` instead.**
- **`iron-mcp-eventlog`**: Tolerate crash-truncated multi-byte UTF-8 on the last journal line, truncate torn tails before starting a new segment so a second crash cannot brick recovery, and skip snapshots on release after `JournalFailed`.
- **`iron-mcp-events` / `iron-mcp-events-http`**: Use overflow-safe `BigInt` arithmetic for webhook replay-window timestamp checks (fixing `Long.MinValue` overflow), and block deprecated RFC 4291 IPv4-compatible IPv6 `::/96` in `SsrfGuard`.
- **`iron-mcp-auth`**: Block `::/96` in `ClientMetadataDocument`, catch malformed `%` escapes and cap/length-prefix `jti` in `ClientRegistry`, enforce `maxBodyBytes` before form decoding / reject non-string `typ` / audit missing `sub` / validate single-`@` emails in `IdJagIssuer`, and remove stored refresh tokens in `DownstreamAuth.current` only on terminal errors (`invalid_grant`/`invalid_token`).
- **`iron-mcp-otel`**: Drop high-cardinality attributes (`RequestId`, `SessionId`, raw tool/URI/prompt) from `OtelServer` and `OtelClient` duration histograms, and populate `knownTools` in `OtelStdio`.
- **`iron-mcp-core` / `iron-mcp-skills`**: Add a cursor cycle guard in `McpClient.all`, bump the default client version to `0.15.0`, and raise `McpException.resourceNotFound` for missing `skill://` reads in `McpSkills`.
- **`iron-mcp-auth`**: `ClientMetadataDocument.fetch(clientId)` and `fetch(clientId, config)` connect only to the addresses they checked, with TLS still verified against the hostname. They use their own HTTPS connection, without a proxy. The overloads that take an http4s `Client` are **deprecated**: that client resolves the host a second time.
- **`iron-mcp-auth`**: Replies from authorization servers (JWKS, discovery metadata, tokens, Keycloak discovery) are read up to 1 MiB; a longer one is an error.
- **`iron-mcp-auth`**: One caller can no longer fill the in-memory `ReplayCache`: past half of `maxEntries`, a caller holding 1% of it is refused, and expired entries are dropped without scanning the rest. The default `maxEntries` is 200,000 (from 100,000). A shared cache that implements `firstUse` needs no change, and may override the new `firstUseBy` to apply a quota of its own.
- **`iron-mcp-auth`**: `Introspection` caches accepted and refused tokens apart (`maxCacheEntries` each), drops one answer when full instead of all of them, and asks once for concurrent lookups of the same token.
- **`iron-mcp-auth`**: `DownstreamAuth` keeps at most 8 unfinished sign-ins per user and 10,000 in all, and answers `503` beyond that.
- **`iron-mcp-http` / `iron-mcp-events`**: At most 64 notifications wait per streamed request. A handler that emits faster than its client reads now waits for it; an event stream that falls behind reports a gap, as `ReplayBuffer` already did.
- **`iron-mcp-events`**: A subscriber that does not read no longer blocks `DynamicEventSet` changes. Changes it has not read yet arrive as one `listChanged`.
- **`iron-mcp-otel`**: Duration metrics record a protocol version other than the supported one as `unsupported`, the method of a failed request as `_OTHER` unless the spec or an extension defines it, and its tool as `unknown` when `knownTools` is empty. Spans keep the values as sent.
- **`iron-mcp-apps` / build / `it`**: Honor `TraceArgs(format)` in `TraceApp.tool` while preserving `TraceReport` structured output, harden `TraceApp` inline JS, replace the `project/Mcpb.scala` tool-name regex with a recursive-descent JSON parser, and update the `it/inspector.test.ts` fallback path to `scala-3.10.1`.

### Added

- **`iron-mcp-protocol`**: `JsonRpcError#isResourceNotFound` recognises both codes, so a client also understands servers that still send `-32002`.
- **`iron-mcp-core`**: URL-mode elicitation support in `McpClient` / `InputHandlers` (`elicitUrl`, `ElicitationCapability.url`).
- **`iron-mcp-auth` / `iron-mcp-otel`**: `paramHeadersF` overloads on `McpAuthServer` and `OtelHttp`, plus `OtelHttp.traceRequests` so `OtelAuth.audit` records `mcp.auth.decision` span events on early `401`/`403`/`503` responses.

### Changed

- **Project**: The end-to-end suite runs MCP Inspector 2.20.0 (from 2.13.0) and checks the JSON-RPC code of each server error. Dependabot's update pull requests are switched off.

## [0.15.0] — 2026-12-19

Two new extensions, Events (`iron-mcp-events`, `iron-mcp-events-http`) and Server Cards (`iron-mcp-server-card`); push updates for tasks; dynamic skills and directory reads; DPoP nonces and workload identity; and limits against peers that exhaust memory or never finish.

**Upgrading from 0.14.0:**

- Interactions in flight restart: `RequestStateCodec.hmac` refuses states sealed by earlier versions, and new ones expire after 15 minutes unless you set `ttl`. On an authenticated server, bind them per request with `boundTo(principal)`.
- Code that reads `taskId` or `status` from a `tasks/cancel` or `tasks/update` result must call `tasks/get` instead, and task timestamps are no longer optional.
- Stdio servers now refuse a line over 4 MiB and a 65th concurrent request, and `McpHttpClient` refuses a reply over 4 MiB. Raise the limits if you rely on more.
- `McpClientError` has a new case, `TooLarge`: an exhaustive match on it gets a compiler warning.

### Breaking

- **`iron-mcp-core`**: `RequestStateCodec.hmac` seals `requestState` in a new `v2` format with an expiry (`ttl`, default 15 minutes) and refuses `v1` tokens, so an interaction in flight when you upgrade starts over. It returns `RequestStateCodec.Hmac`, whose `boundTo(principal)` binds sealed states to the authenticated caller: a state sealed for one principal no longer opens for another. Before this, a sealed state could be replayed with the same tool and arguments indefinitely and by any caller.
- **`iron-mcp-tasks`**: Aligned wire results with the `ext-tasks` `2026-07-28` schema (`schema/2026-07-28/schema.ts`):
  - `CancelTaskResult` and `UpdateTaskResult` are now empty acknowledgements `(resultType: ResultType = ResultType.Complete, _meta: Option[ResultMeta] = None)` (`{"resultType": "complete"}`), removing `taskId` and `status`.
  - `CreateTaskResult` and `GetTaskResult` now require `createdAt: Iso8601Timestamp` and `lastUpdatedAt: Iso8601Timestamp` (instead of `Option`), emit explicit `"ttlMs": null` when unlimited (`ttlMs = None`), and include optional `statusMessage` / `_meta`; `GetTaskResult` now encodes `"resultType": "complete"` and rejects non-`complete` on decode.

### Added

- **`iron-mcp-core`**: Limits on the stdio transport, against a peer that exhausts memory. `Stdio.serve`, `Stdio.pipe` and `Stdio.run` take `Stdio.Limits` (`maxLineBytes` 4 MiB, enforced while reading instead of fs2's unbounded `text.lines`, answered with `-32600`; `maxConcurrentRequests` 64, beyond which a request is refused with `-32025`; `maxQueuedMessages` 1024, a bounded output channel that backpressures stdin). A request whose id is already in flight is refused with `-32600` (against a null id, so the client does not take it as the first one's reply) instead of orphaning the first. `Line.split` drops a leading byte-order mark, as `text.utf8.decode` did. `StdioClient.spawn` takes `StdioClient.Limits` (`maxLineBytes`, closing the connection with `StdioClient.LineTooLong`; `maxQueuedLines`, a bounded stdin queue; sending to a child that has stopped reading fails at once with `StdioClient.Backlogged` instead of blocking). `OtelStdio` passes `limits` through.
- **`iron-mcp-http`**: `McpHttpClient` bounds what a server can make it buffer, as `McpHttp` already bounds requests. A JSON reply body over `maxBodyBytes` (refused up front on a `Content-Length` over the cap), or one SSE event over `maxEventBytes`, fails the call with the new `McpClientError.TooLarge` without reading the rest; error bodies are truncated at `maxBodyBytes`. Both default to the new `McpHttp.DefaultMaxBodyBytes` (4 MiB, the server's request cap) and are parameters of `transport` and `ember`. `EventsClient.isRetryable` treats `TooLarge` as permanent.
- **`iron-mcp-core`**: `HandlerTimeouts` and `ServerHandler#withTimeouts` (needs `Temporal`): a per-request deadline around any `ServerHandler`, chosen by tool name, then method, then a default. `default` skips long-lived streams (`HandlerTimeouts.LongLived`: `subscriptions/listen`, `events/stream`). A request that runs out of time is answered at once and cancelled without waiting for it (`timeoutAndForget`), so an uncancelable handler cannot hold the reply; `tools/call` answers with an `isError` result the model can read, any other method with `-32603` and `data.timeoutMs`.
- **Project**: `SECURITY.md` (private reporting through GitHub Security Advisories), and GitHub Actions workflows for CI and dependency scanning. The workflows are in the repository but switched off for now; releases are tested locally with the same commands.
- **Tests**: ScalaCheck property suites (`munit-scalacheck`): `JsonRpcPropertySuite` (round trips, totality over hostile envelopes, shape invariants of what the decoder accepts), `WirePropertySuite` (fuzzed and nearly-valid input to `Wire.decode` on JVM and Native, nesting depth), and `SchemaPropertySuite` (derived JSON Schema agrees with the Iron constraint, value by value). Two known gaps are recorded as expected failures: `MaxLength` counts UTF-16 units where JSON Schema counts code points, and an unanchored `Match` is a full match in Iron but a search in JSON Schema.
- **`iron-mcp-server-card`** (JVM-only): MCP Server Cards (`io.modelcontextprotocol/server-card`, SEP-2127 / `ext-server-card` v1 + PR #55).
  - Reflection-free wire models and Iron refinements matching upstream `schema.json` (`ServerCard` with required `$schema`, `ServerName`, `ServerVersion`, `ServerDescription`, `ServerTitle`, `Repository`, `Remote`, `RemoteType`, `RemoteUrl`, `Input`, `KeyValueInput`, `ExtensionKey`, `Remote.extensionsInfo`, `Remote.resolveUrl`), typed `JwkSet` / `EventsWebhookInfo` / `EventsExtensionInfo` (for `Ed25519WebhookSigner.toJwk` and `egressIpRanges`), plus `AirUrn` and `AiCatalog` / `AiCatalogEntry` (`url` xor `data`).
  - `ServerCardBuilder` (`fromImplementation`, `fromServer`, `fromServerRemotes`, `fromDiscover`, `fromHandler`, and `checkConsistency` against runtime `DiscoverResult`).
  - `ServerCardRoutes` (`GET`/`HEAD` `<mcpPath>/server-card` via `Config.forMcpPath`, `application/mcp-server-card+json` negotiation, deterministic SHA-256 `ETag` + `If-None-Match` `304`, `Cache-Control`, CORS, `dynamicRoutes` for key rotation, and `aiCatalogRoutes` at `/.well-known/ai-catalog.json`).
  - `ServerCardClient` (`fetch`, `fetchFromEndpoint`, `fetchCatalog` with HTTPS-by-default, no redirects, bounded body reads, `If-None-Match` revalidation, plus `isSameOriginHttps` and `trustedExtensionsInfo`).
- **`iron-mcp-apps` and `iron-mcp-apps-view`**: Adopted `ext-apps` v2.2.0 (PRs #844, #845, #847):
  - View state persistence: `ViewStateCapability`, `HostCapabilities.viewState`, 3-state `HostContext.viewState: Option[Option[JsonObject]]` (distinguishing omitted vs explicit `null` vs object), `SetViewStateParams`, and `McpAppView.setViewState` with sequence-ordered updates.
  - Tool entrypoints: `UiEntrypoint` (`Global`, `Thread`, `Custom`), `UiToolMeta.entrypoints`, and `McpTool.withEntrypoints`.
  - Resource-level display modes: `DisplayMode` (`inline`, `fullscreen`, `pip`) and `UiResourceMeta.availableDisplayModes` / `preferredDisplayMode` (deprecating `AppCapabilities.availableDisplayModes` with wire compatibility preserved).
- **`iron-mcp-events`** (cross-built JVM + Scala Native): MCP Events extension (`io.modelcontextprotocol/events`, Beta / SEP-3415).
  - Typed `McpEvent` definitions with compile-time derived Iron/JSON Schemas for `inputSchema` and `payloadSchema`, `x-mcp-header` annotations, `EventSet`, `DynamicEventSet` with `notifications/events/list_changed`, and `EventProvider.filter` (re-paginated catalog filtering that hides unauthorized event names from cursors while preserving `listChanged`).
  - `ReplayBuffer` (`inMemory` bounded cursor replay + live fan-out with slow-consumer gap detection; `nonReplayable` live-only), `EventsServer` (capability advertisement, `events/list`, `events/poll`, `events/stream`, `events/subscribe`, `events/unsubscribe`, `forPrincipal` / `withProvider` / `withUnderlying` per-request views sharing the stream limiter, concurrent stream quotas, and heartbeats), and `EventsClient` (`listEvents`/`listAllEvents` with `x-mcp-header` validation, `poll`/`pollStream`, `stream`/`streamResilient` with a `3 * heartbeatMs` stall watchdog and jittered exponential backoff, `subscribe`/`unsubscribe`, and typed helpers).
  - Outbound webhook engine: `WebhookSigning` (cross-platform Standard Webhooks HMAC-SHA256 `v1` signing/verification with dual-secret rotation), event-sourced `WebhookStore` built on `iron-mcp-eventlog` (`FileWebhookStore` on the JVM), and `WebhookDispatcher` (5-step endpoint verification, canonical `SubscriptionKey`, 3-state `TtlSpec`, per-principal quotas, bounded retries, safe out-of-order watermark tracking, rolling failure-window suspension, control envelopes, expiry sweeping, and `recover`).
- **`iron-mcp-events-http`** (JVM-only): Streamable HTTP and webhook transport support for `iron-mcp-events`.
  - `SsrfGuard` and `HttpWebhookTransport` (delivery-time DNS resolution, IANA non-globally-routable IPv4/IPv6 filtering, IP pinning with original `Host` and TLS SNI/hostname verification, redirect refusal, categorized error sanitization, plus offline `fromClient`/`fromHttpApp` adapters).
  - `Ed25519WebhookSigner` (JDK Ed25519 `v1a` signatures and RFC 8037 OKP JWK export/import for Server Cards).
  - `WebhookReceiverRoutes` and `SecretLookup` (256 KiB body limit, raw-byte signature verification, synchronous challenge echo, `503`/`425` subscribe/delivery race handling, and `/.well-known/mcp-webhook-receiver.json`).
  - `EventsHttp` bridging `EventType` / `EventProvider` `x-mcp-header` annotations to `McpHttp.Config.paramHeaders` and `McpHttpClient`, plus `EventsHttp.paramHeadersF`, `liveParamHeaders`, and `withLiveEventParamHeaders` for live `DynamicEventSet` header tracking.
- **`iron-mcp-tasks`**:
  - Implemented `ext-tasks` `2026-07-28` push subscriptions: `TaskMethod`, `TaskStatusNotificationParams` (`notifications/tasks` with `_meta["io.modelcontextprotocol/subscriptionId"]` and explicit `"ttlMs": null`), `TaskStore.subscribeTransitions` (in-memory and journaled), and `TaskServer` handling of `subscriptions/listen` (`taskIds`) with `-32021` capability checks, owner authorization, `notifications/subscriptions/acknowledged`, and race-free streaming.
  - Preserved unknown top-level extension fields (`extensions: Map[String, Json]`) on `CreateTaskResult`, `GetTaskResult`, and `TaskStatusNotificationParams` via compile-time Mirror `openTaskWireCodec` (`ext-tasks` PR #32).
  - Added `TaskServer.forOwner` / `TaskServer.withUnderlying` lightweight per-request views and `TasksClient.fromClient` / `withExtensions` / `capabilities` for multi-extension client composition.
- **`iron-mcp-skills`**:
  - Implemented `ext-skills` v0.1.0 `resources/directory/read` (`ReadResourceDirectoryParams`, `ReadResourceDirectoryResult`, `SkillsCapabilities`, `SkillOp.ReadDirectory`, `McpSkills.directoryMimeType`, static directory indexing in `SkillCatalog.load`, path-traversal guards returning `-32602`, and `SkillsClient.readResourceDirectory` / `directoryReadSupported`).
  - Added `DynamicSkill[F]` (`resources: "dynamic"`) with on-demand `readFile` / `readDirectory` hooks and `SkillCatalog.empty` / `dynamic` / `dynamicForCaller` / `interpreterWith` / `forCallerWith`.
- **`iron-mcp-auth`**:
  - Added stateless AEAD `DpopNonce` (AES-256-GCM, optional JWK thumbprint binding, configurable `maxAge`/`clockSkew`/`emitOnSuccess`), `AuthError.UseDpopNonce`, `Dpop.Settings.nonce`, and `McpAuthServer.Config.withDpopNonce` emitting `401` `use_dpop_nonce` + `DPoP-Nonce` headers (`ext-auth` `dpop.mdx`).
  - Added deterministic dual-challenge `Bearer` + `DPoP` `WWW-Authenticate` headers in `AuthChallenge` and `McpAuthServer` across `401` and `403` (`insufficient_scope`) responses, with asymmetric-only `dpopAlgs` filtering and `DPoP`-scoped error parameters.
  - Added `WorkloadIdentity` (Workload Identity Federation / WAG client, `ext-auth` `workload-identity-federation.mdx`, `grant_type=urn:ietf:params:oauth:grant-type:jwt-bearer`, `typ: oauth-wag+jwt`, optional DPoP + `use_dpop_nonce` retry, unauthenticated POST via `OAuthEndpoint.postUnauthenticated`) and `AuthorizationServerMetadata.supportsWorkloadIdentity`.
  - Updated `ClientMetadataDocument` to CIMD `draft-ietf-oauth-client-id-metadata-document-03` (MCP PR #3521): added `token_endpoint_auth_methods_supported` (defaulting to `["none"]`) alongside backwards-compatible singular `token_endpoint_auth_method`, `effectiveAuthMethods` / `selectAuthMethod`, rejection of `client_secret` / `client_secret_expires_at` / shared-secret methods / private JWKs / `jwks`+`jwks_uri` co-presence, stricter `draft-03` §3 `client_id` validation, `WireCodec` migration preserving nested nulls, and SSRF-/redirect-hardened `ClientMetadataDocument.fetch` (RFC 6890 filtering, no redirects, 5 KiB default cap, exact `client_id` match).
  - `Target.Event(name, webhookMutation)` and `AuthPolicy.event` / `withEvent` / `allowsEvent` / `method` helpers for per-event authorization, enforcing SEP-3415 mandatory authentication on `events/subscribe` and `events/unsubscribe` (never resolving to `Access.Public`).
  - `TokenClaims.principal: Option[String]` (`"$iss $sub"`, falling back to `clientId`) for collision-free cross-issuer principal binding in `EventsServer.forPrincipal`.
- **`iron-mcp-otel`**:
  - Generalized `OtelServer`, `OtelStdio`, and `OtelHttp` from `McpServer[F]` to any `ServerHandler[F]` (enabling composition with `TaskServer`, `EventsServer`, and `SkillsServer`) and added `McpSemantics.extractTarget` across `events/*`, `tasks/*`, and `skills/get`.
- **`iron-mcp-protocol`, `iron-mcp-core`, and `iron-mcp-http`**:
  - Restored optional `_meta: Option[MetaObject] = None` on `CreateMessageParams`, `ElicitFormParams`, `ElicitUrlParams`, `ElicitResult`, and `ListRootsResult` (MCP `draft` PR #3469).
  - SEP-3415 error codes (`NotFound -32023`, `Forbidden -32024`, `ResourceExhausted -32025`, `Unsupported -32026`, `CallbackEndpointError -32027`) and `eventsListChanged` / `taskIds` on `SubscriptionFilter`.
  - Multi-extension client capability composition on `McpClient` (`extensions: Map[String, JsonObject]`, `capabilities`, `withExtensions`).
  - Concurrent per-request fiber execution and `notifications/cancelled` cancellation in `Stdio.pipe`.
  - `Mcp-Name` mirroring for named event methods (`events/poll`, `events/stream`, `events/subscribe`, `events/unsubscribe`), `Mcp-Param-*` header extraction/validation (`McpHeaders`, `McpHttp.Config.paramHeaders`, effectful `paramHeadersF` overloads on `McpHttp.routes` / `routesFor`, `McpHttpClient`), `onNotification` / `timeout` / `idleConnectionTime` on `McpHttpClient.ember`, and hardened SSE streaming lifecycle in `McpHttp`.

### Fixed

- **`iron-mcp-protocol`**: A request id or progress token that is a string of digits (`"id": "9"`) stays a string. The decoders tried `Long` first, and circe's `Decoder[Long]` also reads numeric strings, so the response went back with `"id": 9`, which a client matching ids strictly never pairs with its request. Found by the new `JsonRpcPropertySuite`.
- **`iron-mcp-auth`**: Scoped `AuthPolicy.publicListing` strictly to read-only discovery and listing methods (`AuthPolicy.ListingMethods`), keeping non-listing methods (`tasks/*`, `subscriptions/listen`, `skills/get`, `ping`, unknown methods) fail-closed behind `Access.SignedIn`; refused named-target methods (`Target.NamedMethods`) when `Mcp-Name` is missing or empty.
- **`iron-mcp-otel`**: Delegated `OtelHttp.routes` / `routesFor` directly to `McpHttp.routesFor` instead of duplicating HTTP parsing/framing, keeping CORS, `415` `Content-Type` enforcement, duplicate `Origin`/`Host` rejection, `MCP-Protocol-Version` response headers, `Mcp-Name`/`Mcp-Param-*` validation, SSE streaming, and notification delivery in lockstep with `McpHttp`.
- **`iron-mcp-tasks`**: Validated `CallToolParams._meta` and protocol version (`McpServer.checkVersion`) synchronously before spawning background tasks for both `taskTools` and `inputTools`; enforced TTL expiration in `TaskStore.cancel` and `TaskStore.update` (matching `get`) and switched `TaskState`/`TaskEvent` codecs to `WireCodec` to preserve nested `Json.Null`.
- **`iron-mcp-http`**: Exposed and forwarded `onNotification` on `McpHttpClient.ember` (previously discarded SSE notifications such as `notifications/progress` and `events/stream` pushes).
- **`iron-mcp-skills`**: Added missing Maven Central POM `description` in `build.sbt`.
- **`iron-mcp-apps-view`**: Matched `ErrorCode.Forbidden` (`-32024`) directly by error code in `ViewAuth.classify`.
- **`apps-probe`**: Overrode `handleEmitting` and `handleEmittingRecovering` on `Logged` so emitted notifications are forwarded.
- **Cross-module `WireCodec` cleanup**: Replaced remaining legacy `.filter(!_._2.isNull)` / `ConfiguredCodec` helpers across `iron-mcp-auth`, `iron-mcp-skills`, `iron-mcp-apps`, and `iron-mcp-apps-view` with `ironmcp.protocol.WireCodec`, preserving intentional nested `Json.Null` values.

## [0.14.0] — 2026-12-10

### Breaking

- Protocol and Apps model fields use stricter Iron refinements for numbers, Base64, JSON objects, elicitation schemas, UI URIs, and host capabilities. Consumers constructing these values from runtime data must refine and handle validation failures. Task timestamps use `Iso8601Timestamp`.
- JSON-RPC rejects requests with an explicit null ID and responses containing both a result and an error. HTTP validates POST content types and MCP headers, including on notifications.

### Fixed

- Wire codecs fill in defaults, omit absent optional fields, and preserve explicit nulls within payloads.
- Tool names accept dots (SEP-986), and schema derivation includes item limits for constrained collections.
- Task routes validate request metadata and protocol versions, expired tasks are hidden on lookup, and the polling client handles result types, polling intervals, and request IDs correctly.
- Missing client capabilities return JSON-RPC error `-32021`. OAuth and DPoP validation, protected-resource metadata, and Apps metadata handling better match their specifications.

## [0.13.0] — 2026-12-05

### Added

- **`iron-mcp-skills`** publishes static Agent Skills on JVM and Scala Native via SEP-2640. It provides a typed catalog algebra, paginated discovery, manifest lookup, and file reads with SHA-256 manifests.

## [0.12.0] — 2026-11-22

### Added
- **`iron-mcp-eventlog`**, a new cross-built module with nothing MCP in it (cats-effect and circe only): the engine under 0.11.0's durable tasks, for any event type `E` and state type `S`.
  - `Evolve[S, E]`: the state's start and how one event changes it.
  - `EventLog.inMemory` and `EventLog.journaled`: decisions taken one at a time against the state; `journaled` is the LMAX-style single writer with group commit, and stops taking changes if its journal fails (`JournalFailed`).
  - `EventJournal` and, on the JVM, `FileEventJournal`: JSON-lines segments and snapshots, owner-only, as `FileTaskJournal` writes them. It takes a circe `Encoder` and `Decoder` for the events and the state.
- **`TraceRecorder`** (`iron-mcp-core`): records a server's JSON-RPC requests as spans.
  - `TraceRecorder.inMemory(serviceName, serviceVersion, maxSpans = 500)` keeps the latest spans; `record` adds one of your own.
  - `wrap(handler)` times every request, names its span by method and target (the tool, resource or prompt), continues a W3C `traceparent` from the request's `_meta`, and, unless `attachMeta = false`, adds `_meta.tracing` (`traceId`, `spanId`, `durationMs`, `server`) to each successful response.
  - `snapshot` and `render(TraceFormat)` give the trace as plain JSON, Perfetto (Chrome trace events) or OTLP JSON; `resources` serves all three as `trace://server/*.json`.
- **`TraceApp`** (`iron-mcp-apps`): an MCP App View (`ui://iron-mcp/trace.html`) over a `TraceRecorder`, with a waterfall timeline, latencies per operation (count, errors, average, p95, max) and exports. `TraceApp.tool(recorder)` is its tool (`server_trace` by default) and `TraceApp.resource` its View.

### Changed
- **`iron-mcp-tasks`** is built on `iron-mcp-eventlog`. `TaskJournal[F]` is now `EventJournal[F, TaskEvent, TaskState]`, `TaskJournalFailed` is `JournalFailed`, and `FileTaskJournal.open` is `FileEventJournal.open` at those types. Source-compatible, and the files on disk are unchanged: a 0.11.0 journal opens as it was. Error messages now say "journal" rather than "task journal": "the journal failed, so the log takes no more changes" and "journal <file> is unreadable".

## [0.11.0] — 2026-11-19

### Breaking
- **`iron-mcp-tasks`**: `TaskStore` is event-sourced. Every change is a `TaskEvent` applied to an immutable `TaskState`. The trait gains `attach`, `setRetention`, `checkpoint`, `recordCheckpoint` and `unfinished`, and `create` takes the `call` to keep. `TaskContext` gains `step` and `retain`. `TaskTool` has a third field, `resumable`; `TaskTool(mcpTool, run)` still builds one that is not resumable.

### Added
- **`TaskStore.journaled`** and **`FileTaskJournal`** (JVM): tasks that outlive the process, in the manner of the LMAX architecture.
  - The state lives in memory, and one fiber applies changes in order.
  - Each batch's events are written to JSON-lines segments with one sync before anyone is answered.
  - Snapshots are taken every `snapshotEvery` events and on shutdown; opening replays from the latest one.
  - A last line cut short by a crash is dropped, and any other damage fails the open.
  - The files are owner-only.
  - If the journal fails, the store stops taking changes (`TaskJournalFailed`).
  - Retention is required: `journaled` takes a `defaultTtlMs` with no default, and no task is kept forever.
- **`TaskServer.recover`**: after a restart, a resumable `TaskTool`'s task runs again with the call that started it, and the steps it finished (`TaskContext.step`) return their recorded results. Any other unfinished task fails, saying the server restarted.
- **`TaskContext.step(key)(fa)`** runs one whole step once and records its result.
- **`TaskContext.retain(ttl)`** sets how long the task is kept once it finishes (`ttlMs`). It must be positive.
- Answers that a `tasks/update` brings while nothing waits for them are kept until the task asks the same question again. Before, they were dropped.

## [0.10.0] — 2026-11-19

### Breaking
- **`iron-mcp-tasks`**: `GetTaskResult.inputRequest: Option[Json]` is now `inputRequests: Option[Map[String, Json]]`, keyed as the answers come back in `tasks/update`, as the Tasks extension has it. `TaskStore.requireInput` takes that map, and `TaskStore` gains `awaitInput` and `setStatusMessage`. `TaskServer` takes one more constructor argument (`inputTools`).

### Added
- **`TaskTool`** and **`TaskContext`** (`iron-mcp-tasks`): a tool running as a task asks its caller mid-flight (`task.ask`), the task goes `input_required` with the requests in its snapshot, and the client's `tasks/update` resumes it where it stopped, with nothing redone. `task.status` sets the snapshot's `statusMessage`. Give the tools to `TaskServer(inputTools = ...)`; for a client without the extension, asking is a tool error.
- **`TasksClient`** answers a task's `input_required` with its `InputHandlers` (new `handlers` argument) while polling, and declares their capabilities beside the extension.

### Fixed
- **`TaskStore.update`** dropped the `inputResponses` it was given; they now reach the task waiting on them.
- **`TaskServer`** added `io.modelcontextprotocol/tasks` to `server/discover` only when the server already declared an `extensions` object; a server with none never advertised the extension.
- The `tasks` test suites did not compile since 0.9.0 (an Iron literal check on `Method.Discover.wire`), so they had not run.
- `scripts/it.sh` failed on sbt 2.1 and Scala 3.10.1: it read the fixture's classpath with `export`, which sbt 2.1 no longer prints, and looked for the native fixture under `scala-3.9.0`. It reads `show` and takes the Scala version from `build.sbt`.

## [0.9.0] — 2026-11-18

### Added
- **`apps-probe`**: MCP Apps probe server with `hello` and `apps_probe` checklist Views (HTTP with CORS and stdio, plus `LegacyStdio` for 2025 clients).
- Build updated to **sbt 2.1.0**, **Scala 3.10.1**, and `sbt-pgp` 2.4.0.
- Expanded unit test coverage across `protocol`, `http`, `otel`, `tasks`, `apps`, `auth`, `otel-auth`, `weather`, and `nasa`.

### Fixed
- **`TaskServer`** (`iron-mcp-tasks`): register the task in `TaskStore` before starting the background fiber (with a `Deferred` cancel gate), eliminating a race where a fast tool could complete before the task entry existed.

## [0.8.1] — 2026-11-11

### Fixed
- An error reply to a message the server could not read (a parse error, an invalid request) had no `id` at all: `Wire.encode` drops null fields, and took the `"id": null` that JSON-RPC 2.0 requires with them. Every transport now sends `"id": null` there.
- On Scala Native, a `StdioClient` whose server process had exited was killed by SIGPIPE on its next write. It now ignores SIGPIPE, as the JVM does, and the call fails with `McpClientError.Closed`.

## [0.8.0] — 2026-11-07

Exceptions a server turns into `-32603 internal error` are no longer lost: they go to a hook, and to the OpenTelemetry span.

### Breaking
- New parameters change the binary signatures of `McpServer`, `TaskServer`, `TaskServer.apply`, `McpHttp.serve` and `McpHttpClient.ember`. Source stays compatible: each new parameter has a default.

### Added
- **`OnUnhandled`** (core): `McpServer(onUnhandled = ...)` and `TaskServer(onUnhandled = ...)` receive the message and the exception whenever a handler throws something other than an `McpException`. The client still gets `-32603` with no detail; a failing hook does not lose the reply.
- **`UnhandledLog(logger)`** (http): an `OnUnhandled` that logs to a log4cats `Logger`: method, request id and stack trace, never the params.
- `logger` on `McpHttp.serve` and `McpHttpClient.ember`: Ember's own log goes to a log4cats `Logger` you pass, or nowhere (the default). `iron-mcp-http` now declares `log4cats-core` directly; http4s already brought it in.

### Fixed
- `OtelServer` never recorded exceptions on the path the transports use: it called the server's recovering handler, which had already turned the exception into a reply. The exception is now on the span (`recordException`, error status) before it becomes `-32603`.
- A background task that threw stored the exception's message as its error, where `tasks/get` showed it to the client. It now fails with `-32603 internal error`, and the exception goes to `onUnhandled`.
- Test runs no longer print SLF4J's "Failed to load class StaticLoggerBinder" warning (`slf4j-nop` in test scope only; published POMs leave the logging backend to the application).

## [0.7.0] — 2026-11-07

Both `ext-auth` extensions (OAuth Client Credentials, Enterprise-Managed Authorization) run end to end against a live Keycloak 26.7.

### Added
- **`IdJagIssuer`** (auth): the enterprise IdP's half of Enterprise-Managed Authorization. RFC 8693 token exchange from an SSO ID token to an ID-JAG, decided by deny-by-default `Policy.rules`: by subject, group, verified email domain or predicate; scope caps; `acr` and `maxAuthAge` requirements answered with `insufficient_user_authentication` (RFC 9470). Every policy refusal reads the same. It serves its JWKS and RFC 8414 metadata, and audits every decision without the token.
- **`ClientRegistry` / `ClientCredential`** (auth): client authentication for token endpoints written in Scala. Secrets are kept as SHA-256, compared in constant time, and refused under 32 characters; `private_key_jwt` assertions are checked against a replay cache; one authentication method per request.
- **`EnterpriseAuth.checkIdJag`**: the client checks an ID-JAG's type, issuer, audience, resource and expiry before handing it on (IdP mix-up defence). Also `samlToRefreshToken` for SAML sign-in, and `Config.discovered` to build the config from the MCP server's metadata.
- **`Pem`**: PKCS #8 and SubjectPublicKeyInfo keys from PEM text or files.
- `backdate` on `IdJagIssuer.Config` and `ClientAuth.PrivateKeyJwt` (5 s by default): Keycloak refuses any `iat` in its future, whatever clock skew it is configured with.
- Keycloak as code: an RFC 8707 resource client in the `iron-mcp` realm (with `--features=resource-indicators`, `aud` narrows to exactly the MCP URL), and `scripts/keycloak-enterprise.sh` (corp SSO realm, ID-JAG trust pinned to ES256, machine JWKS).
- `KeycloakEnterpriseSuite` (live, opt-in through `IRON_MCP_KC_*`) and `IdJagIssuerSuite`.

### Fixed
- `AccessTokenProfile.keycloak` refused DPoP-bound Keycloak tokens, whose payload `typ` is `DPoP`. It now accepts them when they carry `cnf.jkt`.

## [0.6.0] — 2026-11-06

### Breaking
- **Secure-by-default resource server.** `TokenValidator.Config` takes an issuer and an audience, with no `Option`. Tokens without `exp` are refused. The token-type profile refuses ID and refresh tokens. Algorithms come from an allowlist. `AuthPolicy` denies any tool, resource or prompt it does not list.

### Added
- DPoP (RFC 9449) on both sides: `Dpop` proofs, `DpopPolicy`, `ReplayCache`, client middleware, DPoP-bound tokens.
- The `ext-auth` extensions on the client side: `ClientCredentials` and `EnterpriseAuth` (ID-JAG), `ClientMetadataDocument`.
- A hardened `OAuthClient`: RFC 9207 `iss` check, https only. Also `StepUpClient` with `allowedScopes` and renewal.
- `SessionTools` (`whoami`, `unlock_*`, `sign_out`), the View auth kit (`ViewAuth`), and `DownstreamAuth` + `TokenVault` for third-party tokens through URL elicitation, never passing the MCP token through.
- `AuthPolicy.views()` opens `ui://` Views to hosts before sign-in.

## [0.5.0] — 2026-11-06

### Breaking
- `McpTool.invoke` takes the whole `CallToolParams` and may return `InputRequiredResult`, for `McpTool.interactive` tools that ask the client for input (MRTR elicitation). `requestState` is sealed with HMAC-SHA256 and needs a `RequestStateCodec` in scope.

### Added
- Transports and clients: Streamable HTTP transport (`iron-mcp-http`) and client, `McpClient`, opt-in CORS for host pages.
- MCP Apps: `iron-mcp-apps` (`withUi`, `UiResources`, `UiPermissions`, `UiHtml.inlineStyle`) and `iron-mcp-apps-view` for Views in Scala.js (View tools, `resources/list`, sampling, cancellation, `AutoResize`).
- Tasks extension (SEP-2663): `TaskServer`, `TasksClient` polling, cooperative cancellation.
- OpenTelemetry instrumentation (`iron-mcp-otel`) following the MCP GenAI semantic conventions.
- Auth: OAuth 2.1 resource server, the step-up Scope-Union Rule, Keycloak integration, client OAuth flow with discovery, PKCE and refresh, and hiding tools the token cannot call.
- Progress from running tools over stdio and SSE; sampling and roots in multi-round-trip tools; URL-mode elicitation (`Elicit.url`); `ResourceProvider.all`; a `Format["..."]` schema annotation; the Native demo as an MCP Bundle (`.mcpb`).

### Fixed
- An unknown tool is answered with `-32602`, not an `isError` result.
- A failing provider gets an error response instead of ending the stream.
- Task IDs come from `SecureRandom`.
- Tool properties keep their declared order; derived schema keywords escape control characters.

## [0.4.0] — 2026-11-04

### Added
- Schemas for sum types, opaque `RefinedType`s, and OpenAI strict mode.

## [0.3.0] — 2026-10-08

### Breaking
- `McpTool.apply` no longer takes `outputSchema`: the output schema is derived from the handler's result type.

### Added
- Output schemas and `structuredContent` from the result type; `ConfiguredJsonSchemaOf` for circe `Configuration` naming.

## [0.2.0] — 2026-10-03

### Breaking
- Core no longer hard-wires `IO`: `McpServer[F]`, the providers, `McpTool[F]` and `ToolSet[F]` ask for the weakest typeclass they use, and `McpTool[A](...)` goes through a `Builder` so `F` is inferred from the handler. A failing handler becomes an `isError` result.

### Added
- Example servers over weather.gov and NASA APOD.

## [0.1.0] — 2026-08-19

First release: the MCP 2026-07-28 protocol on a cross-platform Scala 3 core (JVM and Scala Native), with JSON Schema derived at compile time from Iron constraints, and the stdio transport.

[Unreleased]: https://github.com/danbills/iron-mcp/compare/v0.14.0...HEAD
[0.14.0]: https://github.com/danbills/iron-mcp/compare/v0.13.0...v0.14.0
[0.13.0]: https://github.com/danbills/iron-mcp/compare/v0.12.0...v0.13.0
[0.12.0]: https://github.com/danbills/iron-mcp/compare/v0.11.0...v0.12.0
[0.11.0]: https://github.com/danbills/iron-mcp/compare/v0.10.0...v0.11.0
[0.10.0]: https://github.com/danbills/iron-mcp/compare/v0.9.0...v0.10.0
[0.9.0]: https://github.com/danbills/iron-mcp/compare/v0.8.1...v0.9.0
[0.8.1]: https://github.com/danbills/iron-mcp/compare/v0.8.0...v0.8.1
[0.8.0]: https://github.com/danbills/iron-mcp/compare/v0.7.0...v0.8.0
[0.7.0]: https://github.com/danbills/iron-mcp/compare/v0.6.0...v0.7.0
[0.6.0]: https://github.com/danbills/iron-mcp/compare/v0.5.0...v0.6.0
[0.5.0]: https://github.com/danbills/iron-mcp/compare/v0.4.0...v0.5.0
[0.4.0]: https://github.com/danbills/iron-mcp/compare/v0.3.0...v0.4.0
[0.3.0]: https://github.com/danbills/iron-mcp/compare/v0.2.0...v0.3.0
[0.2.0]: https://github.com/danbills/iron-mcp/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/danbills/iron-mcp/releases/tag/v0.1.0
