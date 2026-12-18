# Repository Guidelines

## Project Structure & Module Organization

iron-mcp is an MCP server for Scala 3 (protocol revision 2026-07-28), cross-built to the JVM and Scala Native with no reflection. The wire types also build for Scala.js, for MCP Apps Views.

- `modules/protocol/src/main/` — `iron-mcp-protocol`, cross-built (`protocolJVM` / `protocolNative` / `protocolJS`), circe and Iron only; also `ToolOutput`, shared by server tools and View tools (core re-exports it as `ironmcp.server.ToolOutput`)
  - `protocol/` — spec types: `JsonRpc.scala` (including SEP-3415 error codes `-32023`..`-32027`), `Meta.scala`, one file per capability (`Subscriptions.scala` includes `eventsListChanged` and `taskIds`), `Refined.scala` (Iron aliases from the spec), `WireCodec.scala` (shallow `None`-omitting Circe derivation)
  - `schema/` — compile-time macro deriving JSON Schema from Iron types (`SchemaSuite`, `SumSchemaSuite` run on all three platforms)
- `modules/core/src/main/` — library source (`coreJVM` / `coreNative`), depends on `protocol`
  - `server/` — `Providers.scala`, `McpServer.scala` (stateless dispatch), `McpTool.scala` (typed tools, `ToolSet`; `McpTool.reporting` for progress), `Emit.scala` (progress notifications through a per-request `NotificationSink`); all polymorphic in `F[_]`
  - `server/Interaction.scala` — `McpTool.interactive` support: `ToolContext`, `Elicit`, `RequestStateCodec` (HMAC-sealed `requestState`; `HmacSha256.scala` is plain Scala because Scala Native has no `javax.crypto`)
  - `transport/` — `Wire.scala`, `Stdio.scala` (concurrent per-request fibers with `notifications/cancelled` cancellation)
  - `client/` — `McpClient.scala` (typed calls, `callToolGathering`, `InputHandlers`, `extensions`/`withExtensions`), `ClientTransport.scala` (`inProcess`, `lines`), `StdioClient.scala` (child processes), `McpClientError.scala`
- `modules/http/` — `iron-mcp-http`, JVM-only: `McpHttp` (server; opt-in CORS for browser hosts with `Config(cors = true)`, SSE streaming, `Config.paramHeaders` and effectful `paramHeadersF` validation), `McpHttpClient` (client; optional `paramHeaders`, `onNotification`), `McpHeaders` (the mirrored headers `MCP-Protocol-Version`, `Mcp-Method`, `Mcp-Name`, `Mcp-Param-*` from `x-mcp-header`, and their base64 rule)
- `modules/otel/` — `iron-mcp-otel`, JVM-only opt-in module: OpenTelemetry instrumentation (`OtelServer`, `OtelHttp`, `OtelStdio`, `OtelClient`, `McpTelemetry`, `TraceContext`, `ErrorLadder`, `CostHistogram`) adhering to MCP GenAI semantic conventions, Section 10.2 error ladder and cost histograms
- `modules/auth/` — `iron-mcp-auth`, JVM-only opt-in module, **secure by default**: `McpAuthServer` (resource server: `routesFor`, `routesForOptional` for public tools, `withDpopNonce`, audit hook), `ResourceIdentity` (one public URL → resource, audience, `resource_metadata`, mount path), `TokenValidator` (`jwks`/`sharedSecret`/`layered`, issuer and audience required, `exp` required, `typ` profile, algorithm allowlist; `withRevocation`), `Jws`/`Jwt`/`Jwks` (RS/PS/ES/EdDSA, JWK checks, `JwksProvider.remote` with single-flight fetch and refetch cooldown), `AuthPolicy` + `Access` (deny by default; `.requires`/`.signedIn`/`.public` on tools write `_meta["io.github.danbills/auth"]`; `Target.Event` for events), `ScopedTools`/`ScopedResources`/`ScopedPrompts`, `AuthChallenge` (escaped dual-challenge `Bearer` + `DPoP` `WWW-Authenticate` build and parse), `RevocationList`, `Introspection` (RFC 7662), `AuthAudit`, `ClientAuth` (`private_key_jwt`, secrets) and `OAuthEndpoint` (`postUnauthenticated`), `Dpop` (RFC 9449 proofs, `DpopPolicy`, stateless AEAD `DpopNonce`, `ReplayCache`, `Dpop.Key`, `Dpop.client` middleware), `OAuthClient` (RFC 9207 `iss`, https-only, DPoP), `StepUpClient` (`allowedScopes`, renewal), `ClientCredentials`, `EnterpriseAuth` (ID-JAG, `checkIdJag`, SAML subject), and `WorkloadIdentity` (WAG JWT-bearer client), `IdJagIssuer` (the IdP side: ID token → ID-JAG by deny-by-default `Policy.rules`, `insufficient_user_authentication` for `acr`/`maxAuthAge`), `ClientRegistry` + `ClientCredential` (client authentication for Scala token endpoints), `Pem`, `ClientMetadataDocument` (CIMD draft-03), `SessionTools` (`whoami`, `unlock_*`, `sign_out`), `DownstreamAuth` + `TokenVault` (third-party tokens via URL elicitation, AES-GCM vault; never pass the MCP token through), `KeycloakClient`; `keycloak/iron-mcp-realm.json` + `scripts/keycloak-realm.sh` (realm as code), `scripts/keycloak-enterprise.sh` (corp SSO realm, ID-JAG trust, machine JWKS; Keycloak 26.7 with `--features=identity-assertion-jwt,resource-indicators`)
- `modules/otel-auth/` — `iron-mcp-otel-auth`: `OtelAuth.audit`, auth decisions as a counter and span events
- `modules/eventlog/` — `iron-mcp-eventlog`, cross-built (`eventlogJVM` / `eventlogNative`), cats-effect and circe only, nothing MCP: `Evolve[S, E]` (how an event changes a state), `EventLog` (`inMemory`; `journaled`: LMAX-style single writer, group commit, fail-stop with `JournalFailed`), `EventJournal`, and `FileEventJournal` on the JVM under `.jvm/` (JSON-lines segments and snapshots, owner-only). `iron-mcp-tasks` is built on it, and a library that is not an MCP server can journal its own state with it
- `modules/tasks/` — `iron-mcp-tasks`, cross-built (`tasksJVM` / `tasksNative`): Tasks extension (`io.modelcontextprotocol/tasks`, `2026-07-28`, SEP-2663, Handbook §7.3) with `TaskStore` (including `subscribeTransitions`), `TaskServer` background fiber management, cooperative cancellation, `forOwner`/`withUnderlying`, `notifications/tasks` + `subscriptions/listen` (`taskIds`), unknown top-level extension field preservation (`openTaskWireCodec`), `TaskTool` + `TaskContext` (a task asks its caller mid-flight: `input_required` with `inputRequests`, resumed in place by `tasks/update`; `TaskServer(inputTools = ...)`), an event-sourced store (`TaskEvent` applied to an immutable `TaskState`; `TaskStore.journaled` over a `TaskJournal`, which is `iron-mcp-eventlog`'s `EventLog.journaled` and `EventJournal` at `TaskEvent`/`TaskState`; `FileTaskJournal` on the JVM is `FileEventJournal`), whole-step checkpoints and retention (`TaskContext.step`, `retain`), `TaskServer.recover` after a restart (resumable `TaskTool`s run again, others fail), and `TasksClient` with transparent polling (`callToolWithPolling`, answering `input_required` with its `InputHandlers`, `fromClient`/`withExtensions` for multi-extension composition)
- `modules/events/` — `iron-mcp-events`, cross-built (`eventsJVM` / `eventsNative`): Events extension (`io.modelcontextprotocol/events`, Beta / SEP-3415) with wire models (`EventModels`, `EventsExtension`, `EventsMethod`, `EventsError`, `SubscriptionKey`, `WebhookSecret`), typed definitions (`McpEvent`, `EventProvider`, `EventSet`, `DynamicEventSet`, `x-mcp-header` annotations), `ReplayBuffer` (`inMemory` / `nonReplayable`), event-sourced `WebhookStore` built on `iron-mcp-eventlog` (`FileWebhookStore` on the JVM under `.jvm/`), Standard Webhooks signing (`WebhookSigning`), `WebhookDispatcher` (5-step endpoint verification, bounded backoff retries, safe watermark tracking, rolling failure-window suspension, `recover`), `EventsServer` (`forPrincipal`, `eventsListChanged`, heartbeats, stream quotas), and `EventsClient` (`listEvents`/`listAllEvents`, `poll`/`pollStream`, `stream`/`streamResilient` with `3 * heartbeatMs` watchdog, `subscribe`/`unsubscribe`, typed helpers)
- `modules/events-http/` — `iron-mcp-events-http`, JVM-only: Streamable HTTP and webhook layer for `iron-mcp-events` (`SsrfGuard` delivery-time DNS + IANA public-IP filtering + IP pinning + no redirects, `HttpWebhookTransport`, `Ed25519WebhookSigner` for `v1a` signing and Server Card JWK, `WebhookReceiverRoutes` + `SecretLookup` + `/.well-known/mcp-webhook-receiver.json`, and `EventsHttp` bridging `x-mcp-header` to `McpHttp` / `McpHttpClient` `Mcp-Param-*` headers, including `paramHeadersF` and `liveParamHeaders` for `DynamicEventSet`)
- `modules/skills/` — `iron-mcp-skills`, cross-built (`skillsJVM` / `skillsNative`): Skills extension (`io.modelcontextprotocol/skills`, `ext-skills` v0.1.0, SEP-2640) with `SkillCatalog`, `DynamicSkill`, `McpSkills` (including `resources/directory/read`), and `SkillsClient`
- `modules/server-card/` — `iron-mcp-server-card`, JVM-only (`serverCard`): MCP Server Cards (`io.modelcontextprotocol/server-card`, SEP-2127 / `ext-server-card` v1 + PR #55): `ServerCard`, `Remote`, `Remote.extensionsInfo`, `EventsExtensionInfo`, `AiCatalog` / `AirUrn`, `ServerCardBuilder`, `ServerCardRoutes` (`GET`/`HEAD` `<mcpPath>/server-card`, `ETag`/`If-None-Match` `304`, CORS, `/.well-known/ai-catalog.json`), and `ServerCardClient` (HTTPS-by-default, no redirects, bounded body reads, `isSameOriginHttps` / `trustedExtensionsInfo`)
- `modules/apps/` — `iron-mcp-apps`, cross-built (`appsJVM` / `appsNative`): MCP Apps (`io.modelcontextprotocol/ui`, `ext-apps` v2.2.0, Handbook §7.4): `McpApps` (extension id, `text/html;profile=mcp-app`, `clientSupports`), `withUi` / `withVisibility` / `withEntrypoints` on `McpTool` (`_meta.ui.resourceUri`, `Visibility`, `UiEntrypoint`), `UiResources` serving `ui://` Views with their `_meta.ui` (`UiCsp`, `UiPermissions`, `DisplayMode`, `availableDisplayModes`, `preferredDisplayMode`), and `UiHtml.inlineScript` / `inlineStyle` (a bundled View inlined into its page)
- `modules/apps-view/` — `iron-mcp-apps-view`, Scala.js only (`appsView`): the View side of MCP Apps (ext-apps protocol `2026-01-26` + v2.2.0, JSON-RPC over `postMessage` with the host). `McpAppView` (handshake, `events` stream, `hostContext` signal with 3-state `viewState`, `setViewState`, server tools and resources through the host, sampling, cancellation both ways), `ViewTool` / `ViewTools` (tools the View offers the host: `tools/list`, `tools/call`, `list_changed`), `HostPort` (`windowParent`, `inMemory` for tests), `HostTheming`, `SafeArea`, `AutoResize` (measures as ext-apps' `App`), `ViewAuth` (`ViewSession` from the server's `whoami`, `unlock`, error `classify`; a View never sees a token); cats-effect and fs2, polymorphic in `F`
- `modules/apps-probe/` — MCP Apps probe, JVM server (`appsProbe`) + Scala.js View (`appsProbeView`): `hello` (a minimal View) and `apps_probe` (a checklist of what the host supports); HTTP with CORS or stdio, logging each request with whether its client declared `io.modelcontextprotocol/ui`. `LegacyStdio` answers `initialize` for 2025 clients (Codex Desktop renders its Views through it)
- `modules/docs/` — mdoc documentation runner verifying markdown guides against compiled modules
- `modules/core/src/test/` — munit test suites
- `modules/demo/` — runnable stdio demo server
- `modules/fixture/` — integration fixture (JVM and Native, not published): a stdio server with every capability MCP Inspector's CLI can drive, for `it/`
- `it/` — end-to-end tests in `bun test`: MCP Inspector's CLI (`bunx`, `--protocol-era modern`) against the fixture; `scripts/it.sh`
- `modules/weather/` — example MCP server over the NWS (weather.gov) API, JVM-only: `Nws.scala` (models + `NwsOp` algebra + `Nws[G]` smart constructors), `NwsHttp4s.scala` (interpreter), `WeatherTools.scala` (tools as `Free` programs), `Main.scala` (wiring)
- `modules/nasa/` — example MCP server over NASA's APOD API (`NASA_API_KEY`), JVM-only, same layout (`ApodOp`, `ApodHttp4s`, `ApodTools`)
- `build.sbt`, `project/` — sbt 2 build; `project/Mcpb.scala` writes `.mcpb` bundles (hand-written manifest JSON and zip Unix modes, since the build has no JSON or zip library)

## Build, Test, and Development Commands

```bash
sbt "coreJVM/Test/testFull"   # run tests
sbt "http/Test/testFull"      # HTTP transport tests (in memory, no sockets)
sbt "otel/Test/testFull"      # OpenTelemetry instrumentation tests
sbt "otelAuth/Test/testFull"  # OpenTelemetry auth audit tests
sbt "auth/Test/testFull"      # authorization tests (the Keycloak suites run when IRON_MCP_KC_* are set; the sbt server keeps the env it started with)
sbt "eventlogJVM/Test/testFull; eventlogNative/Test/testFull" # event log and file journal tests
sbt "tasksJVM/Test/testFull"  # Tasks extension tests (JVM)
sbt "tasksNative/Test/testFull" # Tasks extension tests (Scala Native)
sbt "eventsJVM/Test/testFull; eventsNative/Test/testFull" # Events extension tests (JVM and Native)
sbt "eventsHttp/Test/testFull" # Events HTTP, SSRF guard, and webhook receiver tests
sbt "skillsJVM/Test/testFull; skillsNative/Test/testFull" # Skills extension tests (JVM and Native)
sbt "serverCard/Test/testFull" # MCP Server Cards (SEP-2127) tests
sbt "protocolJVM/Test/testFull; protocolNative/Test/testFull; protocolJS/Test/testFull" # wire types and schema, all platforms
sbt "appsJVM/Test/testFull"   # MCP Apps tests (also appsNative)
sbt "appsView/Test/testFull"  # MCP Apps View (Scala.js; runs on Node)
sbt "docs/run"               # compile and verify markdown docs with mdoc
sbt "demoJVM/run"             # start the stdio demo server on the JVM
sbt "weather/run"             # run the weather.gov example (needs no key)
sbt "nasa/run"                # run the NASA APOD example (set NASA_API_KEY)
sbt "appsProbe/run"           # MCP Apps probe over HTTP (:3012, CORS on); `appsProbe/run stdio` for stdio hosts
sbt "demoNative/nativeLink"   # native binary
sbt "demoNative/mcpb"         # pack it as an MCP Bundle (project/Mcpb.scala; checks tools against the binary)
scripts/coverage.sh           # coreJVM statement and branch coverage (scoverage); fails below 100%
scripts/it.sh                 # MCP Inspector's CLI (bunx, --protocol-era modern) against modules/fixture, native and JVM
```

Releases are cut locally (CI in `.github/workflows/` builds and tests every push and pull request, but does not publish): `git tag -a v0.1.0`, then (after `scripts/coverage.sh` and `scripts/it.sh` pass, and `sbt "show coreJVM/coverageEnabled"` says `false`) `sbt +publishSigned` and `sbt sonaUpload`; the version comes from the tag via sbt-dynver. Every release gets a `CHANGELOG.md` section (Breaking / Added / Fixed) and a GitHub Release with that section as its notes (`gh release create vX.Y.Z --notes-file … --verify-tag`).

## Coding Style & Naming Conventions

- Scala 3.10.1, significant indentation (no braces).
- Strict compiler flags (`-Wunused:all -Wvalue-discard -deprecation -feature -unchecked -Werror`): any warning fails the build, in every module, tests and Scala Native included. Shared JVM/Native code must be clean on both; prefer `@annotation.unused` to `@nowarn`, which warns on the platform where it suppresses nothing.
- No `Option.get`, in library code or tests: WartRemover's `OptionPartial` is an error in every module (`build.sbt`). Handle the `None` (`fold`, a typed error, `F.fromOption`); in a test, `getOrElse(fail("what was missing"))`, or `fold(fail("what failed", _), identity)` for an `Either` (never `.toOption.get`).
- No reflection, no Jackson, no hand-written JSON Schema: codecs derive at compile time from `Mirror` (Circe); hand-write one only where derivation cannot express the shape.
- Express constraints as Iron refinement types (`String :| (Not[Empty] DescribedAs "...")`); the schema macro reads them. `DescribedAs` goes on the outermost type only.
- Names follow domain vocabulary (`McpServer`, `ToolProvider`); one file per concept.

## Testing Guidelines

- Framework: munit + munit-cats-effect (`CatsEffectSuite`). Core suites are `ProtocolSuite.scala` under `modules/core/src/test/scala/ironmcp/` and `SchemaSuite.scala` under `modules/protocol/src/test/scala/ironmcp/`; the examples have `WeatherToolsSuite` and `ApodToolsSuite`. Name new suites `<Area>Suite`.
- Property tests use `munit-scalacheck` (`ScalaCheckSuite`, `property(...)`). Generators for JSON and JSON-RPC messages live in `modules/protocol/src/test/scala/ironmcp/WireGen.scala`, shared with core's tests (`core` depends on `protocol % "test->test"`); use `PortableWireGen` for anything that parses text on Scala.js, where every number is a `Double`. A known gap the code does not close yet is a `property("KNOWN GAP: ...".fail)`, so it turns red once fixed.
- CI (`.github/workflows/ci.yml`) runs the commands above on JVM, Native and JS, `scripts/coverage.sh` and `scripts/it.sh`. A new module's suites need adding there. Actions are pinned to commit SHAs (Dependabot bumps them); keep `permissions: contents: read` as the default and widen per job only.
- Example tools are tested offline: interpret their programs with a canned `Op ~> Either[Throwable, *]`, and test the http4s interpreter against `Client.fromHttpApp`. No test may hit the network.
- Run with `sbt "coreJVM/Test/testFull"`; keep tests fast and hermetic. Cover new protocol behavior by round-tripping real wire JSON through `Wire`.
- `modules/core` is at 100% statement and branch coverage, with no exclusions: `scripts/coverage.sh` fails below that, and `scripts/uncovered.py` lists the lines a change left untested. A line no test can reach is dead code to remove, not a reason for `$COVERAGE-OFF$`. Shared tests also run on Native (`coreNative/Test/testFull`); a test that swaps process-wide state (`System.setIn`) goes under `modules/core/.jvm/src/test`.
- Tests may spawn `sh` (StdioProcessSuite plays a server with a script) but nothing else outside the build.
- `it/` is the end-to-end suite: `bun test` driving MCP Inspector's CLI (pinned in `it/package.json`, `bun.lock` committed) against `modules/fixture`, in the modern era only; iron-mcp is 2026-07-28 and a legacy-era client is expected to be refused. A capability added to core gets a fixture piece and an `it/` case when the CLI can drive it (it cannot drive completions).

## Commit & Pull Request Guidelines

Commits use Conventional Commits with imperative subjects (`feat:`, `fix:`, `build:`, `docs:`, `refactor!:` for breaking changes). Keep them specific, e.g. `feat: derive tool input schemas from Iron constraints`.

Pull requests should name the protocol area changed, justify any new hand-written codec, confirm `coreJVM/Test/testFull` and `demoNative/nativeLink` pass, and link the relevant spec section.

## sbt 2 Behavior That Bites

- **`test` is incremental**: it runs only suites affected by changed code (old `testQuick`). A short or empty run is not a pass. Use `Test/testFull`.
- **`sbt` is a client of a long-lived server**: a `set` (even from `sbt -batch "set ...; ..."`) stays in the server's session for every later command, until `session clear-all` or a restart. `scripts/coverage.sh` clears its session on exit; if a build ever loads `scala/runtime/coverage/Invoker` (FileNotFoundException under `scoverage-data`), run `sbt "session clear-all; coreJVM/clean"` and `scripts/purge-instrumented.py`.
- **The compile cache has two stores**: `~/.cache/sbt/v2` (shared) and `target/bootcache` (target/out's class files are symlinks into it, so `clean` alone does not force a compile). A cache hit runs no compiler, so compiler side outputs (scoverage's statement map) are not written; `scripts/coverage.sh` adds a per-run scalacOptions nonce to force a real compile.
- **Scala 3 coverage measurements are flushed at JVM exit**: coverage runs need `Test / fork := true`, or the report reads almost nothing.
- **Compile results are cached on disk, across directories and worktrees**, and `clean` does not evict them. A cache hit prints `[success]` in ~0 s and does not replay warnings. Under `-Werror` that is safe (a cached success was compiled clean), but compile the Native side too (`coreNative/Test/compile; demoNative/compile`): a warning can exist on one platform only.
- **`sbt --client` joins its arguments into one command line**: chain with `;` inside one quoted argument (`sbt --client "a; b"`). Plain `sbt -batch` accepts the same form.
- **JDK updated in place** makes the running server fail to spawn processes (`Cannot run program "/usr/bin/clang": Failed to exec spawn helper`), which breaks `nativeLink`. Run `sbt --client shutdown` and retry.
- **`show <proj>/Runtime/fullClasspath` prints virtual paths** (`${OUT}`, `${CSR_CACHE}`, `>sha256-…` suffixes), one `[info] * Attributed(…)` per entry; sbt 2.1's `export` prints nothing. Map `${OUT}` → `target/out`, `${CSR_CACHE}` → `~/.cache/coursier/v1`, and strip the suffix to get a `java -cp` classpath (`scripts/it.sh` does). That is the way to drive a stdio server by hand, since `sbt run` does not forward stdin.
- **Scala 3.9+/3.10.1 crashes** (`assertion failed: unexpected tree for type application`) on a second type-parameter clause combined with named/default arguments. `McpTool.apply` uses a `Builder` for that reason; do not "simplify" it into clause interleaving.

## Agent-Specific Instructions

- Never introduce reflection, Jackson, or runtime schema generation — they break the Scala Native and GraalVM story.
- Do not re-enable `LTO.thin` in the Native build (breaks linking); tool failures return `isError: true` results, never JSON-RPC errors.
- `McpServer.handle` must stay a pure function of one message with no per-client state. Notifications a request emits (progress) go to a sink the transport passes in (`handleEmitting`), never to state on the server. No log notifications: 2026-07-28 deprecates `logging`. Per-request context (auth claims) comes in through `McpHttp.routesFor`, which builds a server per request.
- Auth stays fail-closed: no `Option` escape hatch on issuer or audience, no default `Access` for an unlisted target, no echo of token contents in `WWW-Authenticate`, no token in an `AuthEvent`.
- Never trust `requestState` unsealed: interactive tools take a `RequestStateCodec`; do not add a default `given` for `unprotected`.
- Only `protocol` and `apps-view` build for Scala.js. Keep `protocol` to circe and Iron (no cats-effect, no `java.io`), and its regexes JS-compatible (no lookbehind, possessive quantifiers or `\p{}`).
- Keep core free of `IO` and of cats-free: ask for the weakest typeclass that works (`Applicative` for dispatch, `ApplicativeThrow` for tools, `MonadThrow` for `McpClient`, `Concurrent` for `ClientTransport.lines`, `Async` only for real stdio and process spawning). On Scala Native, `fs2.io.stdin/stdout/stderr` go through epoll, which refuses regular files: use blocking `System.in/out/err` (see `Stdio.serve`, `StdioClient`). A native process that writes to a child must ignore SIGPIPE, or a child that exits kills it: `StdioClient` calls `Sigpipe.ignore()` (`modules/core/.native`; a no-op on the JVM, which ignores it already).
- Outbound calls in example tools go through an algebra and interpreter, not inline http4s in the handler.
