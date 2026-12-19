# Security policy

iron-mcp is a library other people put in front of models, tools and credentials, so a flaw in it can become a
flaw in every server built on it. Reports are welcome, and are taken seriously however small they look.

## Reporting a vulnerability

**Please do not open a public issue, pull request or discussion for a vulnerability.**

Report it privately through GitHub:
[**Report a vulnerability**](https://github.com/danbills/iron-mcp/security/advisories/new)
(the repository's *Security* tab, then *Report a vulnerability*). Only the maintainer sees the report.

Please include what you can of:

- the module and version (or commit) affected;
- what an attacker controls (a peer on stdio, an HTTP client, a token, a webhook endpoint, a View in an MCP host…)
  and what they gain;
- a reproduction: the smallest wire message, request or test case that shows it;
- any fix or mitigation you have in mind.

A failing munit test is the most useful reproduction of all.

## What happens next

This is a project with one maintainer, so these are targets rather than guarantees:

| Step | Target |
| --- | --- |
| Acknowledge the report | within 5 days |
| Confirm or rule it out, with a severity (CVSS v4) | within 14 days |
| Release a fix for a confirmed issue | within 90 days, sooner for high or critical severity |

A confirmed issue gets a GitHub Security Advisory and a CVE, a patched release, and an entry under **Fixed** in
[CHANGELOG.md](CHANGELOG.md). You are credited in the advisory unless you prefer not to be. Please keep the details
private until the advisory is published; if 90 days pass without a fix, you are free to disclose.

## Supported versions

iron-mcp is pre-1.0 (`early-semver`): fixes go into the latest minor release only.

| Version | Supported |
| --- | --- |
| latest `0.x` release | yes |
| older releases | no: upgrade to the latest |
| `main` | yes (unreleased) |

## Scope

In scope: every published module (`iron-mcp-protocol`, `-core`, `-http`, `-auth`, `-otel`, `-otel-auth`,
`-eventlog`, `-tasks`, `-events`, `-events-http`, `-skills`, `-server-card`, `-apps`, `-apps-view`), on every
platform it builds for (JVM, Scala Native, Scala.js), and the build itself (`build.sbt`, `project/`, the release
process and the GitHub workflows).

These are the library's security properties. A way around any of them is a vulnerability:

- **Auth fails closed.** `iron-mcp-auth` denies a target that has no `Access` rule, requires issuer, audience and
  `exp` on every token, accepts only allowlisted algorithms, and never echoes token contents in `WWW-Authenticate`
  or audit events.
- **No reflection.** Codecs and JSON Schema are derived at compile time; nothing decodes into a class chosen by input.
- **Sealed state.** `requestState` round-trips through a client only HMAC-sealed (`RequestStateCodec`); there is no
  default that skips the seal.
- **HTTP origin and size checks.** `McpHttp` checks `Origin` and `Host` against its allowlist and caps request bodies.
- **Outbound requests are SSRF-guarded.** Webhook delivery (`SsrfGuard`) resolves and pins public addresses only and
  follows no redirects; `ServerCardClient` is HTTPS-only with bounded reads.
- **Tokens stay where they belong.** A downstream token never passes through as the MCP token, and a View never sees one.
- **Malformed input is an error, not a crash.** Any bytes a peer sends decode to a message or a JSON-RPC error
  (`WirePropertySuite`, `JsonRpcPropertySuite` check this).

Out of scope: the example servers (`modules/weather`, `modules/nasa`, `modules/demo`, `modules/apps-probe`,
`modules/fixture`), except where they show a library default that is unsafe; vulnerabilities in a dependency that
iron-mcp does not make reachable (report those upstream; we will still update); and attacks that need an already
compromised host, JVM or build machine.

## How the project checks itself

- Every push and pull request builds and tests the JVM, Scala Native and Scala.js targets, enforces 100% statement
  and branch coverage of `iron-mcp-core`, and runs the end-to-end suite against MCP Inspector
  ([`.github/workflows/ci.yml`](.github/workflows/ci.yml)).
- Property tests fuzz the JSON-RPC decoder and the transport's first parse with hostile and nearly-valid input, and
  check that derived JSON Schema agrees with the Iron constraints it comes from.
- The sbt build's full dependency tree is submitted to GitHub's dependency graph, so Dependabot alerts cover the
  Scala dependencies; pull requests that add a dependency with a known high or critical vulnerability fail
  dependency review ([`.github/workflows/dependency-graph.yml`](.github/workflows/dependency-graph.yml),
  [`.github/workflows/security.yml`](.github/workflows/security.yml)).
- Workflows run with read-only tokens by default and pin every action to a commit SHA; CodeQL checks them.
