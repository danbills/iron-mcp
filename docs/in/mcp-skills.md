# Skills over MCP

Add `iron-mcp-skills` to a JVM or Scala Native server to publish Agent Skills
over MCP 2026-07-28. Register each directory explicitly. Its publication path
ends in the name declared in its `SKILL.md`.

```scala mdoc:compile-only
import cats.effect.IO
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.Implementation
import ironmcp.server.McpServer
import ironmcp.skills.*
import java.nio.file.Path

val server = SkillCatalog.load[IO]("reports/monthly-report" -> Path.of("skills/monthly-report")).map { catalog =>
  val base = McpServer[IO](Implementation("reporting", "1"))
  McpSkills.server(base, catalog.interpreter[IO])
}
```

Pass the resulting server to the ordinary stdio or HTTP transport. Static
catalogs hold a startup snapshot, so restart or redeploy to publish changes; for
per-request or runtime-generated skills, attach a `DynamicSkill[IO]` via
`SkillCatalog.dynamic` or `catalog.interpreterWith(dynamicSkills)` (advertised
with `"resources": "dynamic"`). For authenticated HTTP, pass
`catalog.forCaller[IO](allows)` (or `catalog.forCallerWith[IO](dynamicSkills, allows)`)
inside the per-request server factory. Derive `allows` from the resource policy
and request claims.

A supporting client discovers the extension (including `directoryRead: true` by
default), lists manifests or looks up a manifest by the URI of its `SKILL.md`,
lists directory contents with `resources/directory/read` (`SkillsClient.readResourceDirectory`),
and fetches individual files with `resources/read`. Use `SkillsClient` for list,
lookup, and directory reads. The host owns approval and content verification.

[Compose skill lookups with Cats Free](free.md#compose-skill-lookups).
