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

Pass the resulting server to the ordinary stdio or HTTP transport. The catalog
holds a startup snapshot, so restart or redeploy to publish changes. For
authenticated HTTP, pass `catalog.forCaller[IO](allows)` inside the per-request
server factory. Derive `allows` from the resource policy and request claims.

A supporting client discovers the extension, lists manifests or looks up a
manifest by the URI of its `SKILL.md`, and fetches individual files with
`resources/read`. Use `SkillsClient` for list and lookup. The host owns approval
and content verification.

`SkillOp` operations can also be lifted into a larger Free program and
interpreted using the same catalog.

```scala mdoc:compile-only
import cats.InjectK
import cats.effect.IO
import cats.free.Free
import ironmcp.protocol.Uri
import ironmcp.skills.*

def lookup[G[_]](uri: Uri)(using InjectK[SkillOp, G]): Free[G, Option[Skill]] =
  Free.liftInject[G](SkillOp.Get(uri))

def run(catalog: SkillCatalog, uri: Uri): IO[Option[Skill]] =
  lookup[SkillOp](uri).foldMap(catalog.interpreter[IO])
```
