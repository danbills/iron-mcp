# A tool in one case class

Start with a greeting that knows how many times it can say hello. The host gets that same bound in its tool schema, and Circe enforces it when reading a call.

## Add iron-mcp

For a JVM sbt project:

```scala
libraryDependencies += "io.github.danbills" %% "iron-mcp-core" % "0.13.0"
```

## Run the demo from a checkout

```sh
git clone https://github.com/danbills/iron-mcp.git
cd iron-mcp
sbt "demoNative/nativeLink"
```

Point your host's stdio configuration at the executable printed by the build. For a quick discovery check from the current checkout, send one JSON-RPC line to the binary:

```sh
printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"server/discover","params":{"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}}}}' |
  target/out/native0.5/scala-3.10.1/iron-mcp-demo/iron-mcp-demo
```

Choose a host that speaks the server's `2026-07-28` revision. The repository's Inspector integration runs in the modern protocol era.

## Write the greeting

```scala mdoc:compile-only
import cats.effect.IO
import io.circe.{Decoder, Encoder}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.Implementation
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{McpServer, McpTool, ToolSet}
import ironmcp.transport.Stdio

type Recipient = String :| (Not[Empty] DescribedAs "Who to greet")
type Repeats = Int :| (Interval.Closed[1, 10] DescribedAs "How many times")

final case class Greet(name: Recipient, times: Repeats)
    derives Decoder, JsonSchemaOf
final case class Greeting(message: String)
    derives Encoder.AsObject, JsonSchemaOf

val greet = McpTool[Greet]("greet", "Say hello.") { args =>
  IO.pure(Greeting(List.fill(args.times)(s"Hello, ${args.name}!").mkString(" ")))
}

val server = McpServer[IO](
  Implementation("greeting", "1"),
  tools = Some(ToolSet.of(greet))
)

val serve: IO[Unit] = Stdio.serve(server)
```

Run `serve` from a Cats Effect `IOApp.Simple`. A host can discover the tool and call it with `{"name":"Halley","times":2}`. The result has both a textual representation and a structured `Greeting`. Try `times: 11` and the refined decoder rejects it before your handler runs.

[See exactly what gets derived](schema.md).
