# A Scala 3 MCP server in one file

```scala
//> using scala "3.10.1"
//> using nativeVersion "0.5.12"
//> using dep "io.github.danbills:iron-mcp-core_native0.5_3:0.13.0"

import cats.effect.{IO, IOApp}
import io.circe.{Decoder, Encoder}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.Implementation
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{McpServer, McpTool, ToolSet}
import ironmcp.transport.Stdio

type Name = String :| (Not[Empty] DescribedAs "Who to greet")
type Times = Int :| Interval.Closed[1, 10]

case class Greet(name: Name, times: Times) derives Decoder, JsonSchemaOf
case class Greeting(message: String) derives Encoder.AsObject, JsonSchemaOf

object GreetingServer extends IOApp.Simple:
  val greet = McpTool[Greet]("greet", "Greet someone one to ten times.") { args =>
    IO.pure(Greeting(List.fill(args.times)(s"Hello, ${args.name}!").mkString(" ")))
  }

  val run: IO[Unit] = Stdio.serve(
    McpServer[IO](Implementation("greeting", "1.0.0"), tools = Some(ToolSet.of(greet)))
  )
```

[Download GreetingServer.scala](GreetingServer.scala)

## Build the Native executable

With [Scala CLI](https://scala-cli.virtuslab.org/docs/install/) and the [Scala Native toolchain](https://scala-native.org/en/stable/user/setup.html) installed, save the file and run:

```sh
scala-cli --power package GreetingServer.scala --native -o greeting-server
```

## Connect your coding harness

From the directory where you built `greeting-server`, run the command for the harness you have installed. Use the executable’s absolute path if you run the command from another directory.

```sh
# Claude Code
claude mcp add --scope local --transport stdio greeting -- "$PWD/greeting-server"

# Codex
codex mcp add greeting -- "$PWD/greeting-server"

# Antigravity CLI
agy mcp add --type stdio greeting -- "$PWD/greeting-server"

# Oh My Pi (project scope)
omp mcp add greeting --local -- "$PWD/greeting-server"

# Gemini CLI (project scope)
gemini mcp add --scope project --transport stdio greeting "$PWD/greeting-server"
```

Open a fresh harness session and ask **“Use the greeting tool to say hello to Halley twice.”** In Claude Code, check the connection with `/mcp`. The server speaks MCP `2026-07-28` over stdio, so your installed harness needs to negotiate that revision. [Claude Code MCP setup](https://code.claude.com/docs/en/mcp) · [Direct protocol smoke test](quickstart.md)

## See how it works

- [Follow the schema macro](schema.md) from Scala 3 mirrors and Iron constraints to JSON Schema.
- [Explore NASA and weather](examples.md) to see Cats Free run the same typed program against live HTTP or an offline interpreter.

## Go further

Publish a workflow with [Skills over MCP](mcp-skills.md), put an interactive [MCP App](mcp-apps.md) in front of a tool, or checkpoint a long-running [Task](tasks-extension.md). For authenticated services, follow the [OAuth and step-up guide](oauth21-and-stepup.md) or run the [Keycloak example](keycloak-realm.md).

This is the MCP library we’d reach for in any language. A wire-compatible SDK gets you connected. With iron-mcp, the compiler can also derive your tool’s contract from the same constraints its decoder enforces. What makes the stack sing is how the pieces reinforce each other. Scala 3 exposes the shape of your types to the compiler. Iron gives that shape meaning. Cats lets the same program run in different effects. Cats Free lets you describe a sequence of domain operations and choose its interpreter at the edge. Every one of those choices shows up in the code you write and the contract your client receives.

[Browse the source](https://github.com/danbills/iron-mcp) · [Read the release notes](https://github.com/danbills/iron-mcp/releases)
