# A Scala 3 MCP server in one file

```scala mdoc:passthrough
val example = java.nio.file.Files.readString(java.nio.file.Path.of("docs/examples/GreetingServer.scala"))
println("```scala")
print(example)
println("```")
```

[Download GreetingServer.scala](GreetingServer.scala)

## Build the Native executable

With [Scala CLI](https://scala-cli.virtuslab.org/docs/install/) and the [Scala Native toolchain](https://scala-native.org/en/stable/user/setup.html) installed, save the file and run:

```sh
scala-cli --power package GreetingServer.scala --native -o greeting-server
```

## Connect Claude Code

Add this entry to `.mcp.json` at the root of your Claude Code project. Replace the command with the absolute path to the executable you just built.

```json
{
  "mcpServers": {
    "greeting": {
      "type": "stdio",
      "command": "/absolute/path/to/greeting-server",
      "args": []
    }
  }
}
```

Start Claude Code in that project, approve the server if prompted, and check `/mcp`. Ask **“Use the greeting tool to say hello to Halley twice.”** The call returns a structured greeting. Claude Code needs its modern MCP runtime to negotiate `2026-07-28`. [Claude Code MCP setup](https://code.claude.com/docs/en/mcp)

For another coding harness, register the same executable as a local stdio server with an empty argument list. The harness needs to support MCP `2026-07-28`. [Quickstart and protocol smoke test](quickstart.md)

## See how it works

- [Follow the schema macro](schema.md) from Scala 3 mirrors and Iron constraints to JSON Schema.
- [Explore NASA and weather](examples.md) to see Cats Free run the same typed program against live HTTP or an offline interpreter.

## Go further

Publish a workflow with [Skills over MCP](mcp-skills.md), put an interactive [MCP App](mcp-apps.md) in front of a tool, or checkpoint a long-running [Task](tasks-extension.md). For authenticated services, follow the [OAuth and step-up guide](oauth21-and-stepup.md) or run the [Keycloak example](keycloak-realm.md).

This is the MCP library we’d reach for in any language. A wire-compatible SDK gets you connected. With iron-mcp, the compiler can also derive your tool’s contract from the same constraints its decoder enforces. What makes the stack sing is how the pieces reinforce each other. Scala 3 exposes the shape of your types to the compiler. Iron gives that shape meaning. Cats lets the same program run in different effects. Cats Free lets you describe a sequence of domain operations and choose its interpreter at the edge. Every one of those choices shows up in the code you write and the contract your client receives.

[Browse the source](https://github.com/danbills/iron-mcp) · [Read the release notes](https://github.com/danbills/iron-mcp/releases)
