# Your Scala types are the contract

**Build Model Context Protocol servers that make the most of Scala 3.** Write a case class, give its fields real domain constraints, and derive what the host needs to call your tool. Then write the tool as a program you can run against NASA, a local fixture, or any interpreter you can dream up.

iron-mcp is a standalone MCP implementation for Scala 3. It targets protocol revision `2026-07-28` and runs its core on the JVM and Scala Native. The wire model also cross-builds to Scala.js. Bring the protocol into an existing Cats Effect application, or start with a tiny stdio server.

> Change a type, and the next build changes the contract the host sees. That delightful little feedback loop is the reason iron-mcp exists.

## Start here

- [Run your first server](quickstart.md) and see a typed greeting become an MCP tool.
- [Follow the schema macro](schema.md) from Scala 3 mirrors and Iron constraints to JSON Schema.
- [Explore the examples](examples.md) with real NASA imagery, weather forecasts, and offline Free interpreters.

## Go further

Publish a workflow with [Skills over MCP](mcp-skills.md), put an interactive [MCP App](mcp-apps.md) in front of a tool, or checkpoint a long-running [Task](tasks-extension.md). For authenticated services, follow the [OAuth and step-up guide](oauth21-and-stepup.md) or run the [Keycloak example](keycloak-realm.md).

This is the MCP library we’d reach for in any language. A wire-compatible SDK gets you connected. With iron-mcp, the compiler can also derive your tool’s contract from the same constraints its decoder enforces. What makes the stack sing is how the pieces reinforce each other. Scala 3 exposes the shape of your types to the compiler. Iron gives that shape meaning. Cats lets the same program run in different effects. Cats Free lets you describe a sequence of domain operations and choose its interpreter at the edge. Every one of those choices shows up in the code you write and the contract your client receives.

[Browse the source](https://github.com/danbills/iron-mcp) · [Read the release notes](https://github.com/danbills/iron-mcp/releases)
