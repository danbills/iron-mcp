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

## Try the single-file server

[Copy the complete Scala CLI server and Claude Code configuration](index.md), or [download the Scala source](GreetingServer.scala).

You can also smoke-test the packaged binary directly. Send a `tools/list` request with the modern protocol metadata:

```sh
printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28","io.modelcontextprotocol/clientCapabilities":{}}}}' | ./greeting-server
```

Look for the `greet` tool with both `inputSchema` and `outputSchema`. A host can call it with `{"name":"Halley","times":2}`. Try `times: 11` and the refined decoder rejects it before your handler runs.

[See exactly what gets derived](schema.md).

## Register the binary in another harness

For a harness that supports MCP `2026-07-28`, the local command is always the same executable. Add it using the harness's stdio settings or equivalent command:

```sh
# Codex
codex mcp add greeting -- /absolute/path/to/greeting-server

# Antigravity CLI
agy mcp add --type stdio greeting -- /absolute/path/to/greeting-server
```

The commands register the executable. Whether it connects depends on the protocol revision your installed harness negotiates. For [Claude Code's project JSON](index.md#connect-claude-code), use the configuration on the home page.
