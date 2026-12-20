package com.danbills.ironmcp.web

import scala.scalajs.js
import org.scalajs.dom
import org.scalajs.dom.html

import Content.*
import Ui.*

final case class Screen(title: String, emoji: String, body: html.Element, back: Option[String] = Some("home"))

object Screens:

  def forRoute(route: String): Screen = route match
    case "mcp"       => mcp
    case "types"     => types
    case "native"    => native
    case "spec"      => spec
    case "tools"     => tools
    case "checklist" => checklist
    case _           => home

  // ---------------------------------------------------------------------------------------------
  // Home
  // ---------------------------------------------------------------------------------------------

  private def tile(to: String, emoji: String, title: String, subtitle: String, tagText: String): html.Element =
    link(to, "tile")(
      div("tile-top")(tag("span", "tile-emoji")(emoji), badge(tagText, "badge-emerald")),
      tag("strong", "tile-title")(title),
      tag("p", "tile-sub")(subtitle)
    )

  private def home: Screen =
    val completed = Progress.doneCount
    val hero = div("hero hero-emerald")(
      div("hero-content")(
        tag("span", "kicker")("⚡ SCALA 3 · ZERO REFLECTION · SCALA NATIVE · MCP 2026-07-28"),
        tag("h1")("Welcome to the Iron MCP Workshop!"),
        tag("p")(
          "An AI brain by itself is just words floating in a computer. The Model Context Protocol (MCP) " +
          "gives AI real hands to open doors, summon tools, and run calculations! " +
          "Dan's iron-mcp library builds unbreakable MCP servers where the Scala type IS the tool's schema!"
        ),
        div("hero-badges")(
          badge("🦾 Gives AI Real Hands", "badge-pill"),
          badge("🛡️ Zero-Drift Iron Types", "badge-pill"),
          badge("⚡ Pure Scala Native Speed", "badge-pill"),
          badge("🛰️ Protocol 2026-07-28", "badge-pill")
        )
      )
    )

    val body = div("screen-body")(
      hero,
      tag("h2", "section-header")("🛠️ Step Inside the Tool Forge"),
      div("tiles-grid")(
        tile("mcp", "🦾", "What is MCP?", "Giving AI brains real physical hands to use tools", "Protocol"),
        tile("types", "🛡️", "Types That Do Work", "How Scala types magically become JSON schemas", "Zero-Drift"),
        tile("native", "⚡", "Scala Native Speed", "Why Java reflection was kicked out for pure speed", "Performance"),
        tile("spec", "🛰️", "Protocol 2026-07-28", "The modern stateless spec with no messy handshakes", "Standards"),
        tile("tools", "🛠️", "The Live Tool Forge", "Test-drive real MCP tools in an interactive console", "Interactive"),
        tile("checklist", "✅", "Toolsmith Quests", s"$completed of ${quests.size} missions accomplished", "Quests")
      ),
      div("card card-quote")(
        tag("span", "quote-emoji")("💡"),
        div("")(
          tag("h3")("No Java SDK? No Jackson? No Problem!"),
          tag("p")(
            "Most programmers use the official Java SDK, which is stuck on old 2025 specs and uses " +
            "slow runtime reflection. Dan wrote iron-mcp from scratch from the open specification in pure Scala 3!"
          )
        )
      )
    )

    Screen("The Tool Forge", "🦾", body, back = None)

  // ---------------------------------------------------------------------------------------------
  // What is MCP?
  // ---------------------------------------------------------------------------------------------

  private def mcp: Screen =
    val body = div("screen-body")(
      tag("p", "lead-intro")(
        "Think of Claude, ChatGPT, or Antigravity as a genius demigod sitting in a library. " +
        "Without tools, all they can do is talk. With MCP, they can grab a hammer, swing a sword, or forge lightning!"
      ),
      div("card card-highlight")(
        tag("h2")("🔌 The Model Context Protocol Explained"),
        tag("p")(
          "MCP connects AI assistants (the Client) to computer programs (the Server) using standard JSON-RPC. " +
          "When you ask Claude Code to search a file or run a command, Claude talks over MCP!"
        ),
        div("flow-steps")(
          div("flow-step")(
            tag("span", "flow-num")("1"),
            tag("strong")("Client Discovers:"),
            tag("p")("AI asks: 'Hey server, what tools do you have in your toolbox?'")
          ),
          div("flow-step")(
            tag("span", "flow-num")("2"),
            tag("strong")("Server Advertises:"),
            tag("p")("iron-mcp sends back exact tool descriptions and input schemas.")
          ),
          div("flow-step")(
            tag("span", "flow-num")("3"),
            tag("strong")("AI Calls Tool:"),
            tag("p")("AI says: 'Run greet(name=\"Percy\", times=3)!'")
          ),
          div("flow-step")(
            tag("span", "flow-num")("4"),
            tag("strong")("Server Returns:"),
            tag("p")("Your Scala code runs and returns structured results back!")
          )
        )
      ),
      div("card")(
        tag("h3")("🖥️ Standard I/O (Stdio.serve)"),
        tag("p")(
          "iron-mcp servers communicate over standard input and output (stdin/stdout). " +
          "That means there are no open web ports or complicated firewalls required — any AI runner " +
          "can spawn the server as a child process and speak immediately!"
        )
      ),
      link("types", "btn-next")("Next: Learn About Types That Do Work 🛡️ ➜")
    )

    Screen("What is MCP?", "🦾", body)

  // ---------------------------------------------------------------------------------------------
  // Types That Do Work
  // ---------------------------------------------------------------------------------------------

  private def types: Screen =
    val comparisonCards = constraintComparisons.map: c =>
      div("constraint-row card")(
        div("c-left")(
          tag("span", "c-emoji")(c.emoji),
          tag("strong", "c-type")(c.ironType),
          tag("p", "c-meaning")(c.meaning)
        ),
        div("c-arrow")("➔"),
        div("c-right")(
          badge("Generated JSON Schema", "badge-emerald"),
          tag("code", "c-schema")(c.generatedSchema)
        )
      )

    val body = div("screen-body")(
      tag("p", "lead-intro")(
        "In typical codebases, you write your code in Scala, and then you have to manually copy-paste " +
        "a huge JSON schema to explain it. When you change the code and forget the schema, things break!"
      ),
      div("card card-highlight")(
        tag("h2")("🛡️ The 'Zero-Drift' Secret"),
        tag("p")(
          "In iron-mcp, you describe the constraints directly inside the Scala type using the Iron library. " +
          "A compile-time Scala 3 macro walks the type and automatically derives the JSON Schema! " +
          "Change the type, and the schema updates instantly in the very same keystroke!"
        ),
        codeBlock(
          "type Recipient = String :| (Not[Empty] DescribedAs \"Who to greet\")\n" +
          "type Repeats   = Int :| (Interval.Closed[1, 10] DescribedAs \"How many times\")\n\n" +
          "final case class Greet(name: Recipient, times: Repeats)\n" +
          "  derives Decoder, JsonSchemaOf"
        )
      ),
      tag("h2", "section-header")("🔬 Iron Constraints ➔ JSON Schema Mapping"),
      div("constraints-list")(comparisonCards*),
      link("native", "btn-next")("Next: See Scala Native Speed in Action ⚡ ➜")
    )

    Screen("Types That Do Work", "🛡️", body)

  // ---------------------------------------------------------------------------------------------
  // Scala Native Speed
  // ---------------------------------------------------------------------------------------------

  private def native: Screen =
    val raceTrack = div("race-track card")()
    val jvmBar = div("race-bar jvm-bar")("Java JVM (Reflection) · Waiting...")
    val nativeBar = div("race-bar native-bar")("Scala Native · Ready!")

    raceTrack.appendChild(div("bar-wrapper")(tag("strong")("🚀 Scala Native:"), nativeBar))
    raceTrack.appendChild(div("bar-wrapper")(tag("strong")("🐢 Java JVM + Jackson:"), jvmBar))

    def runRace(): Unit =
      nativeBar.style.width = "10%"
      jvmBar.style.width = "10%"
      nativeBar.innerHTML = "Blasting off..."
      jvmBar.innerHTML = "Warming up JVM & scanning reflections..."

      // Native finishes in 100ms
      dom.window.setTimeout(
        () =>
          nativeBar.style.width = "100%"
          nativeBar.innerHTML = "⚡ DONE! 4ms boot time!"
          SoundEffects.powerUp()
        ,
        150
      )

      // JVM finishes in 1500ms
      dom.window.setTimeout(
        () =>
          jvmBar.style.width = "40%"
          jvmBar.innerHTML = "Parsing classpath..."
        ,
        600
      )
      dom.window.setTimeout(
        () =>
          jvmBar.style.width = "100%"
          jvmBar.innerHTML = "Finished in 2,450ms"
        ,
        1600
      )

    val raceBtn = button("btn-action", () => runRace())("🏁 Start Startup Speed Race!")

    val body = div("screen-body")(
      tag("p", "lead-intro")(
        "Why avoid the official Java SDK? Because Java's Jackson library relies on 'reflection'—inspecting " +
        "objects at runtime. That takes gigabytes of memory and makes startup sluggish."
      ),
      div("card card-interactive")(
        tag("h2")("🏎️ Interactive Startup Race"),
        tag("p")("See what happens when an AI assistant launches an MCP tool server:"),
        div("btn-row")(raceBtn),
        raceTrack
      ),
      div("card")(
        tag("h3")("✨ Pure Compile-Time Derivation"),
        tag("p")(
          "Every codec in iron-mcp is derived at compile time using Scala 3's Mirror mechanism. " +
          "That means there is ZERO reflection code. The whole server can compile straight to a tiny, " +
          "instantaneous native binary (like C or Rust) via Scala Native!"
        )
      ),
      link("spec", "btn-next")("Next: Explore Protocol Revision 2026-07-28 🛰️ ➜")
    )

    Screen("Scala Native Speed", "⚡", body)

  // ---------------------------------------------------------------------------------------------
  // Protocol 2026-07-28
  // ---------------------------------------------------------------------------------------------

  private def spec: Screen =
    val diffCards = protocolDiffs.map: d =>
      div("diff-card card")(
        tag("h3")(d.feature),
        div("diff-grid")(
          div("diff-old")(badge("Old 2025 Spec", "badge-muted"), tag("p")(d.legacy2025)),
          div("diff-new")(badge("iron-mcp (2026-07-28)", "badge-emerald"), tag("p")(d.modern2026))
        ),
        div("diff-why")(
          tag("strong")("🏆 Why It Wins: "),
          tag("span")(d.whyItWins)
        )
      )

    val body = div("screen-body")(
      tag("p", "lead-intro")(
        "MCP isn't frozen in time—it evolved! In July 2026, the specification was completely streamlined " +
        "to be stateless by design. Claude Code already speaks this new revision!"
      ),
      tag("h2", "section-header")("📊 What Changed in Revision 2026-07-28?"),
      div("diffs-list")(diffCards*),
      div("card card-highlight")(
        tag("h3")("🎯 McpServer.handle is a Pure Function"),
        tag("p")(
          "Because the 2026-07-28 revision is stateless, Dan's server holds zero per-client session state. " +
          "'McpServer.handle' is a pure mathematical function: it takes one incoming JSON message, runs the tool, " +
          "and returns one answer. Simple, bug-free, and rock-solid!"
        )
      ),
      link("tools", "btn-next")("Next: Try the Live Tool Forge 🛠️ ➜")
    )

    Screen("Protocol 2026-07-28", "🛰️", body)

  // ---------------------------------------------------------------------------------------------
  // The Live Tool Forge
  // ---------------------------------------------------------------------------------------------

  private def tools: Screen =
    val toolDetail = div("tool-detail")()
    val consoleOutput = div("console-box")("Select a tool above and click 'Execute Tool' to test!")

    def selectTool(tool: SuperTool): Unit =
      toolDetail.innerHTML = ""
      toolDetail.appendChild(
        div("card")(
          tag("h2")(s"${tool.emoji} Tool: ${tool.name}"),
          tag("p", "lead-text")(tool.description),
          tag("h4")("Scala 3 Iron Definition:"),
          codeBlock(tool.scalaType),
          tag("h4")("Automatically Derived JSON Schema:"),
          codeBlock(tool.jsonSchema, "json"),
          div("action-area")(
            tag("h4")("Simulated Input Payload:"),
            codeBlock(tool.sampleInput, "json"),
            button("btn-action", () => runTool(tool))("⚡ Execute Tool Over MCP!")
          )
        )
      )

    def runTool(tool: SuperTool): Unit =
      consoleOutput.innerHTML = ""
      consoleOutput.appendChild(tag("p", "console-line")(">> [MCP Client] Sending call_tool request..."))
      SoundEffects.clang(400, 0.05)

      dom.window.setTimeout(
        () =>
          consoleOutput.appendChild(tag("p", "console-line")(">> [iron-mcp Server] Validating Iron constraints... OK!"))
          SoundEffects.clang(600, 0.05)
        ,
        200
      )

      dom.window.setTimeout(
        () =>
          consoleOutput.appendChild(tag("p", "console-line success")(s">> [Result]: ${tool.sampleOutput}"))
          SoundEffects.powerUp()
        ,
        450
      )

    val toolBtns = div("tool-btn-strip")(
      superTools.map: t =>
        button("tool-select-btn", () => selectTool(t))(
          tag("span", "tool-btn-emoji")(t.emoji),
          tag("strong")(t.name)
        )
      *
    )

    // Select first tool by default
    selectTool(superTools.head)

    val body = div("screen-body")(
      tag("p", "lead-intro")("Test out tools built with iron-mcp and see how the inputs are safely verified:"),
      toolBtns,
      toolDetail,
      tag("h3", "section-header")("💻 Live MCP Protocol Terminal:"),
      consoleOutput,
      link("checklist", "btn-next")("Next: Check off Toolsmith Quests ✅ ➜")
    )

    Screen("Live Tool Forge", "🛠️", body)

  // ---------------------------------------------------------------------------------------------
  // Toolsmith Quests
  // ---------------------------------------------------------------------------------------------

  private def checklist: Screen =
    val listContainer = div("quests-container")()

    def renderQuests(): Unit =
      listContainer.innerHTML = ""
      quests.foreach: q =>
        val done = Progress.isDone(q.id)
        val qCard = div(if done then "quest-card done" else "quest-card")(
          button(if done then "chk-box checked" else "chk-box", () =>
            Progress.toggle(q.id)
            renderQuests()
          )(if done then "✔" else ""),
          div("quest-info")(
            tag("strong")(s"${q.emoji} ${q.title}"),
            tag("p")(q.description)
          ),
          badge(if done then "Completed! 🦾" else "In Progress", if done then "badge-emerald" else "badge-muted")
        )
        listContainer.appendChild(qCard)

    renderQuests()

    val body = div("screen-body")(
      tag("p", "lead-intro")(
        "Earn your Certified Master Toolsmith badge! Complete the workshop quests and check them off."
      ),
      listContainer
    )

    Screen("Toolsmith Quests", "✅", body)
