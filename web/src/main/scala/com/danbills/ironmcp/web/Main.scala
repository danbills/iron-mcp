package com.danbills.ironmcp.web

import org.scalajs.dom
import org.scalajs.dom.html

import Ui.*

/** Single-page application entry point for the Iron MCP Workshop. */
object Main:

  private val tabs = List(
    ("home", "🦾", "Forge"),
    ("mcp", "🔌", "MCP"),
    ("types", "🛡️", "Types"),
    ("native", "⚡", "Native"),
    ("spec", "🛰️", "Spec"),
    ("tools", "🛠️", "Tools"),
    ("checklist", "✅", "Quests")
  )

  def main(args: Array[String]): Unit =
    dom.window.addEventListener("hashchange", (_: dom.Event) => render())
    render()

  private def route: String =
    dom.window.location.hash.stripPrefix("#").stripPrefix("/")

  private def render(): Unit =
    val current = route
    val screen = Screens.forRoute(current)
    val app = dom.document.getElementById("app").asInstanceOf[html.Element]
    app.innerHTML = ""
    app.appendChild(hubBanner())
    app.appendChild(topBar(screen))
    app.appendChild(tag("main")(screen.body))
    app.appendChild(tabBar(current))
    dom.document.title = s"${screen.title} · Iron MCP Workshop"
    dom.window.scrollTo(0, 0)

  private def hubBanner(): html.Element =
    div("hub-banner")(
      tag("span", "hub-title")("⚡ Demigod & Hacker Labs:"),
      tag("a", "hub-link")("🏕️ Camp Half-Blood").asInstanceOf[html.Anchor] tap { a => a.href = "/olympuscraft/" },
      tag("span", "hub-sep")("·"),
      tag("a", "hub-link")("🤖 Robot Voice").asInstanceOf[html.Anchor] tap { a => a.href = "/scala-openai-client/" },
      tag("span", "hub-sep")("·"),
      tag("a", "hub-link active")("🦾 AI Super-Tools").asInstanceOf[html.Anchor] tap { a => a.href = "/iron-mcp/" },
      tag("span", "hub-sep")("·"),
      tag("a", "hub-link")("🕸️ Knowledge Map").asInstanceOf[html.Anchor] tap { a => a.href = "/scala-janusgraph/" },
      tag("span", "hub-sep")("·"),
      tag("a", "hub-link hub-home")("🏠 Hub").asInstanceOf[html.Anchor] tap { a => a.href = "/" }
    )

  private def topBar(screen: Screen): html.Element =
    val back: dom.Node | String = screen.back.fold[dom.Node | String](
      tag("span", "spacer")()
    )(to => link(to, "back-btn")("⬅ Back"))

    tag("header", "top-bar")(
      back,
      tag("h1")(
        tag("span", "header-emoji")(screen.emoji),
        tag("span")(screen.title)
      ),
      tag("span", "spacer")()
    )

  private def tabBar(current: String): html.Element =
    val section = current.takeWhile(_ != '/') match
      case "" | "home" => "home"
      case other       => other

    tag("nav", "tabs-bar")(
      tabs.map: (to, emoji, label) =>
        link(to, if to == section then "tab active" else "tab")(
          tag("span", "tab-emoji")(emoji),
          tag("span", "tab-label")(label)
        )
      *
    )

  extension [T](t: T)
    private inline def tap(f: T => Unit): T =
      f(t)
      t
