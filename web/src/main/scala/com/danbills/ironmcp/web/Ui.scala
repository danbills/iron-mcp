package com.danbills.ironmcp.web

import scala.scalajs.js
import scala.scalajs.js.DynamicImplicits.number2dynamic

import org.scalajs.dom
import org.scalajs.dom.html

object Ui:

  def tag(name: String, cls: String = "")(kids: (dom.Node | String)*): html.Element =
    val element = dom.document.createElement(name).asInstanceOf[html.Element]
    if cls.nonEmpty then element.className = cls
    kids.foreach:
      case text: String   => element.appendChild(dom.document.createTextNode(text))
      case node: dom.Node => element.appendChild(node)
    element

  def div(cls: String = "")(kids: (dom.Node | String)*): html.Element = tag("div", cls)(kids*)

  def link(to: String, cls: String)(kids: (dom.Node | String)*): html.Element =
    val a = tag("a", cls)(kids*)
    a.setAttribute("href", s"#$to")
    a

  def button(cls: String, onTap: () => Unit)(kids: (dom.Node | String)*): html.Element =
    val b = tag("button", cls)(kids*)
    b.setAttribute("type", "button")
    b.addEventListener("click", (_: dom.Event) =>
      SoundEffects.clang(520, 0.06)
      onTap()
    )
    b

  def codeBlock(code: String, lang: String = "scala"): html.Element =
    val pre = tag("pre", s"code-box $lang")()
    val c = tag("code")(code)
    pre.appendChild(c)
    pre

  def badge(text: String, cls: String = "badge"): html.Element =
    tag("span", s"badge $cls")(text)

/** Synthesizes cyberpunk anvil / forge sounds using Web Audio API. */
object SoundEffects:
  private var ctx: js.Dynamic = null

  private def getContext(): js.Dynamic =
    if ctx == null then
      val audioCtx = js.Dynamic.global.AudioContext
      val webkitCtx = js.Dynamic.global.webkitAudioContext
      if !js.isUndefined(audioCtx) then ctx = js.Dynamic.newInstance(audioCtx)()
      else if !js.isUndefined(webkitCtx) then ctx = js.Dynamic.newInstance(webkitCtx)()
    ctx

  def clang(freq: Double = 520, duration: Double = 0.08): Unit =
    try
      val c = getContext()
      if c != null then
        val osc = c.createOscillator()
        val gain = c.createGain()
        osc.frequency.value = freq
        osc.`type` = "triangle"
        gain.gain.setValueAtTime(0.09, c.currentTime)
        gain.gain.exponentialRampToValueAtTime(0.001, c.currentTime + duration)
        osc.connect(gain)
        gain.connect(c.destination)
        osc.start()
        osc.stop(c.currentTime + duration)
    catch
      case _: Throwable => ()

  def powerUp(): Unit =
    clang(220, 0.08)
    dom.window.setTimeout(() => clang(440, 0.08), 80)
    dom.window.setTimeout(() => clang(880, 0.15), 160)

/** Manages quest checklist state persisted in localStorage. */
object Progress:
  private val key = "dan_iron_mcp_quests_done"

  def isDone(id: String): Boolean =
    val list = load()
    list.contains(id)

  def toggle(id: String): Boolean =
    val current = load()
    val updated = if current.contains(id) then current - id else current + id
    save(updated)
    if updated.contains(id) then SoundEffects.powerUp()
    updated.contains(id)

  def doneCount: Int = load().size

  private def load(): Set[String] =
    val stored = dom.window.localStorage.getItem(key)
    if stored == null || stored.isEmpty then Set.empty
    else stored.split(",").filter(_.nonEmpty).toSet

  private def save(items: Set[String]): Unit =
    dom.window.localStorage.setItem(key, items.mkString(","))
