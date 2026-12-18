package ironmcp
package apps

import cats.effect.IO
import io.circe.{Decoder, Json, JsonObject, parser}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.client.*
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import ironmcp.transport.Wire
import munit.CatsEffectSuite

class AppsSuite extends CatsEffectSuite:

  final case class NoArgs(dummy: Option[String]) derives Decoder, JsonSchemaOf

  private val view = UiResource("ui://demo/view.html", "Demo View", "<html><body>hi</body></html>", meta = UiResourceMeta(csp = Some(UiCsp(connectDomains = Some(List("https://api.example.com")))), permissions = Some(UiPermissions.microphone ++ UiPermissions.clipboardWrite), prefersBorder = Some(true)))

  private val server = McpServer[IO](
    Implementation("apps", "0"),
    tools = Some(
      ToolSet.of(
        McpTool[NoArgs]("show", "Shows the view.")(_ => IO.pure("shown")).withUi("ui://demo/view.html"),
        McpTool[NoArgs]("refresh", "View-only refresh.")(_ => IO.pure("refreshed")).withUi("ui://demo/view.html", Visibility.App),
        McpTool[NoArgs]("poll", "Polled by the View.")(_ => IO.pure("stats")).withVisibility(Visibility.App)
      )
    ),
    resources = Some(UiResources.of[IO](view))
  )

  private def client = McpClient[IO](ClientTransport.inProcess(server))

  test("tools/list carries _meta.ui and the legacy ui/resourceUri mirror"):
    client.flatMap(_.listTools()).map { result =>
      val json = parser.parse(Wire.json(result.asJson)).fold(fail("tools/list is not JSON", _), identity)
      val tools = json.hcursor.downField("tools").as[List[Json]].fold(fail("no tools", _), identity)
      val show  = tools.head.hcursor.downField("_meta")
      assertEquals(show.downField("ui").get[String]("resourceUri"), Right("ui://demo/view.html"))
      assert(show.downField("ui").downField("visibility").failed, "no visibility means the host default")
      assertEquals(show.get[String]("ui/resourceUri"), Right("ui://demo/view.html"))
      assertEquals(tools(1).hcursor.downField("_meta").downField("ui").get[List[String]]("visibility"), Right(List("app")))
      val poll = tools(2).hcursor.downField("_meta")
      assertEquals(poll.downField("ui").focus, Some(Json.obj("visibility" -> Json.arr(Json.fromString("app")))))
      assert(poll.downField("ui/resourceUri").failed, "no View, so no legacy URI either")
    }

  test("the View is listed and read as text/html;profile=mcp-app, with its _meta.ui"):
    for
      c        <- client
      listed   <- c.listResources()
      read     <- c.readResource("ui://demo/view.html")
    yield
      assertEquals(listed.resources.map(_.mimeType.map(m => m: String)), List(Some("text/html;profile=mcp-app")))
      read match
        case r: ReadResourceResult =>
          r.contents match
            case List(ResourceContents.Text(_, html, mime, meta)) =>
              assertEquals(html, "<html><body>hi</body></html>")
              assertEquals(mime.map(m => m: String), Some("text/html;profile=mcp-app"))
              val ui = meta.flatMap(_.get(McpApps.UiKey)).getOrElse(fail("the View has no _meta.ui"))
              assertEquals(ui.hcursor.downField("csp").get[List[String]]("connectDomains"), Right(List("https://api.example.com")))
              assertEquals(ui.hcursor.get[Boolean]("prefersBorder"), Right(true))
              assertEquals(ui.hcursor.downField("permissions").focus, Some(Json.obj("microphone" -> Json.obj(), "clipboardWrite" -> Json.obj())))
            case other => fail(s"unexpected $other")
        case other => fail(s"unexpected $other")

  test("an unknown ui:// URI is -32002"):
    client.flatMap(_.readResource("ui://demo/missing.html")).attempt.map {
      case Left(McpClientError.Rpc(error)) => assertEquals(error.code.code, -32002)
      case other                           => fail(s"unexpected $other")
    }

  test("a View URI must use the ui:// scheme with a non-empty path"):
    assert(compileErrors("""val bad: UiUri = "https://example.com/view.html"""").nonEmpty)
    assert(compileErrors("""val bare: UiUri = "ui://"""").nonEmpty)
    assert("ui://".refineOption[UiUriC].isEmpty)
    assert("ui://demo/view.html".refineOption[UiUriC].isDefined)
    assert(io.circe.parser.decode[UiToolMeta]("""{"resourceUri":"ui://"}""").isLeft)
    assert(io.circe.parser.decode[UiToolMeta]("""{"resourceUri":"https://example.com/v"}""").isLeft)
    assertEquals(
      io.circe.parser.decode[UiToolMeta]("""{"resourceUri":"ui://demo/view.html"}"""),
      Right(UiToolMeta(resourceUri = Some("ui://demo/view.html")))
    )

  test("UiCsp domains and UiResourceMeta.domain reject empty strings on decode"):
    import io.circe.parser.decode
    assert(decode[UiCsp]("""{"connectDomains":[""]}""").isLeft)
    assert(decode[UiCsp]("""{"resourceDomains":["https://cdn.example",""]}""").isLeft)
    assert(decode[UiCsp]("""{"frameDomains":[""]}""").isLeft)
    assert(decode[UiCsp]("""{"baseUriDomains":[""]}""").isLeft)
    assert(decode[UiResourceMeta]("""{"domain":""}""").isLeft)
    assertEquals(
      decode[UiResourceMeta]("""{"domain":"app.example.com","csp":{"connectDomains":["https://api.example.com"]}}"""),
      Right(UiResourceMeta(csp = Some(UiCsp(connectDomains = Some(List("https://api.example.com")))), domain = Some("app.example.com")))
    )

  test("clientSupports reads the extension's mimeTypes"):
    val apps = ClientCapabilities(extensions = Some(Map(McpApps.ExtensionId -> JsonObject("mimeTypes" -> Json.arr(Json.fromString("text/html;profile=mcp-app"))))))
    assert(McpApps.clientSupports(apps))
    assert(!McpApps.clientSupports(ClientCapabilities.none))
    assert(!McpApps.clientSupports(ClientCapabilities(extensions = Some(Map(McpApps.ExtensionId -> JsonObject.empty)))))

  test("media types with parameters are valid MimeTypes; malformed ones are not"):
    assert("text/html;profile=mcp-app".refineOption[MimeTypeC].isDefined)
    assert("text/plain; charset=\"utf-8\"".refineOption[MimeTypeC].isDefined)
    assert("text/html;".refineOption[MimeTypeC].isEmpty)
    assert("html".refineOption[MimeTypeC].isEmpty)

  test("UiHtml inlines a script at the slot, else before </body>, and escapes what would end it"):
    val script = """var s = "</script><!-- x"; var t = "</SCRIPT>"; var cost = "$1";"""
    val slotted = UiHtml.inlineScript(s"<html><body><div id=app></div>${UiHtml.ScriptSlot}<p>after</p></body></html>", script)
    assert(slotted.contains("<div id=app></div><script>\n"), slotted)
    assert(slotted.contains("</script><p>after</p>"), slotted)
    assert(slotted.contains("""var s = "<\/script><\!-- x"; var t = "<\/SCRIPT>"; var cost = "$1";"""), slotted)
    assertEquals(slotted.split("</script>", -1).length, 2, "exactly one closing tag")
    val bodied = UiHtml.inlineScript("<html><BODY><p>x</p></BODY></html>", "go()")
    assertEquals(bodied, "<html><BODY><p>x</p><script>\ngo()\n</script>\n</BODY></html>")

  test("UiHtml inlines styles at the slot, else before </head>, and escapes what would end them"):
    val css = """a::after { content: "</style>$1"; } /* </STYLE> */"""
    val slotted = UiHtml.inlineStyle(s"<html><head><title>t</title>${UiHtml.StyleSlot}</head><body></body></html>", css)
    assert(slotted.contains("""<title>t</title><style>
a::after { content: "<\/style>$1"; } /* <\/STYLE> */
</style></head>"""), slotted)
    assertEquals(slotted.split("</style>", -1).length, 2, "exactly one closing tag")
    assertEquals(UiHtml.inlineStyle("<html><HEAD></HEAD></html>", "p{}"), "<html><HEAD><style>\np{}\n</style>\n</HEAD></html>")
    assertEquals(UiHtml.inlineStyle("<p>x</p>", "p{}"), "<style>\np{}\n</style>\n<p>x</p>")

  test("ResourceProvider.all lists every provider's resources and reads from the one that knows the URI"):
    val videos = new ResourceProvider[IO]:
      def list(params: ListResourcesParams): IO[ListResourcesResult] =
        IO.pure(ListResourcesResult(List(Resource(uri = "videos://bunny", name = "video-bunny")), 1000L, CacheScope.`private`))
      def read(params: ReadResourceParams): IO[ReadResourceResult | InputRequiredResult] =
        if params.uri == "videos://bunny" then IO.pure(ReadResourceResult(List(ResourceContents.Text(params.uri, "mp4")), 1000L, CacheScope.`private`))
        else IO.raiseError(McpException.resourceNotFound(params.uri))
    val both   = McpServer[IO](Implementation("apps", "0"), resources = Some(ResourceProvider.all(UiResources.of[IO](view), videos)))
    for
      c       <- McpClient[IO](ClientTransport.inProcess(both))
      listed  <- c.listResources()
      ui      <- c.readResource("ui://demo/view.html")
      video   <- c.readResource("videos://bunny")
      missing <- c.readResource("videos://nope").attempt
    yield
      assertEquals(listed.resources.map(r => r.uri: String), List("ui://demo/view.html", "videos://bunny"))
      assertEquals(listed.ttlMs: Long, 1000L)
      assertEquals(listed.cacheScope, CacheScope.`private`)
      assert(ui.isInstanceOf[ReadResourceResult] && video.isInstanceOf[ReadResourceResult])
      missing match
        case Left(McpClientError.Rpc(error)) => assertEquals(error.code.code, -32002)
        case other                           => fail(s"unexpected $other")

  test("Visibility, UiToolMeta, UiCsp, UiResourceMeta codecs and defaults, and UiHtml fallback"):
    import io.circe.parser.decode
    import io.circe.syntax.*
    assertEquals(decode[Visibility]("\"model\""), Right(Visibility.Model))
    assertEquals(decode[Visibility]("\"app\""), Right(Visibility.App))
    assert(decode[Visibility]("\"other\"").isLeft)

    val tm = UiToolMeta()
    assertEquals(tm.asJson, Json.obj())
    assertEquals(decode[UiToolMeta](tm.asJson.noSpaces), Right(tm))
    assertEquals(UiToolMeta(resourceUri = Some("ui://demo/view.html")).asJson, Json.obj("resourceUri" -> "ui://demo/view.html".asJson))

    val csp = UiCsp()
    assertEquals(csp.asJson, Json.obj())
    assertEquals(decode[UiCsp](csp.asJson.noSpaces), Right(csp))
    assertEquals(UiCsp(connectDomains = Some(List("https://a.example"))).asJson, Json.obj("connectDomains" -> List("https://a.example").asJson))

    val perms = UiPermissions()
    assertEquals(perms.asJson, Json.obj())
    assertEquals(decode[UiPermissions](perms.asJson.noSpaces), Right(perms))
    val customPerm = UiPermissions(camera = Some(JsonObject("mode" -> Json.Null)))
    assertEquals(customPerm.asJson, Json.obj("camera" -> Json.obj("mode" -> Json.Null)))
    assertEquals(customPerm.asJson.as[UiPermissions], Right(customPerm))

    val rm = UiResourceMeta()
    assertEquals(rm.asJson, Json.obj())
    assertEquals(decode[UiResourceMeta](rm.asJson.noSpaces), Right(rm))
    assertEquals(
      UiResourceMeta(csp = Some(UiCsp(connectDomains = Some(List("https://a.example")))), prefersBorder = Some(true)).asJson,
      Json.obj("csp" -> Json.obj("connectDomains" -> List("https://a.example").asJson), "prefersBorder" -> true.asJson)
    )

    val res = UiResource("ui://a/b.html", "ab", "<p>hi</p>")
    assertEquals(res.meta, UiResourceMeta())

    val noBody = UiHtml.inlineScript("<p>hi</p>", "console.log(1)")
    assertEquals(noBody, "<p>hi</p>\n<script>\nconsole.log(1)\n</script>")

  test("withUi and withVisibility merge into existing _meta.ui regardless of chaining order"):
    val base = McpTool[NoArgs]("t", "desc")(_ => IO.pure("ok"))
    val uiThenVis = base.withUi("ui://demo/view.html").withVisibility(Visibility.App)
    val visThenUi = base.withVisibility(Visibility.App).withUi("ui://demo/view.html")
    val customMeta = base.copy(definition = base.definition.copy(_meta = Some(Map(McpApps.UiKey -> Json.obj("custom" -> true.asJson)))))
      .withUi("ui://demo/view.html")
      .withVisibility(Visibility.Model)

    for t <- List(uiThenVis, visThenUi) do
      val meta = t.definition._meta.getOrElse(fail("missing _meta"))
      val ui   = meta.get(McpApps.UiKey).getOrElse(fail("missing _meta.ui"))
      assertEquals(ui.hcursor.get[String]("resourceUri"), Right("ui://demo/view.html"))
      assertEquals(ui.hcursor.get[List[String]]("visibility"), Right(List("app")))
      assertEquals(meta.get(McpApps.LegacyResourceUriKey), Some(Json.fromString("ui://demo/view.html")))

    val customUi = customMeta.definition._meta.flatMap(_.get(McpApps.UiKey)).getOrElse(fail("missing custom _meta.ui"))
    assertEquals(customUi.hcursor.get[Boolean]("custom"), Right(true))
    assertEquals(customUi.hcursor.get[String]("resourceUri"), Right("ui://demo/view.html"))
    assertEquals(customUi.hcursor.get[List[String]]("visibility"), Right(List("model")))

  test("clientSupports normalizes media-type whitespace, case, and quoted parameter values"):
    def capsWith(mimeTypes: String*) =
      ClientCapabilities(extensions = Some(Map(McpApps.ExtensionId -> JsonObject("mimeTypes" -> Json.arr(mimeTypes.map(Json.fromString)*)))))
    assert(McpApps.clientSupports(capsWith("text/html; profile=mcp-app")))
    assert(McpApps.clientSupports(capsWith("TEXT/HTML ; PROFILE = mcp-app")))
    assert(McpApps.clientSupports(capsWith("text/html; profile=\"mcp-app\"")))
    assert(McpApps.clientSupports(capsWith("text/html; charset=utf-8; profile=mcp-app")))
    assert(!McpApps.clientSupports(capsWith("text/html")))
    assert(!McpApps.clientSupports(capsWith("text/plain; profile=mcp-app")))
    assert(!McpApps.clientSupports(capsWith("text/html; profile=other")))

  test("UiEntrypoint and UiToolMeta.entrypoints round-trip typed objects, preserve unknown/null fields, and reject malformed entries"):
    import io.circe.parser.decode
    assertEquals(UiEntrypoint.Global.asJson, Json.obj("type" -> "global".asJson))
    assertEquals(UiEntrypoint.Thread.asJson, Json.obj("type" -> "thread".asJson))
    assertEquals(decode[UiEntrypoint]("""{"type":"global"}"""), Right(UiEntrypoint.Global))
    assertEquals(decode[UiEntrypoint]("""{"type":"thread"}"""), Right(UiEntrypoint.Thread))

    val custom = UiEntrypoint.Custom(
      "com.example/custom",
      JsonObject("someFutureField" -> Json.arr("a".asJson), "keepNull" -> Json.Null)
    )
    val customJson = custom.asJson
    assertEquals(
      customJson,
      Json.obj("type" -> "com.example/custom".asJson, "someFutureField" -> Json.arr("a".asJson), "keepNull" -> Json.Null)
    )
    assertEquals(decode[UiEntrypoint](customJson.noSpaces), Right(custom))

    val globalWithExtra = """{"type":"global","extra":1}"""
    assertEquals(
      decode[UiEntrypoint](globalWithExtra),
      Right(UiEntrypoint.Custom("global", JsonObject("extra" -> 1.asJson)))
    )

    assert(decode[UiEntrypoint]("\"global\"").isLeft)
    assert(decode[UiEntrypoint]("{}").isLeft)
    assert(decode[UiEntrypoint]("""{"type":7}""").isLeft)
    assert(decode[UiEntrypoint]("""{"type":""}""").isLeft)
    assert(decode[UiEntrypoint]("null").isLeft)

    val meta = UiToolMeta(
      resourceUri = Some("ui://mail/inbox.html"),
      visibility = Some(List(Visibility.App)),
      entrypoints = Some(List(UiEntrypoint.Global, UiEntrypoint.Thread, custom))
    )
    val metaJson = meta.asJson
    assertEquals(metaJson.hcursor.get[List[UiEntrypoint]]("entrypoints"), Right(List(UiEntrypoint.Global, UiEntrypoint.Thread, custom)))
    assertEquals(decode[UiToolMeta](metaJson.noSpaces), Right(meta))
    assert(UiToolMeta(resourceUri = Some("ui://mail/inbox.html")).asJson.hcursor.downField("entrypoints").failed)

  test("withEntrypoints chains in any order with withUi and withVisibility and appears in tools/list"):
    val base = McpTool[NoArgs]("inbox", "Opens the inbox.")(_ => IO.pure("ok"))
    val uiFirst = base
      .withUi("ui://mail/inbox.html", Visibility.App)
      .withEntrypoints(UiEntrypoint.Global, UiEntrypoint.Thread, UiEntrypoint.Global)
    val epFirst = base
      .withEntrypoints(UiEntrypoint.Global, UiEntrypoint.Thread)
      .withUi("ui://mail/inbox.html")
      .withVisibility(Visibility.App)

    for t <- List(uiFirst, epFirst) do
      val meta = t.definition._meta.getOrElse(fail("missing _meta"))
      val ui   = meta.get(McpApps.UiKey).getOrElse(fail("missing _meta.ui"))
      assertEquals(ui.hcursor.get[String]("resourceUri"), Right("ui://mail/inbox.html"))
      assertEquals(ui.hcursor.get[List[String]]("visibility"), Right(List("app")))
      assertEquals(
        ui.hcursor.downField("entrypoints").focus,
        Some(Json.arr(Json.obj("type" -> "global".asJson), Json.obj("type" -> "thread".asJson)))
      )
      assertEquals(meta.get(McpApps.LegacyResourceUriKey), Some(Json.fromString("ui://mail/inbox.html")))

    val epServer = McpServer[IO](Implementation("apps", "0"), tools = Some(ToolSet.of(uiFirst)))
    McpClient[IO](ClientTransport.inProcess(epServer)).flatMap(_.listTools()).map { result =>
      val json  = parser.parse(Wire.json(result.asJson)).fold(fail("tools/list is not JSON", _), identity)
      val tools = json.hcursor.downField("tools").as[List[Json]].fold(fail("no tools", _), identity)
      val ui    = tools.head.hcursor.downField("_meta").downField("ui")
      assertEquals(
        ui.downField("entrypoints").focus,
        Some(Json.arr(Json.obj("type" -> "global".asJson), Json.obj("type" -> "thread".asJson)))
      )
    }

  test("DisplayMode and UiResourceMeta availableDisplayModes/preferredDisplayMode round-trip and appear in resources/list and resources/read"):
    import io.circe.parser.decode
    assertEquals(DisplayMode.`inline`.asJson, Json.fromString("inline"))
    assertEquals(DisplayMode.fullscreen.asJson, Json.fromString("fullscreen"))
    assertEquals(DisplayMode.pip.asJson, Json.fromString("pip"))
    assertEquals(decode[DisplayMode]("\"inline\""), Right(DisplayMode.`inline`))
    assertEquals(decode[DisplayMode]("\"fullscreen\""), Right(DisplayMode.fullscreen))
    assertEquals(decode[DisplayMode]("\"pip\""), Right(DisplayMode.pip))
    assert(decode[DisplayMode]("\"split\"").isLeft)

    val rm = UiResourceMeta(
      prefersBorder = Some(false),
      availableDisplayModes = Some(List(DisplayMode.`inline`, DisplayMode.fullscreen, DisplayMode.pip)),
      preferredDisplayMode = Some(DisplayMode.fullscreen)
    )
    val rmJson = rm.asJson
    assertEquals(
      rmJson,
      Json.obj(
        "prefersBorder"         -> false.asJson,
        "availableDisplayModes" -> Json.arr("inline".asJson, "fullscreen".asJson, "pip".asJson),
        "preferredDisplayMode"  -> "fullscreen".asJson
      )
    )
    assertEquals(decode[UiResourceMeta](rmJson.noSpaces), Right(rm))
    assert(UiResourceMeta().asJson.hcursor.downField("availableDisplayModes").failed)
    assert(UiResourceMeta().asJson.hcursor.downField("preferredDisplayMode").failed)

    val modalView = UiResource("ui://demo/map.html", "Map View", "<html>map</html>", meta = rm)
    val srv       = McpServer[IO](Implementation("apps", "0"), resources = Some(UiResources.of[IO](modalView)))
    for
      c      <- McpClient[IO](ClientTransport.inProcess(srv))
      listed <- c.listResources()
      read   <- c.readResource("ui://demo/map.html")
    yield
      val listUi = listed.resources.head._meta.flatMap(_.get(McpApps.UiKey)).getOrElse(fail("missing list _meta.ui"))
      assertEquals(listUi.hcursor.get[List[String]]("availableDisplayModes"), Right(List("inline", "fullscreen", "pip")))
      assertEquals(listUi.hcursor.get[String]("preferredDisplayMode"), Right("fullscreen"))
      read match
        case r: ReadResourceResult =>
          r.contents match
            case List(ResourceContents.Text(_, _, _, meta)) =>
              val readUi = meta.flatMap(_.get(McpApps.UiKey)).getOrElse(fail("missing read _meta.ui"))
              assertEquals(readUi.hcursor.get[List[String]]("availableDisplayModes"), Right(List("inline", "fullscreen", "pip")))
              assertEquals(readUi.hcursor.get[String]("preferredDisplayMode"), Right("fullscreen"))
            case other => fail(s"unexpected $other")
        case other => fail(s"unexpected $other")
