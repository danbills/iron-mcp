package ironmcp
package apps

import cats.effect.IO
import io.circe.{Decoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.laws.{AlgebraicLaws, Coverage, GenUtil, LawSuite, Laws, TestRuntime}
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{McpException, McpTool}
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

class AppsLawsSuite extends LawSuite:

  // --- 1. UiPermissions.++ commutative idempotent monoid (bounded join-semilattice) ---

  private val genUiPermissions: Gen[UiPermissions] =
    val req = Some(JsonObject.empty)
    for
      cam <- Gen.oneOf(true, false)
      mic <- Gen.oneOf(true, false)
      geo <- Gen.oneOf(true, false)
      clp <- Gen.oneOf(true, false)
    yield UiPermissions(
      camera = if cam then req else None,
      microphone = if mic then req else None,
      geolocation = if geo then req else None,
      clipboardWrite = if clp then req else None
    )

  private val allPerms: UiPermissions =
    UiPermissions.camera ++ UiPermissions.microphone ++ UiPermissions.geolocation ++ UiPermissions.clipboardWrite

  private given Shrink[UiPermissions] = Shrink.shrinkAny

  checkLaws(
    AlgebraicLaws.boundedJoinSemilattice(
      name = "UiPermissions.++",
      gen = genUiPermissions,
      bottom = UiPermissions(),
      top = allPerms
    )(_ ++ _)
  )

  // --- 2. UiEntrypoint JSON round-trip (preserving intentional nulls) ---

  private val genExtraJson: Gen[Json] =
    Gen.oneOf(
      Gen.const(Json.Null),
      Gen.oneOf(true, false).map(Json.fromBoolean),
      Gen.choose(-100, 100).map(Json.fromInt),
      Gen.alphaNumStr.map(Json.fromString),
      Gen.const(Json.obj("nested" -> Json.Null, "k" -> Json.fromString("v")))
    )

  private val genEntrypointExtra: Gen[JsonObject] =
    for
      n <- Gen.choose(1, 4)
      pairs <- Gen.listOfN(
                 n,
                 for
                   k <- Gen.choose(1, 8).flatMap(m => Gen.listOfN(m, Gen.alphaLowerChar).map(_.mkString)).suchThat(_ != "type")
                   v <- genExtraJson
                 yield k -> v
               )
    yield JsonObject.fromIterable(pairs)

  private val genUiEntrypoint: Gen[(String, UiEntrypoint)] =
    val customType = Gen.choose(1, 10).flatMap(n => Gen.listOfN(n, Gen.alphaLowerChar).map(_.mkString))
      .suchThat(s => s != "global" && s != "thread")
      .map(_.refineUnsafe[Not[Empty]])

    Gen.oneOf(
      Gen.const("global" -> UiEntrypoint.Global),
      Gen.const("thread" -> UiEntrypoint.Thread),
      customType.map(t => "custom-plain" -> UiEntrypoint.Custom(t)),
      for
        t     <- Gen.oneOf(Gen.const("global".refineUnsafe[Not[Empty]]), Gen.const("thread".refineUnsafe[Not[Empty]]), customType)
        extra <- genEntrypointExtra
        withNull = extra.add("explicitNull", Json.Null)
      yield "custom-with-null" -> UiEntrypoint.Custom(t, withNull)
    )

  propertyWithCoverage(
    "UiEntrypoint round-trips through JSON and preserves intentional null extra fields",
    Coverage.atLeast("global", 0.08),
    Coverage.atLeast("thread", 0.08),
    Coverage.atLeast("custom-plain", 0.08),
    Coverage.atLeast("custom-with-null", 0.08)
  ) {
    forAll(genUiEntrypoint) { case (kind, ep) =>
      val encoded = ep.asJson
      val decoded = encoded.as[UiEntrypoint]
      val nullPreserved = ep match
        case UiEntrypoint.Custom(_, extra) if extra("explicitNull").contains(Json.Null) =>
          encoded.asObject.flatMap(_("explicitNull")).contains(Json.Null)
        case _ => true
      Laws.tag(kind)(
        Prop(decoded == Right(ep) && nullPreserved) :| s"ep=$ep encoded=$encoded decoded=$decoded"
      )
    }
  }

  // --- 3. withUi / withVisibility / withEntrypoints meta commutativity ---

  final case class EmptyArgs() derives Decoder, JsonSchemaOf

  private val genUiUri: Gen[UiUri] =
    Gen.choose(1, 12)
      .flatMap(n => Gen.listOfN(n, Gen.alphaLowerChar).map(cs => s"ui://${cs.mkString}/index.html".refineUnsafe[UiUriC]))

  private val genVisList: Gen[List[Visibility]] =
    Gen.oneOf(
      List(Visibility.Model),
      List(Visibility.App),
      List(Visibility.Model, Visibility.App),
      List(Visibility.App, Visibility.Model)
    )

  private val genEpList: Gen[List[UiEntrypoint]] =
    Gen.nonEmptyListOf(genUiEntrypoint.map(_._2)).map(_.take(3))

  propertyWithCoverage(
    "withUi, withVisibility, and withEntrypoints commute across all 6 orderings and preserve unrelated _meta keys",
    Coverage.atLeast("with-existing-meta", 0.25)
  ) {
    forAll(genUiUri, genVisList, genEpList, Gen.oneOf(true, false)) { (uri, vis, eps, hasExisting) =>
      val baseTool = McpTool[EmptyArgs]("demo", "Demo tool.")(_ => IO.pure("ok"))
      val unrelatedKey: MetaKey = "com.example/unrelated"
      val tool =
        if hasExisting then
          baseTool.copy(definition = baseTool.definition.copy(_meta = Some(Map(unrelatedKey -> Json.fromString("keep")))))
        else baseTool

      def applyUi(t: McpTool[IO]): McpTool[IO]  = t.withUi(uri)
      def applyVis(t: McpTool[IO]): McpTool[IO] = t.withVisibility(vis.head, vis.tail*)
      def applyEps(t: McpTool[IO]): McpTool[IO] = t.withEntrypoints(eps.head, eps.tail*)

      val ops = List(applyUi, applyVis, applyEps)
      val metas = ops.permutations.toList.map { perm =>
        val result = perm.foldLeft(tool)((t, f) => f(t))
        result.definition._meta
      }

      // Normalize JsonObject key order via Map equality on `_meta` and `_meta.ui`
      def normalize(m: Option[MetaObject]): Option[Map[String, Json]] =
        m.map(_.map { case (k, v) =>
          (k: String) -> v.asObject.fold(v)(obj => Json.fromFields(obj.toList.sortBy(_._1)))
        })

      val normalized = metas.map(normalize)
      val allEqual   = normalized.distinct.size == 1
      val keptUnrelated = !hasExisting || metas.head.exists(_.get(unrelatedKey).contains(Json.fromString("keep")))
      val legacyMatches = metas.head.exists { m =>
        val fromUi = m.get(McpApps.UiKey).flatMap(_.hcursor.get[String]("resourceUri").toOption)
        val legacy = m.get(McpApps.LegacyResourceUriKey).flatMap(_.asString)
        fromUi.contains(uri: String) && legacy.contains(uri: String)
      }

      Prop.classify(hasExisting, "with-existing-meta")(
        Prop(allEqual && keptUnrelated && legacyMatches) :|
          s"commutativity failed: distinct=${normalized.distinct.size}, keptUnrelated=$keptUnrelated, legacyMatches=$legacyMatches"
      )
    }
  }

  // --- 4. McpApps.clientSupports case/quote/whitespace invariance ---

  private def randomCase(s: String): Gen[String] =
    Gen.sequence[List[Char], Char](s.toList.map(c => Gen.oneOf(c.toLower, c.toUpper))).map(_.mkString)

  private val genWs: Gen[String] =
    Gen.oneOf("", " ", "  ", "\t", " \t")

  propertyWithCoverage(
    "McpApps.clientSupports is invariant to case, quotes, whitespace, and extra MIME parameters",
    Coverage.atLeast("supported-quoted", 0.1),
    Coverage.atLeast("supported-unquoted", 0.1),
    Coverage.atLeast("unsupported", 0.1)
  ) {
    val genSupported: Gen[(String, ClientCapabilities, Boolean)] =
      for
        media   <- randomCase("text/html")
        profKey <- randomCase("profile")
        profVal <- randomCase("mcp-app")
        quoted  <- Gen.oneOf(true, false)
        ws1     <- genWs
        ws2     <- genWs
        ws3     <- genWs
        ws4     <- genWs
        extra   <- Gen.oneOf("", "; charset=utf-8", "; foo=bar")
        valStr   = if quoted then s"\"$profVal\"" else profVal
        mime     = s"$ws1$media$ws2;$ws3$profKey=$valStr$ws4$extra"
      yield
        val caps = ClientCapabilities(
          extensions = Some(Map(McpApps.ExtensionId -> JsonObject("mimeTypes" -> Json.arr(Json.fromString("text/plain"), Json.fromString(mime)))))
        )
        (if quoted then "supported-quoted" else "supported-unquoted", caps, true)

    val genUnsupported: Gen[(String, ClientCapabilities, Boolean)] =
      Gen.oneOf(
        ClientCapabilities(),
        ClientCapabilities(extensions = Some(Map(McpApps.ExtensionId -> JsonObject.empty))),
        ClientCapabilities(extensions = Some(Map(McpApps.ExtensionId -> JsonObject("mimeTypes" -> Json.arr(Json.fromString("text/html")))))),
        ClientCapabilities(extensions = Some(Map(McpApps.ExtensionId -> JsonObject("mimeTypes" -> Json.arr(Json.fromString("text/plain;profile=mcp-app")))))),
        ClientCapabilities(extensions = Some(Map(McpApps.ExtensionId -> JsonObject("mimeTypes" -> Json.arr(Json.fromString("text/html;profile=other"))))))
      ).map(c => ("unsupported", c, false))

    forAll(Gen.frequency(2 -> genSupported, 1 -> genUnsupported)) { case (kind, caps, expected) =>
      Laws.tag(kind)(
        Prop(McpApps.clientSupports(caps) == expected) :| s"clientSupports($caps) != $expected"
      )
    }
  }

  // --- 5. UiResources list-vs-read consistency ---

  propertyWithCoverage(
    "UiResources lists and reads identical URIs, mimeType, _meta, and HTML, and rejects unknown URIs with resourceNotFound",
    Coverage.atLeast("non-empty-views", 0.5),
    Coverage.atLeast("with-meta", 0.3)
  ) {
    val genView: Gen[UiResource] =
      for
        uri   <- genUiUri
        name  <- Gen.choose(1, 10).flatMap(n => Gen.listOfN(n, Gen.alphaLowerChar).map(_.mkString.refineUnsafe[Not[Empty]]))
        html  <- Gen.alphaNumStr.map(s => s"<html><body>$s</body></html>")
        perms <- genUiPermissions
        hasMeta <- Gen.oneOf(true, false)
        meta = if hasMeta then UiResourceMeta(permissions = Some(perms), prefersBorder = Some(true)) else UiResourceMeta()
      yield UiResource(uri = uri, name = name, html = html, meta = meta)

    forAll(Gen.choose(0, 6).flatMap(n => Gen.listOfN(n, genView)).map(_.distinctBy(_.uri: String)), genUiUri) { (views, probeUri) =>
      val provider = UiResources[IO](views)
      val metaReq  = RequestMeta(LatestProtocolVersion, ClientCapabilities(), None)
      val listed   = TestRuntime.run(provider.list(ListResourcesParams(metaReq)))

      val listMatches = listed.resources.map(_.uri: String) == views.map(_.uri: String) &&
        listed.cacheScope == CacheScope.`public`

      val readEachOk = listed.resources.zip(views).forall { case (res, view) =>
        TestRuntime.run(provider.read(ReadResourceParams(res.uri, metaReq))) match
          case ReadResourceResult(List(ResourceContents.Text(u, text, mime, meta)), _, scope, _, _) =>
            (u: String) == (view.uri: String) &&
              text == view.html &&
              mime == Some(McpApps.MimeType) &&
              mime == res.mimeType &&
              meta == res._meta &&
              scope == CacheScope.`public`
          case _ => false
      }

      val unknownUriStr = s"${probeUri: String}/missing"
      val unknownCheck =
        if views.exists(v => (v.uri: String) == unknownUriStr) then true
        else
          TestRuntime.run(provider.read(ReadResourceParams(unknownUriStr.assume, metaReq)).attempt) match
            case Left(McpException(err)) => err.isResourceNotFound
            case _                       => false

      Prop.classify(views.nonEmpty, "non-empty-views")(
        Prop.classify(listed.resources.exists(_._meta.isDefined), "with-meta")(
          Prop(listMatches && readEachOk && unknownCheck) :|
            s"UiResources consistency failed: listMatches=$listMatches readEachOk=$readEachOk unknownCheck=$unknownCheck"
        )
      )
    }
  }

  // --- 6. UiHtml.escape / escapeStyle XSS-breakout laws ---

  private val CloseScriptPattern = "(?i)</script".r
  private val CloseStylePattern  = "(?i)</style".r

  private val genXssScript: Gen[String] =
    val token = Gen.oneOf(
      randomCase("</script"),
      randomCase("</script>"),
      Gen.const("<!--"),
      Gen.const("<!-->"),
      Gen.const("$0"),
      Gen.const("$1"),
      Gen.const("$$"),
      Gen.const("\\"),
      Gen.const("\\\\"),
      Gen.const("<</script/script>"),
      Gen.asciiPrintableStr
    )
    GenUtil.tiered(
      boundary = Gen.oneOf("</script>", "</SCRIPT>", "</ScRiPt>", "<!--", "$0$1\\</script><!--"),
      nearMiss = Gen.choose(1, 6).flatMap(n => Gen.listOfN(n, token).map(_.mkString)),
      arbitrary = Gen.asciiPrintableStr
    )

  private val genXssStyle: Gen[String] =
    val token = Gen.oneOf(
      randomCase("</style"),
      randomCase("</style>"),
      Gen.const("$0"),
      Gen.const("$1"),
      Gen.const("$$"),
      Gen.const("\\"),
      Gen.asciiPrintableStr
    )
    GenUtil.tiered(
      boundary = Gen.oneOf("</style>", "</STYLE>", "</StYlE>", "$0\\</style>"),
      nearMiss = Gen.choose(1, 6).flatMap(n => Gen.listOfN(n, token).map(_.mkString)),
      arbitrary = Gen.asciiPrintableStr
    )

  private def scriptEscapeProp(escapeFn: String => String): Prop =
    forAll(genXssScript) { s =>
      val escaped = escapeFn(s)
      val hadClose = CloseScriptPattern.findFirstIn(s).isDefined
      val hadComment = s.contains("<!--")
      val hadDollarOrSlash = s.contains('$') || s.contains('\\')
      val safe = CloseScriptPattern.findFirstIn(escaped).isEmpty && !escaped.contains("<!--")
      val template = s"<html><body>${UiHtml.ScriptSlot}</body></html>"
      val inlined  = UiHtml.inlineScript(template, s)
      val inlinedSafe =
        inlined.startsWith("<html><body><script>\n") &&
          inlined.endsWith("\n</script></body></html>") &&
          CloseScriptPattern.findFirstIn(inlined.stripPrefix("<html><body><script>\n").stripSuffix("\n</script></body></html>")).isEmpty

      Prop.classify(hadClose, "has-close-script")(
        Prop.classify(hadComment, "has-html-comment")(
          Prop.classify(hadDollarOrSlash, "has-dollar-backslash")(
            Prop(safe && inlinedSafe) :| s"XSS breakout in script escape: in='$s' out='$escaped'"
          )
        )
      )
    }

  propertyWithCoverage(
    "UiHtml.escape and inlineScript prevent </script> and <!-- breakout and handle $/$\\ safely",
    Coverage.atLeast("has-close-script", 0.25),
    Coverage.atLeast("has-html-comment", 0.08),
    Coverage.atLeast("has-dollar-backslash", 0.15)
  ) {
    scriptEscapeProp(UiHtml.escape)
  }

  private def styleEscapeProp(escapeFn: String => String): Prop =
    forAll(genXssStyle) { s =>
      val escaped  = escapeFn(s)
      val hadClose = CloseStylePattern.findFirstIn(s).isDefined
      val hadMeta  = s.contains('$') || s.contains('\\')
      val safe     = CloseStylePattern.findFirstIn(escaped).isEmpty
      val template = s"<html><head>${UiHtml.StyleSlot}</head></html>"
      val inlined  = UiHtml.inlineStyle(template, s)
      val inner    = inlined.stripPrefix("<html><head><style>\n").stripSuffix("\n</style></head></html>")
      val inlinedSafe =
        inlined.startsWith("<html><head><style>\n") &&
          inlined.endsWith("\n</style></head></html>") &&
          CloseStylePattern.findFirstIn(inner).isEmpty

      Prop.classify(hadClose, "has-close-style")(
        Prop.classify(hadMeta, "has-dollar-backslash")(
          Prop(safe && inlinedSafe) :| s"XSS breakout in style escape: in='$s' out='$escaped'"
        )
      )
    }

  propertyWithCoverage(
    "UiHtml.escapeStyle and inlineStyle prevent </style> breakout and handle $/$\\ safely",
    Coverage.atLeast("has-close-style", 0.25),
    Coverage.atLeast("has-dollar-backslash", 0.15)
  ) {
    styleEscapeProp(UiHtml.escapeStyle)
  }

  // --- Negative controls (broken mutants) ---

  assertLawRejects(
    "negative control: case-sensitive script escape fails XSS-breakout law on mixed-case </ScRiPt",
    scriptEscapeProp(s => s.replace("</script", "<\\/script").replace("<!--", "<\\!--"))
  )

  assertLawRejects(
    "negative control: style escape ignoring case fails XSS-breakout law on mixed-case </StYlE",
    styleEscapeProp(s => s.replace("</style", "<\\/style"))
  )

  assertLawRejects(
    "negative control: UiPermissions combiner dropping right operand fails commutativity",
    forAll(genUiPermissions, genUiPermissions)((a, b) => Prop((a: UiPermissions) == (b: UiPermissions)))
  )
