package ironmcp
package servercard

import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.laws.{AlgebraicLaws, Coverage, LawSuite, Laws}
import ironmcp.protocol.{Uri as ProtocolUri}
import org.http4s.Uri
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

class ServerCardLawsSuite extends LawSuite:

  // --- 1. isSameOriginHttps partial equivalence relation & userInfo rejection ---

  private val genHostLabel: Gen[String] =
    Gen.oneOf("mcp", "api", "weather", "docs", "sub1")

  private val genDomain: Gen[String] =
    for
      a <- genHostLabel
      b <- Gen.oneOf("example.com", "acme.org", "test.io")
    yield s"$a.$b"

  private def randomCase(s: String): Gen[String] =
    Gen.sequence[List[Char], Char](s.toList.map(c => Gen.oneOf(c.toLower, c.toUpper))).map(_.mkString)

  private val genValidHttpsUri: Gen[Uri] =
    for
      host <- genDomain.flatMap(randomCase)
      port <- Gen.oneOf(None, Some(443), Some(8443))
      path <- Gen.oneOf("/mcp", "/mcp/server-card", "/v1/api", "/")
    yield
      val portStr = port.fold("")(p => s":$p")
      Uri.unsafeFromString(s"https://$host$portStr$path")

  private def genEquivalentHttpsUri(base: Uri): Gen[Uri] =
    val host = base.authority.map(_.host.value).getOrElse("mcp.example.com")
    val port = base.authority.flatMap(_.port)
    for
      casedHost <- randomCase(host)
      altPort <- port match
                   case None | Some(443) => Gen.oneOf(None, Some(443))
                   case other            => Gen.const(other)
      path <- Gen.oneOf("/mcp", "/mcp/server-card", "/other/path?x=1#frag")
    yield
      val portStr = altPort.fold("")(p => s":$p")
      Uri.unsafeFromString(s"https://$casedHost$portStr$path")

  private given Shrink[Uri] = Shrink.shrinkAny

  checkLaws(
    AlgebraicLaws.equivalenceRelation(
      name = "ServerCardClient.isSameOriginHttps (on valid https URIs)",
      gen = genValidHttpsUri,
      genEquivalent = Some(genEquivalentHttpsUri)
    )(ServerCardClient.isSameOriginHttps)
  )

  private def sameOriginSecurityProp(isSame: (Uri, Uri) => Boolean): Prop =
    val genWithUserInfo: Gen[Uri] =
      for
        user <- Gen.oneOf("alice", "user:pass", "evil")
        host <- genDomain
        path <- Gen.oneOf("/mcp", "/mcp/server-card")
      yield Uri.unsafeFromString(s"https://$user@$host$path")

    val genHttpUri: Gen[Uri] =
      genDomain.map(h => Uri.unsafeFromString(s"http://$h/mcp"))

    val genCase: Gen[(String, Uri, Uri, Boolean)] = Gen.oneOf(
      genValidHttpsUri.flatMap(u => genEquivalentHttpsUri(u).map(u2 => ("same-origin-match", u, u2, true))),
      genHttpUri.flatMap(u => Gen.const(("non-https-rejected", u, u, false))),
      genWithUserInfo.flatMap(u =>
        Gen.oneOf(
          Gen.const(("userinfo-rejected", u, u, false)),
          Gen.const(("userinfo-rejected", u, Uri.unsafeFromString(s"https://${u.authority.map(_.host.value).getOrElse("mcp.example.com")}/mcp"), false))
        )
      ),
      genDomain.map(h => ("port-mismatch", Uri.unsafeFromString(s"https://$h:443/mcp"), Uri.unsafeFromString(s"https://$h:8443/mcp"), false)),
      Gen.const(("host-mismatch", Uri.unsafeFromString("https://a.example.com/mcp"), Uri.unsafeFromString("https://b.example.com/mcp"), false))
    )

    forAll(genCase) { case (kind, a, b, expected) =>
      val ab = isSame(a, b)
      val ba = isSame(b, a)
      Laws.tag(kind)(
        Prop(ab == expected && ab == ba) :| s"isSame($a, $b)=$ab, isSame($b, $a)=$ba (expected $expected)"
      )
    }

  propertyWithCoverage(
    "ServerCardClient.isSameOriginHttps rejects non-https, userInfo, port mismatch, and host mismatch",
    Coverage.atLeast("same-origin-match", 0.04),
    Coverage.atLeast("non-https-rejected", 0.04),
    Coverage.atLeast("userinfo-rejected", 0.04),
    Coverage.atLeast("port-mismatch", 0.04),
    Coverage.atLeast("host-mismatch", 0.04)
  ) {
    sameOriginSecurityProp(ServerCardClient.isSameOriginHttps)
  }

  // --- 2. trustedExtensionsInfo origin-isolation ---

  propertyWithCoverage(
    "ServerCardClient.trustedExtensionsInfo returns extensionsInfo iff same-origin HTTPS and present",
    Coverage.atLeast("trusted", 0.06),
    Coverage.atLeast("blocked-origin", 0.15),
    Coverage.atLeast("no-ext-info", 0.08)
  ) {
    val sampleExt = Map(
      ServerCardExtension.EventsExtensionId -> JsonObject("webhooks" -> Json.obj())
    )
    val genCase: Gen[(Uri, Remote, Option[Uri])] =
      for
        src <- Gen.frequency(
                 3 -> genValidHttpsUri,
                 1 -> genDomain.map(h => Uri.unsafeFromString(s"http://$h/mcp/server-card")),
                 1 -> genDomain.map(h => Uri.unsafeFromString(s"https://u:p@$h/mcp/server-card"))
               )
        same     <- Gen.oneOf(true, false)
        hasExt   <- Gen.frequency(3 -> Gen.const(true), 1 -> Gen.const(false))
        target   <- if same && src.scheme.contains(Uri.Scheme.https) && src.authority.forall(_.userInfo.isEmpty) then genEquivalentHttpsUri(src) else genValidHttpsUri
        useResolved <- Gen.oneOf(true, false)
      yield
        val remoteUrl: RemoteUrl = target.renderString.refineUnsafe[RemoteUrlC]
        val extOpt               = Option.when(hasExt)(sampleExt)
        val remote =
          if useResolved then Remote.streamableHttp("https://{tenant}.example.com/mcp", extensionsInfo = extOpt)
          else Remote.streamableHttp(remoteUrl, extensionsInfo = extOpt)
        val resolvedOpt = Option.when(useResolved)(target)
        (src, remote, resolvedOpt)

    forAll(genCase) { case (src, remote, resolvedOpt) =>
      val result    = ServerCardClient.trustedExtensionsInfo(src, remote, resolvedOpt)
      val targetOpt = resolvedOpt.orElse(Uri.fromString(remote.url).toOption)
      val sameOrig  = targetOpt.exists(t => ServerCardClient.isSameOriginHttps(src, t))
      val expected  = if sameOrig then remote.extensionsInfo else None
      val label =
        if remote.extensionsInfo.isEmpty then "no-ext-info"
        else if sameOrig then "trusted"
        else "blocked-origin"
      Laws.tag(label)(
        Prop(result == expected) :| s"trustedExtensionsInfo($src, ${remote.url}, $resolvedOpt) = $result (expected $expected)"
      )
    }
  }

  // --- 3. Remote.resolveUrl authority-hijack rejection ---

  private def resolveUrlSecurityProp(resolve: (Remote, Map[String, String]) => Either[String, String]): Prop =
    val templated = Remote.streamableHttp("https://{tenant}.example.com/mcp")
    val leading   = Remote.streamableHttp("{base_url}/sse")

    val safeLabel: Gen[String] =
      Gen.choose(1, 12).flatMap(n => Gen.listOfN(n, Gen.oneOf(('a' to 'z') ++ ('0' to '9'))).map(_.mkString))

    val genLeadingHijack = Gen.oneOf(
      genDomain.map(h => ("leading-hijack", leading, Map("base_url" -> s"https://user@$h"), false)),
      genDomain.map(h => ("leading-hijack", leading, Map("base_url" -> s"https://$h?x=1"), false)),
      Gen.const(("leading-hijack", leading, Map("base_url" -> "javascript:alert(1)"), false))
    )

    val genCase: Gen[(String, Remote, Map[String, String], Boolean)] = Gen.oneOf(
      safeLabel.map(v => ("safe-resolved", templated, Map("tenant" -> v), true)),
      safeLabel.map(v => ("at-rejected", templated, Map("tenant" -> s"evil.com@$v"), false)),
      safeLabel.map(v => ("slash-rejected", templated, Map("tenant" -> s"evil.com/$v"), false)),
      safeLabel.map(v => ("query-rejected", templated, Map("tenant" -> s"evil.com?$v"), false)),
      safeLabel.map(v => ("fragment-rejected", templated, Map("tenant" -> s"evil.com#$v"), false)),
      safeLabel.map(v => ("backslash-rejected", templated, Map("tenant" -> s"evil.com\\$v"), false)),
      genDomain.map(h => ("leading-base-url", leading, Map("base_url" -> s"https://$h"), true)),
      genLeadingHijack
    )

    forAll(genCase) { case (kind, remote, values, expectRight) =>
      val res = resolve(remote, values)
      val ok =
        if expectRight then
          res match
            case Right(url) =>
              Uri.fromString(url).toOption.exists { uri =>
                val hostOk =
                  if (remote.url: String).contains(".example.com") then
                    uri.authority.exists(a => a.host.value.endsWith(".example.com") && a.userInfo.isEmpty)
                  else uri.authority.exists(a => a.host.value.nonEmpty && a.userInfo.isEmpty)
                hostOk
              }
            case Left(_) => false
        else res.isLeft
      Laws.tag(kind)(
        Prop(ok) :| s"resolveUrl($kind, $values) = $res (expectRight=$expectRight)"
      )
    }

  propertyWithCoverage(
    "Remote.resolveUrl rejects authority-breaking variable values (@, /, \\, ?, #) and preserves host authority",
    Coverage.hit("safe-resolved", 2),
    Coverage.hit("at-rejected", 2),
    Coverage.hit("slash-rejected", 2),
    Coverage.hit("query-rejected", 2),
    Coverage.hit("fragment-rejected", 2),
    Coverage.hit("leading-base-url", 2)
  ) {
    resolveUrlSecurityProp((r, vals) => r.resolveUrl(vals))
  }

  // --- 4. ServerCardRoutes.etagMatches & splitEntityTags ---

  private val genOpaqueTag: Gen[String] =
    val tagChar = Gen.frequency(
      5 -> Gen.alphaNumChar,
      2 -> Gen.oneOf('-', '_', '.', ':'),
      2 -> Gen.const(',')
    )
    Gen.choose(1, 16).flatMap(n => Gen.listOfN(n, tagChar).map(cs => s""""${cs.mkString}""""))

  private def etagQuotedCommaProp(matches: (String, String) => Boolean): Prop =
    val genCommaTag: Gen[String] =
      for
        a <- Gen.choose(1, 6).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))
        b <- Gen.choose(1, 6).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))
      yield s""""$a,$b""""

    forAll(genCommaTag, genOpaqueTag) { (commaTag, otherTag) =>
      val header = s"$otherTag, $commaTag"
      val firstHalf = commaTag.substring(0, commaTag.indexOf(',')) + "\""
      val hasComma  = commaTag.contains(',')
      Prop.classify(hasComma, "quoted-comma")(
        Prop(
          matches(commaTag, commaTag) &&
            matches(s"W/$commaTag", commaTag) &&
            matches(commaTag, s"W/$commaTag") &&
            matches("*", commaTag) &&
            matches(header, commaTag) &&
            !matches(commaTag, firstHalf)
        ) :| s"etagMatches failed for commaTag=$commaTag header=$header"
      )
    }

  propertyWithCoverage(
    "ServerCardRoutes.etagMatches satisfies reflexivity, weak-prefix equivalence, wildcard, and quoted-comma preservation",
    Coverage.atLeast("quoted-comma", 0.9)
  ) {
    etagQuotedCommaProp(ServerCardRoutes.etagMatches)
  }

  // --- 5. ServerCard, AiCatalogEntry XOR, and AirUrn domain-reversal bijection ---

  private val genServerName: Gen[ServerName] =
    for
      labels <- Gen.choose(1, 4).flatMap(n => Gen.listOfN(n, Gen.choose(1, 8).flatMap(k => Gen.listOfN(k, Gen.alphaLowerChar).map(_.mkString))))
      srv    <- Gen.choose(1, 12).flatMap(k => Gen.listOfN(k, Gen.oneOf(('a' to 'z') ++ ('0' to '9') ++ Seq('-', '_'))).map(_.mkString))
    yield s"${labels.mkString(".")}/$srv".refineUnsafe[ServerNameC]

  private val genServerCard: Gen[ServerCard] =
    for
      name   <- genServerName
      ver    <- Gen.choose(1, 10).flatMap(k => Gen.listOfN(k, Gen.alphaNumChar).map(_.mkString.refineUnsafe[ServerVersionC]))
      desc   <- Gen.choose(1, 40).flatMap(k => Gen.listOfN(k, Gen.alphaNumChar).map(_.mkString.refineUnsafe[ServerDescriptionC]))
      title  <- Gen.option(Gen.choose(1, 20).flatMap(k => Gen.listOfN(k, Gen.alphaNumChar).map(_.mkString.refineUnsafe[ServerTitleC])))
      hasRem <- Gen.oneOf(true, false)
      dom    <- genDomain
    yield ServerCard(
      name = name,
      version = ver,
      description = desc,
      title = title,
      remotes = Option.when(hasRem)(List(Remote.streamableHttp(s"https://$dom/mcp".refineUnsafe[RemoteUrlC])))
    )

  private given Shrink[ServerCard] = Shrink.shrinkAny

  checkLaws(
    AlgebraicLaws.roundTrip(
      name = "ServerCard JSON",
      gen = genServerCard
    )(
      encode = _.asJson,
      decode = _.as[ServerCard]
    )
  )

  propertyWithCoverage(
    "ServerCard always encodes $schema first and rejects JSON missing $schema",
    Coverage.atLeast("missing-schema-rejected", 0.9)
  ) {
    forAll(genServerCard) { card =>
      val encoded   = card.asJson
      val firstKey  = encoded.asObject.flatMap(_.keys.headOption)
      val without   = encoded.asObject.map(obj => Json.fromJsonObject(obj.remove("$schema"))).getOrElse(Json.Null)
      val rejected  = without.as[ServerCard].isLeft
      Prop.classify(rejected, "missing-schema-rejected")(
        Prop(firstKey.contains("$schema") && rejected) :| s"firstKey=$firstKey, rejected=$rejected"
      )
    }
  }

  propertyWithCoverage(
    "AiCatalogEntry enforces url XOR data for MCP Server Card entries",
    Coverage.atLeast("url-only", 0.08),
    Coverage.atLeast("data-only", 0.08),
    Coverage.atLeast("both-rejected", 0.08),
    Coverage.atLeast("neither-rejected", 0.08)
  ) {
    forAll(genServerCard, Gen.oneOf("url-only", "data-only", "both-rejected", "neither-rejected")) { (card, mode) =>
      val id: ironmcp.protocol.NonEmptyString = "urn:air:example.com:mcp:test"
      val url: ProtocolUri                    = "https://example.com/mcp/server-card"
      val json = mode match
        case "url-only" =>
          AiCatalogEntry.serverCardUrl(id, url).asJson
        case "data-only" =>
          AiCatalogEntry.serverCardInline(id, card).asJson
        case "both-rejected" =>
          Json.obj(
            "identifier" -> Json.fromString(id),
            "type"       -> Json.fromString(ServerCardExtension.MediaType),
            "url"        -> Json.fromString(url),
            "data"       -> card.asJson
          )
        case _ =>
          Json.obj(
            "identifier" -> Json.fromString(id),
            "type"       -> Json.fromString(ServerCardExtension.MediaType)
          )

      val decoded = json.as[AiCatalogEntry]
      val ok = mode match
        case "url-only"  => decoded.exists(e => e.url.isDefined && e.data.isEmpty)
        case "data-only" => decoded.exists(e => e.url.isEmpty && e.data.isDefined)
        case _           => decoded.isLeft
      Laws.tag(mode)(
        Prop(ok) :| s"mode=$mode -> $decoded"
      )
    }
  }

  propertyWithCoverage(
    "AirUrn.fromServerName is a domain-reversal bijection on reverse-DNS ServerNames",
    Coverage.atLeast("multi-label-domain", 0.5)
  ) {
    forAll(genServerName, genServerName) { (n1, n2) =>
      val u1 = AirUrn.fromServerName(n1)
      val u2 = AirUrn.fromServerName(n2)
      val roundTripOk = u1 match
        case Right(urn) =>
          val parts = (urn: String).split(":")
          val back =
            if parts.length == 5 then
              val revDomain = parts(2).split("\\.").reverse.mkString(".")
              s"$revDomain/${parts(4)}"
            else ""
          back == (n1: String)
        case Left(_) => false
      val injective = ((n1: String) != (n2: String)) == (u1 != u2)
      val multiLabel = (n1: String).substring(0, (n1: String).indexOf('/')).contains('.')
      Prop.classify(multiLabel, "multi-label-domain")(
        Prop(roundTripOk && injective) :| s"n1=$n1 -> $u1, n2=$n2 -> $u2"
      )
    }
  }

  // --- Negative controls (broken mutants) ---

  assertLawRejects(
    "negative control: isSameOriginHttps forgetting userInfo check (pre-fix GAP #4) fails security law",
    sameOriginSecurityProp { (a, b) =>
      (a.scheme, b.scheme, a.authority, b.authority) match
        case (Some(s1), Some(s2), Some(a1), Some(a2)) if s1 == Uri.Scheme.https && s2 == Uri.Scheme.https =>
          a1.host.value.equalsIgnoreCase(a2.host.value) && a1.port.getOrElse(443) == a2.port.getOrElse(443)
        case _ => false
    }
  )

  assertLawRejects(
    "negative control: Remote.resolveUrl substituting verbatim without delimiter guard (pre-fix GAP #4) fails hijack law",
    resolveUrlSecurityProp { (remote, values) =>
      val raw = remote.url: String
      val substituted = values.foldLeft(raw) { case (acc, (k, v)) => acc.replace(s"{$k}", v) }
      Right(substituted)
    }
  )

  assertLawRejects(
    "negative control: naive split(',') etagMatches fails quoted-comma law",
    etagQuotedCommaProp { (header, current) =>
      val norm = current.trim.stripPrefix("W/")
      header.split(",").map(_.trim).exists(t => t == "*" || t.stripPrefix("W/") == norm)
    }
  )
