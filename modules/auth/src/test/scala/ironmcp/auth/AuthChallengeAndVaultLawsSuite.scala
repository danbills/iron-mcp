package ironmcp
package auth

import cats.effect.{IO, Ref}
import io.circe.Json
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.laws.*
import ironmcp.protocol.Implementation
import ironmcp.server.McpServer
import org.http4s.*
import org.http4s.implicits.*
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll
import org.typelevel.ci.CIString

import java.nio.charset.StandardCharsets.UTF_8

class AuthChallengeAndVaultLawsSuite extends LawSuite:

  private val tchars: IndexedSeq[Char] =
    (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ Seq('!', '#', '$', '%', '&', '\'', '*', '+', '-', '.', '^', '_', '`', '|', '~')).toIndexedSeq

  private val lowerTchars: IndexedSeq[Char] =
    (('a' to 'z') ++ ('0' to '9') ++ Seq('-', '_', '.')).toIndexedSeq

  private val visibleAsciiChars: IndexedSeq[Char] =
    ('\t' +: (' ' to '~')).toIndexedSeq

  private val genScheme: Gen[String] =
    Gen.choose(1, 14).flatMap(n => Gen.listOfN(n, Gen.oneOf(tchars)).map(_.mkString))

  private val genParamKey: Gen[String] =
    Gen.choose(1, 16).flatMap(n => Gen.listOfN(n, Gen.oneOf(lowerTchars)).map(_.mkString))

  private val genVisibleAscii: Gen[String] =
    Gen.choose(0, 32).flatMap(n =>
      Gen.listOfN(
        n,
        Gen.frequency(
          6 -> Gen.oneOf(visibleAsciiChars),
          2 -> Gen.oneOf('"', '\\', ',', '=', ' ', '\t')
        )
      ).map(_.mkString)
    )

  private val genHostileString: Gen[String] =
    GenUtil.tiered(
      boundary = Gen.oneOf("", "\"", "\\", "\\\"", "\r\n", "\nX-Injected: 1", "\u0000", "\u007f", "\t", "a\"b\\c"),
      nearMiss = Gen.listOfN(12, Gen.oneOf('a', '"', '\\', '\r', '\n', '\t', '\u0000', '\u001f', '\u007f', 'é', ',')).map(_.mkString),
      arbitrary = Gen.asciiStr
    )

  private val genAuthChallenge: Gen[AuthChallenge] =
    for
      scheme <- genScheme
      n      <- Gen.choose(0, 4)
      params <- Gen.listOfN(n, Gen.zip(genParamKey, genVisibleAscii)).map(_.toMap)
    yield AuthChallenge(scheme, params)

  private given Shrink[AuthChallenge] = Shrink.withLazyList[AuthChallenge] { c =>
    val shrinkParams = c.params.keys.to(LazyList).map(k => c.copy(params = c.params - k))
    shrinkParams
  }

  private val genToken68: Gen[String] =
    val alphabet = (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ Seq('-', '.', '_', '~', '+', '/')).toIndexedSeq
    for
      bodyLen <- Gen.choose(1, 40)
      body    <- Gen.listOfN(bodyLen, Gen.oneOf(alphabet)).map(_.mkString)
      eqCount <- Gen.choose(0, 2)
    yield body + ("=" * eqCount)

  // ---------------------------------------------------------------------------
  // AuthChallenge.quote Escaping, CRLF-Freedom, Render/Parse Round-Trip, Totality
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "AuthChallenge.quote is CRLF-free, control-char-free, properly quoted, and round-trips visible ASCII",
    Coverage.hit("has-crlf-or-ctrl"),
    Coverage.hit("has-quote-or-bs"),
    Coverage.hit("visible-roundtrip")
  ) {
    forAll(genHostileString) { s =>
      val q = AuthChallenge.quote(s)
      val bounded = q.length >= 2 && q.head == '"' && q.last == '"'
      val noCtrl  = q.forall(c => c == '\t' || (c >= ' ' && c < 0x7f))
      val inner   = q.substring(1, q.length - 1)
      // Verify valid escape structure: no unescaped '"' and no trailing single '\'
      var idx     = 0
      var validEsc = true
      while idx < inner.length && validEsc do
        inner(idx) match
          case '\\' =>
            if idx + 1 >= inner.length then validEsc = false
            else idx += 2
          case '"' => validEsc = false
          case _   => idx += 1

      val isVisible = s.forall(c => c == '\t' || (c >= ' ' && c < 0x7f))
      val rtOk =
        if isVisible then AuthChallenge.parse(List(s"Bearer p=$q")) == List(AuthChallenge("Bearer", Map("p" -> s)))
        else true

      Prop.classify(!isVisible, "has-crlf-or-ctrl")(
        Prop.classify(s.contains('"') || s.contains('\\'), "has-quote-or-bs")(
          Prop.classify(isVisible, "visible-roundtrip")(
            Prop(bounded && noCtrl && validEsc && rtOk) :| s"s=${s.map(_.toInt)} q=$q"
          )
        )
      )
    }
  }

  checkLaws(
    AlgebraicLaws.roundTrip("AuthChallenge render/parse", genAuthChallenge)(
      _.render,
      rendered =>
        AuthChallenge.parse(List(rendered)) match
          case single :: Nil => Right(single)
          case other         => Left(s"expected single challenge, got $other from $rendered")
    )
  )

  propertyWithCoverage(
    "AuthChallenge.renderAll / parse round-trips lists of valid challenges",
    Coverage.hit("empty-list"),
    Coverage.hit("multi-challenge"),
    Coverage.hit("paramless-challenge")
  ) {
    forAll(Gen.choose(0, 4).flatMap(n => Gen.listOfN(n, genAuthChallenge))) { cs =>
      val rendered = AuthChallenge.renderAll(cs)
      val parsed   = AuthChallenge.parse(List(rendered))
      Prop.classify(cs.isEmpty, "empty-list")(
        Prop.classify(cs.size >= 2, "multi-challenge")(
          Prop.classify(cs.exists(_.params.isEmpty), "paramless-challenge")(
            Prop(parsed == cs) :| s"rendered=$rendered parsed=$parsed expected=$cs"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "AuthChallenge.parse is total on arbitrary malformed inputs",
    Coverage.hit("non-empty-input"),
    Coverage.hit("empty-input")
  ) {
    forAll(Gen.choose(0, 3).flatMap(n => Gen.listOfN(n, genHostileString))) { inputs =>
      val parsed = AuthChallenge.parse(inputs)
      Prop.classify(inputs.exists(_.nonEmpty), "non-empty-input", "empty-input")(
        Prop(parsed.forall(_.scheme.nonEmpty))
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Information-Flow Canary Non-Leakage (AuthError, AuthChallenge, AuthEvent)
  // ---------------------------------------------------------------------------

  private def genErrorWithCanary(canary: String): Gen[(String, AuthError)] =
    Gen.oneOf(
      "invalid_request" -> AuthError.InvalidRequest(s"bad header $canary"),
      "malformed"       -> AuthError.MalformedToken(s"bad jwt $canary"),
      "algorithm"       -> AuthError.UnsupportedAlgorithm(canary),
      "unknown_key"     -> AuthError.UnknownKey(Some(canary)),
      "signature"       -> AuthError.InvalidSignature(s"sig failed $canary"),
      "token_type"      -> AuthError.WrongTokenType(s"typ=$canary"),
      "missing_claim"   -> AuthError.MissingClaim(canary),
      "issuer"          -> AuthError.IssuerMismatch("https://good.example", canary),
      "audience"        -> AuthError.WrongAudience("https://rs.example/mcp", List(canary)),
      "revoked"         -> AuthError.Revoked(s"jti=$canary"),
      "keys_unavail"    -> AuthError.KeysUnavailable(s"upstream $canary"),
      "insuff_scope"    -> AuthError.InsufficientScope(Set("mcp:read"), Set(canary)),
      "dpop_proof"      -> AuthError.InvalidDpopProof(s"proof=$canary"),
      "dpop_nonce"      -> AuthError.UseDpopNonce(s"nonce=$canary")
    )

  propertyWithCoverage(
    "Canary secret in AuthError payloads never leaks into publicDescription, unauthorized/forbidden headers, or response bodies",
    Coverage.hit("keys_unavail"),
    Coverage.hit("dpop_proof"),
    Coverage.hit("invalid_request"),
    Coverage.hit("malformed")
  ) {
    forAll(GenUtil.canarySecret.flatMap(c => genErrorWithCanary(c).map((tag, e) => (c, tag, e)))) { case (canary, tag, err) =>
      val respUnauth = AuthChallenge.unauthorized[IO](
        err,
        "https://rs.example/.well-known/oauth-protected-resource",
        scope = Set("mcp:read"),
        schemes = List("Bearer", "DPoP"),
        dpopAlgs = JwsAlgorithm.asymmetric
      )
      val respForb = AuthChallenge.forbidden[IO](
        Set("mcp:read"),
        "https://rs.example/.well-known/oauth-protected-resource",
        scheme = "Bearer",
        dpopAlgs = JwsAlgorithm.asymmetric,
        additionalSchemes = List("DPoP")
      )
      val (unauthBody, forbBody) = TestRuntime.run(
        for
          ub <- respUnauth.as[String]
          fb <- respForb.as[String]
        yield (ub, fb)
      )
      val unauthHeaders = respUnauth.headers.headers.map(h => s"${h.name}:${h.value}").mkString("\n")
      val forbHeaders   = respForb.headers.headers.map(h => s"${h.name}:${h.value}").mkString("\n")
      val noLeak =
        !err.publicDescription.contains(canary) &&
          !unauthHeaders.contains(canary) &&
          !unauthBody.contains(canary) &&
          !forbHeaders.contains(canary) &&
          !forbBody.contains(canary)
      Prop.classify(true, tag)(
        Prop(noLeak) :| s"canary leaked for $tag: desc=${err.publicDescription}, headers=$unauthHeaders, body=$unauthBody"
      )
    }
  }

  propertyWithCoverage(
    "McpAuthServer responses and AuthEvent audit JSON never leak raw access tokens or DPoP proofs",
    Coverage.hit("bearer-rejected"),
    Coverage.hit("dpop-rejected")
  ) {
    val cfg = McpAuthServer.Config(
      AuthFixtures.resource,
      List(AuthFixtures.issuer),
      AuthPolicy().tool("read_summary", "mcp:read")
    )
    val dummyServer = McpServer[IO](Implementation("test", "1.0.0"))

    forAll(GenUtil.canarySecret, GenUtil.canarySecret, Gen.oneOf(false, true)) { (tokCanary, proofCanary, useDpop) =>
      val rawToken = s"eyJhbGciOiJSUzI1NiJ9.$tokCanary.sig_$tokCanary"
      val rawProof = s"eyJ0eXAiOiJkcG9wK2p3dCJ9.$proofCanary.sig_$proofCanary"
      val (status, respHeaders, respBody, eventsJson) = TestRuntime.run(
        for
          events <- Ref.of[IO, List[AuthEvent]](Nil)
          audit: AuthAudit[IO] = e => events.update(_ :+ e)
          app = McpAuthServer.routes(dummyServer, AuthFixtures.hsValidator, cfg, McpAuthServer.Hooks.audited(audit)).orNotFound
          baseReq = AuthFixtures.mcp("tools/call", Some("read_summary"))
          req =
            if useDpop then
              baseReq.putHeaders(
                Header.Raw(CIString("Authorization"), s"DPoP $rawToken"),
                Header.Raw(Dpop.HeaderName, rawProof)
              )
            else
              baseReq.putHeaders(Header.Raw(CIString("Authorization"), s"Bearer $rawToken"))
          resp <- app.run(req)
          body <- resp.as[String]
          evs  <- events.get
        yield (resp.status, resp.headers.headers.map(_.value).mkString("\n"), body, evs.map(_.asJson.noSpaces).mkString("\n"))
      )
      val clean =
        status == Status.Unauthorized &&
          eventsJson.nonEmpty &&
          !respHeaders.contains(tokCanary) && !respHeaders.contains(proofCanary) &&
          !respBody.contains(tokCanary) && !respBody.contains(proofCanary) &&
          !eventsJson.contains(tokCanary) && !eventsJson.contains(proofCanary)
      Prop.classify(useDpop, "dpop-rejected", "bearer-rejected")(
        Prop(clean) :| s"status=$status headers=$respHeaders body=$respBody events=$eventsJson"
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Dual-Challenge Partitioning & McpAuthServer.presented Rejection Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "Dual-challenge unauthorized/forbidden strip symmetric algs, isolate DPoP errors to DPoP challenge, and omit error on MissingToken",
    Coverage.hit("missing-token"),
    Coverage.hit("dpop-error"),
    Coverage.hit("generic-error"),
    Coverage.hit("included-hs256")
  ) {
    val genErr: Gen[AuthError] = Gen.oneOf(
      AuthError.MissingToken,
      AuthError.InvalidRequest("bad"),
      AuthError.MalformedToken("bad"),
      AuthError.Expired(1L, 2L),
      AuthError.InvalidDpopProof("bad proof"),
      AuthError.UseDpopNonce("need nonce"),
      AuthError.DpopRequired
    )
    val genAlgs: Gen[Set[JwsAlgorithm]] =
      Gen.someOf(JwsAlgorithm.values.toSeq).map(_.toSet)
    val genScopeSet: Gen[Set[String]] =
      Gen.someOf("mcp:read", "mcp:write", "mcp:admin").map(_.toSet)

    forAll(genErr, genAlgs, genScopeSet) { (err, algs, scopes) =>
      val metaUrl = "https://rs.example/.well-known/oauth-protected-resource"
      val resp = AuthChallenge.unauthorized[IO](
        err,
        metaUrl,
        scope = scopes,
        schemes = List("Bearer", "DPoP"),
        dpopAlgs = algs
      )
      val rawHeaders = resp.headers.get(AuthChallenge.HeaderName).toList.flatMap(_.toList.map(_.value))
      val parsed     = AuthChallenge.parse(rawHeaders)
      val bearerOpt  = parsed.find(_.scheme == "Bearer")
      val dpopOpt    = parsed.find(_.scheme == "DPoP")

      val expectedAsym = algs.filter(_.isAsymmetric).map(_.name)
      val isDpopErr = err match
        case AuthError.InvalidDpopProof(_) | AuthError.UseDpopNonce(_) | AuthError.DpopRequired => true
        case _                                                                                  => false

      val bearerOk = bearerOpt.exists { b =>
        b.param("algs").isEmpty &&
          b.param("resource_metadata").contains(metaUrl) &&
          (if err == AuthError.MissingToken || isDpopErr then b.error.isEmpty else b.error.contains(err.code))
      }
      val dpopOk = dpopOpt.exists { d =>
        val algTokens = d.param("algs").fold(Set.empty[String])(_.split(' ').filter(_.nonEmpty).toSet)
        !algTokens.contains("HS256") &&
          algTokens == expectedAsym &&
          d.param("resource_metadata").contains(metaUrl) &&
          (if err == AuthError.MissingToken then d.error.isEmpty else d.error.contains(err.code))
      }

      // Also verify forbidden dual-challenge
      val forb = AuthChallenge.forbidden[IO](scopes, metaUrl, "Bearer", algs, List("DPoP"))
      val forbParsed = AuthChallenge.parse(forb.headers.get(AuthChallenge.HeaderName).toList.flatMap(_.toList.map(_.value)))
      val forbOk = forbParsed.size == 2 &&
        forbParsed.forall(_.param("resource_metadata").contains(metaUrl)) &&
        forbParsed.forall(c => c.scopes == scopes) &&
        forbParsed.find(_.scheme == "Bearer").exists(_.param("algs").isEmpty) &&
        forbParsed.find(_.scheme == "DPoP").exists { d =>
          d.param("algs").fold(Set.empty[String])(_.split(' ').filter(_.nonEmpty).toSet) == expectedAsym
        }

      Prop.classify(err == AuthError.MissingToken, "missing-token")(
        Prop.classify(isDpopErr, "dpop-error")(
          Prop.classify(err != AuthError.MissingToken && !isDpopErr, "generic-error")(
            Prop.classify(algs.contains(JwsAlgorithm.HS256), "included-hs256")(
              Prop(bearerOk && dpopOk && forbOk) :| s"err=$err parsed=$parsed forb=$forbParsed"
            )
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "McpAuthServer.presented rejects query access_token, duplicate Authorization/DPoP headers, invalid token68, and missing DPoP proof",
    Coverage.hit("query-rejected"),
    Coverage.hit("dup-auth-rejected"),
    Coverage.hit("bad-token68-rejected"),
    Coverage.hit("dpop-missing-proof-rejected"),
    Coverage.hit("dpop-dup-proof-rejected"),
    Coverage.hit("valid-bearer"),
    Coverage.hit("valid-dpop")
  ) {
    val genBadChar: Gen[Char] = Gen.oneOf(' ', '\t', ';', '@', '!', '?', ',')
    val genCase: Gen[Int]     = Gen.choose(0, 6)

    forAll(genCase, genToken68, genToken68, genBadChar) { (kind, tok, proof, badChar) =>
      val authHdr = CIString("Authorization")
      kind match
        case 0 =>
          val req = Request[IO](Method.POST, uri"/mcp".withQueryParam("access_token", tok))
          Prop.classify(true, "query-rejected")(Prop(McpAuthServer.presented(req).isLeft))
        case 1 =>
          val req = Request[IO](Method.POST, uri"/mcp", headers = Headers(Header.Raw(authHdr, s"Bearer $tok"), Header.Raw(authHdr, s"Bearer $tok")))
          Prop.classify(true, "dup-auth-rejected")(Prop(McpAuthServer.presented(req).isLeft))
        case 2 =>
          val bad = s"a${tok.take(4)}$badChar${tok.drop(4)}z"
          val req = Request[IO](Method.POST, uri"/mcp", headers = Headers(Header.Raw(authHdr, s"Bearer $bad")))
          Prop.classify(true, "bad-token68-rejected")(Prop(McpAuthServer.presented(req).isLeft))
        case 3 =>
          val req = Request[IO](Method.POST, uri"/mcp", headers = Headers(Header.Raw(authHdr, s"DPoP $tok")))
          Prop.classify(true, "dpop-missing-proof-rejected")(
            Prop(McpAuthServer.presented(req).left.exists(_.isInstanceOf[AuthError.InvalidDpopProof]))
          )
        case 4 =>
          val req = Request[IO](
            Method.POST,
            uri"/mcp",
            headers = Headers(Header.Raw(authHdr, s"DPoP $tok"), Header.Raw(Dpop.HeaderName, proof), Header.Raw(Dpop.HeaderName, proof))
          )
          Prop.classify(true, "dpop-dup-proof-rejected")(
            Prop(McpAuthServer.presented(req).left.exists(_.isInstanceOf[AuthError.InvalidDpopProof]))
          )
        case 5 =>
          val req = Request[IO](Method.POST, uri"/mcp", headers = Headers(Header.Raw(authHdr, s"Bearer $tok")))
          Prop.classify(true, "valid-bearer")(
            Prop(McpAuthServer.presented(req) == Right(Some(McpAuthServer.Presented.Bearer(tok))))
          )
        case _ =>
          val req = Request[IO](Method.POST, uri"/mcp", headers = Headers(Header.Raw(authHdr, s"DPoP $tok"), Header.Raw(Dpop.HeaderName, proof)))
          Prop.classify(true, "valid-dpop")(
            Prop(McpAuthServer.presented(req) == Right(Some(McpAuthServer.Presented.Dpop(tok, proof))))
          )
    }
  }

  // ---------------------------------------------------------------------------
  // Owner.key & TokenVault Slot Injectivity + AES-GCM Isolation ([GAP #2])
  // ---------------------------------------------------------------------------

  private val genKeyPart: Gen[String] =
    GenUtil.tiered(
      boundary = Gen.oneOf("", " ", "\u0000", ":", "1:a", "a b", "a\u0000b", "https://idp.example"),
      nearMiss = Gen.listOfN(6, Gen.oneOf('a', 'b', ' ', '\u0000', ':', '0', '1', '2')).map(_.mkString),
      arbitrary = Gen.alphaNumStr.map(_.take(12))
    )

  private val genSlotPair: Gen[((Owner, String), (Owner, String))] =
    val genOwner: Gen[Owner] = Gen.zip(genKeyPart, genKeyPart).map(Owner.apply)
    val collisionAttempts: Gen[((Owner, String), (Owner, String))] = Gen.oneOf(
      ((Owner("a", "b c"), "p"), (Owner("a b", "c"), "p")),
      ((Owner("a", "b\u0000c"), "d"), (Owner("a", "b"), "c\u0000d")),
      ((Owner("a\u0000b", "c"), "d"), (Owner("a", "b\u0000c"), "d")),
      ((Owner("1:a", "b"), "c"), (Owner("1", "a:1:b"), "c")),
      ((Owner("", "a"), "b"), (Owner("a", ""), "b")),
      ((Owner("i", "alice"), "gh"), (Owner("i", "bob"), "gh"))
    )
    val sameOwnerDiffProvider: Gen[((Owner, String), (Owner, String))] =
      for
        o  <- genOwner
        p1 <- genKeyPart
        p2 <- genKeyPart
      yield ((o, p1), (o, if p2 == p1 then p1 + "_2" else p2))
    Gen.frequency(
      3 -> collisionAttempts,
      3 -> sameOwnerDiffProvider,
      4 -> Gen.zip(Gen.zip(genOwner, genKeyPart), Gen.zip(genOwner, genKeyPart))
    )

  propertyWithCoverage(
    "Owner.key and TokenVault.slot are strictly injective (immune to whitespace, NUL, and colon-prefix collisions)",
    Coverage.hit("distinct-owners"),
    Coverage.hit("same-owner-diff-provider"),
    Coverage.hit("whitespace-or-nul")
  ) {
    forAll(genSlotPair) { case ((o1, p1), (o2, p2)) =>
      val ownerInj = (o1 == o2) || (o1.key != o2.key)
      val slotInj  = ((o1, p1) == (o2, p2)) || (TokenVault.slot(o1, p1) != TokenVault.slot(o2, p2))
      val hasDelim = List(o1.issuer, o1.subject, p1, o2.issuer, o2.subject, p2).exists(s => s.contains(' ') || s.contains('\u0000') || s.contains(':'))
      Prop.classify(o1 != o2, "distinct-owners")(
        Prop.classify(o1 == o2 && p1 != p2, "same-owner-diff-provider")(
          Prop.classify(hasDelim, "whitespace-or-nul")(
            Prop(ownerInj && slotInj) :| s"collision: ($o1, $p1) vs ($o2, $p2)"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "TokenVault.encrypted round-trips, removes, isolates cross-tenant AAD (incl. delimiter collisions), rejects wrong keys, and hides secrets in toString",
    Coverage.hit("cross-tenant-rejected"),
    Coverage.hit("wrong-key-rejected"),
    Coverage.hit("bad-key-length-rejected")
  ) {
    val genKey32: Gen[Array[Byte]] = Gen.listOfN(32, Gen.choose(0, 255).map(_.toByte)).map(_.toArray)
    val genBadKeyLen: Gen[Int]     = Gen.oneOf(0, 1, 16, 31, 33, 64)

    forAll(genSlotPair.suchThat((a, b) => a != b), genKey32, genKey32, genBadKeyLen, GenUtil.canarySecret, GenUtil.canarySecret) {
      case (((o1, p1), (o2, p2)), key1, key2Raw, badLen, accSecret, refSecret) =>
        val key2 =
          if java.util.Arrays.equals(key1, key2Raw) then
            val copy = key2Raw.clone()
            copy(0) = (copy(0) ^ 0x01).toByte
            copy
          else key2Raw
        val token = StoredToken(accSecret, Some(refSecret), Some(12345L), Set("repo:read"))

        val (badKeyRejected, toStringSafe, rawHidesSecrets, rtOk, crossTenantFailed, wrongKeyFailed, removedOk) = TestRuntime.run(
          for
            store <- SecretStore.inMemory[IO]
            badRes = TokenVault.encrypted[IO](store, new Array[Byte](badLen)).isLeft
            v1    <- IO.fromEither(TokenVault.encrypted[IO](store, key1).left.map(new IllegalArgumentException(_)))
            v2    <- IO.fromEither(TokenVault.encrypted[IO](store, key2).left.map(new IllegalArgumentException(_)))
            _     <- v1.put(o1, p1, token)
            raw   <- store.get(TokenVault.slot(o1, p1)).map(_.getOrElse(Array.emptyByteArray))
            got1  <- v1.get(o1, p1)
            // Copy raw ciphertext into (o2, p2)'s slot and verify AAD rejects decryption
            _     <- store.put(TokenVault.slot(o2, p2), raw)
            moved <- v1.get(o2, p2).attempt
            // Try reading (o1, p1) with a different 32-byte key
            wrong <- v2.get(o1, p1).attempt
            _     <- v1.remove(o1, p1)
            after <- v1.get(o1, p1)
          yield (
            badRes,
            !token.toString.contains(accSecret) && !token.toString.contains(refSecret),
            raw.nonEmpty && !new String(raw, UTF_8).contains(accSecret) && !new String(raw, UTF_8).contains(refSecret),
            got1.contains(token),
            moved.isLeft,
            wrong.isLeft,
            after.isEmpty
          )
        )
        Prop.classify(crossTenantFailed, "cross-tenant-rejected")(
          Prop.classify(wrongKeyFailed, "wrong-key-rejected")(
            Prop.classify(badKeyRejected, "bad-key-length-rejected")(
              Prop(badKeyRejected && toStringSafe && rawHidesSecrets && rtOk && crossTenantFailed && wrongKeyFailed && removedOk)
            )
          )
        )
    }
  }

  // ---------------------------------------------------------------------------
  // DownstreamAuth.admit Invariants
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "DownstreamAuth.admit enforces per-owner cap, expiry pruning, and global MaxPending fail-closed bound",
    Coverage.hit("owner-evicted"),
    Coverage.hit("expired-pruned"),
    Coverage.hit("admitted")
  ) {
    val alice = Owner("https://idp.example", "alice")
    val bob   = Owner("https://idp.example", "bob")
    val carol = Owner("https://idp.example", "carol")
    val genSequence: Gen[(Long, List[(String, Owner, Long)])] =
      for
        now   <- Gen.choose(1000L, 5000L)
        count <- Gen.choose(10, 24)
        items <- Gen.listOfN(
                   count,
                   for
                     owner <- Gen.frequency(7 -> Gen.const(alice), 2 -> Gen.const(bob), 1 -> Gen.const(carol))
                     ttl   <- Gen.oneOf(5L, 10L, 500L, 600L, 700L)
                   yield (owner, ttl)
                 )
      yield (now, items.zipWithIndex.map { case ((o, ttl), idx) => (s"st-$idx", o, ttl) })

    forAll(genSequence) { case (now, steps) =>
      var stateMap      = Map.empty[String, DownstreamAuth.Pending]
      var anyEvicted    = false
      var anyExpired    = false
      var allInvariants = true
      var stepNow       = now

      steps.foreach { case (st, owner, ttl) =>
        val liveBefore = stateMap.filter(_._2.until >= stepNow)
        if liveBefore.size < stateMap.size then anyExpired = true
        if liveBefore.values.count(_.owner == owner) >= DownstreamAuth.MaxPendingPerOwner then anyEvicted = true
        val added = DownstreamAuth.Pending(owner, "v", stepNow + ttl)
        DownstreamAuth.admit(stateMap, st, added, stepNow) match
          case None => allInvariants = false
          case Some(next) =>
            val perOwnerOk = next.values.groupBy(_.owner).forall(_._2.size <= DownstreamAuth.MaxPendingPerOwner)
            val allLive    = next.values.forall(_.until >= stepNow)
            val capOk      = next.size <= DownstreamAuth.MaxPending
            val hasAdded   = next.get(st).contains(added)
            if !(perOwnerOk && allLive && capOk && hasAdded) then allInvariants = false
            stateMap = next
        stepNow += 15L
      }

      Prop.classify(anyEvicted, "owner-evicted")(
        Prop.classify(anyExpired, "expired-pruned")(
          Prop.classify(stateMap.nonEmpty, "admitted")(
            Prop(allInvariants)
          )
        )
      )
    }
  }

  test("DownstreamAuth.admit fails closed when MaxPending live entries exist across other owners"):
    val now  = 1000L
    val full = (0 until DownstreamAuth.MaxPending).map { i =>
      s"s-$i" -> DownstreamAuth.Pending(Owner("https://idp.example", s"u-${i / 4}"), "v", now + 600L)
    }.toMap
    val added = DownstreamAuth.Pending(Owner("https://idp.example", "new-user"), "v", now + 600L)
    assertEquals(DownstreamAuth.admit(full, "overflow", added, now), None)

  // ---------------------------------------------------------------------------
  // ClientMetadataDocument Validation & Auth Method Selection Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "ClientMetadataDocument.validateClientId accepts valid https paths and rejects all forbidden URL shapes",
    Coverage.hit("valid-client-id"),
    Coverage.hit("rejected-non-https"),
    Coverage.hit("rejected-ip-literal"),
    Coverage.hit("rejected-userinfo-or-qf"),
    Coverage.hit("rejected-root-or-dot")
  ) {
    val genHost: Gen[String] =
      for
        sub <- Gen.oneOf("app", "mcp", "client-1", "auth")
        tld <- Gen.oneOf("example.com", "example.org", "dev.test")
      yield s"$sub.$tld"
    val genSegment: Gen[String] =
      Gen.choose(1, 10).flatMap(n => Gen.listOfN(n, Gen.oneOf(('a' to 'z') ++ ('0' to '9') ++ Seq('-', '_'))).map(_.mkString))
    val genValid: Gen[(String, String)] =
      for
        host <- genHost
        segs <- Gen.choose(1, 3).flatMap(n => Gen.listOfN(n, genSegment))
      yield ("valid-client-id", s"https://$host/${segs.mkString("/")}")

    val genInvalid: Gen[(String, String)] = Gen.oneOf(
      genHost.map(h => ("rejected-non-https", s"http://$h/client.json")),
      genHost.map(h => ("rejected-non-https", s"ftp://$h/client.json")),
      Gen.oneOf(
        "https://127.0.0.1/c.json",
        "https://192.168.1.1/c.json",
        "https://0x7f.0.0.1/c.json",
        "https://2130706433/c.json",
        "https://[::1]/c.json",
        "https://[2001:db8::1]/c.json"
      ).map(("rejected-ip-literal", _)),
      genHost.flatMap(h =>
        Gen.oneOf(
          s"https://user:pass@$h/c.json",
          s"https://$h/c.json?a=1",
          s"https://$h/c.json#frag"
        ).map(("rejected-userinfo-or-qf", _))
      ),
      genHost.flatMap(h =>
        Gen.oneOf(
          s"https://$h",
          s"https://$h/",
          s"https://$h/./c.json",
          s"https://$h/a/../c.json",
          s"https://$h/%2e/c.json",
          s"https://$h/a/%2E%2e/c.json"
        ).map(("rejected-root-or-dot", _))
      )
    )

    forAll(Gen.frequency(3 -> genValid, 7 -> genInvalid)) { case (tag, url) =>
      val res = ClientMetadataDocument.validateClientId(url)
      val ok  = if tag == "valid-client-id" then res.isRight else res.isLeft
      Prop.classify(true, tag)(Prop(ok) :| s"tag=$tag url=$url res=$res")
    }
  }

  propertyWithCoverage(
    "ClientMetadataDocument.selectAuthMethod never selects client_secret_* and prefers asymmetric over none",
    Coverage.hit("picked-asymmetric"),
    Coverage.hit("picked-none"),
    Coverage.hit("picked-empty")
  ) {
    val allMethods = List("none", "private_key_jwt", "tls_client_auth", "client_secret_basic", "client_secret_post", "client_secret_jwt", "client_secret_custom")
    val genMethods = Gen.someOf(allMethods).map(_.toList)

    forAll(genMethods, genMethods) { (clientMethods, serverMethods) =>
      val doc = ClientMetadataDocument(
        client_id = "https://client.example/meta.json",
        client_name = "Test",
        redirect_uris = List("https://client.example/cb"),
        token_endpoint_auth_methods_supported = Some(clientMethods)
      )
      val chosen = doc.selectAuthMethod(serverMethods)
      val neverSecret = chosen.forall(m => !ClientMetadataDocument.DisallowedAuthMethods.contains(m) && !m.startsWith("client_secret_"))
      val allowedCommon = clientMethods.filter(m => !ClientMetadataDocument.isDisallowedAuthMethod(m) && serverMethods.contains(m))
      val prefersNonNone =
        if allowedCommon.exists(_ != "none") then chosen.exists(_ != "none")
        else if allowedCommon.contains("none") then chosen.contains("none")
        else chosen.isEmpty
      Prop.classify(chosen.exists(_ != "none"), "picked-asymmetric")(
        Prop.classify(chosen.contains("none"), "picked-none")(
          Prop.classify(chosen.isEmpty, "picked-empty")(
            Prop(neverSecret && prefersNonNone) :| s"client=$clientMethods server=$serverMethods chosen=$chosen"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "ClientMetadataDocument.validatePublicJwks rejects oct keys and any private JWK parameter while accepting public keys",
    Coverage.hit("valid-public-jwks"),
    Coverage.hit("rejected-oct"),
    Coverage.hit("rejected-private-param")
  ) {
    val privateParams = List("d", "p", "q", "dp", "dq", "qi", "oth", "k")
    val validPubJwk   = Jwk.fromPublicKey(AuthFixtures.ec.getPublic, Some("k1"), Some(JwsAlgorithm.ES256)).fold(e => fail(e), _.asJson)

    val genCase: Gen[(String, Json)] = Gen.oneOf(
      Gen.const("valid-public-jwks" -> Json.obj("keys" -> Json.arr(validPubJwk))),
      Gen.oneOf("oct", "OCT", "Oct").map(kty =>
        "rejected-oct" -> Json.obj("keys" -> Json.arr(Json.obj("kty" -> kty.asJson, "kid" -> "s1".asJson)))
      ),
      Gen.oneOf(privateParams).map { p =>
        val poisoned = validPubJwk.asObject.map(_.add(p, "secret".asJson)).map(Json.fromJsonObject).getOrElse(Json.obj(p -> "secret".asJson))
        "rejected-private-param" -> Json.obj("keys" -> Json.arr(poisoned))
      }
    )

    forAll(genCase) { case (tag, jwks) =>
      val res = ClientMetadataDocument.validatePublicJwks(jwks)
      val ok  = if tag == "valid-public-jwks" then res.isRight else res.isLeft
      Prop.classify(true, tag)(Prop(ok) :| s"tag=$tag res=$res")
    }
  }

  // ---------------------------------------------------------------------------
  // Negative Controls (Broken Mutants Must Be Rejected)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant: space/NUL-delimited TokenVault slot (GAP #2 regression) is rejected by injectivity law",
    forAll(genSlotPair) { case ((o1, p1), (o2, p2)) =>
      def buggySlot(o: Owner, p: String) = s"${o.issuer} ${o.subject}\u0000$p"
      Prop(((o1, p1) == (o2, p2)) || (buggySlot(o1, p1) != buggySlot(o2, p2)))
    }
  )

  assertLawRejects(
    "mutant: AuthChallenge.quote without CRLF stripping is rejected",
    forAll(genHostileString) { s =>
      val buggy = "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
      Prop(buggy.forall(c => c == '\t' || (c >= ' ' && c < 0x7f)))
    }
  )

  assertLawRejects(
    "mutant: publicDescription echoing AuthError detail is rejected by canary non-leakage law",
    forAll(GenUtil.canarySecret) { canary =>
      val err = AuthError.MalformedToken(s"bad token $canary")
      Prop(!err.description.contains(canary))
    }
  )
