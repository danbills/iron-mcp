package ironmcp
package auth

import cats.effect.{IO, Ref}
import io.circe.{Decoder, Json, JsonObject, parser}
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.Implementation
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.client.Client
import org.http4s.implicits.*
import org.typelevel.ci.CIString

import scala.concurrent.duration.*

class DpopSuite extends CatsEffectSuite:
  import AuthFixtures.*

  private val htu = audience
  private val settings = Dpop.Settings()

  private def rawProof(key: Dpop.Key, claims: JsonObject, typ: String = Dpop.ProofType, jwk: Json = Json.Null): IO[String] =
    // A hand-built proof, to break one rule at a time.
    key.proof[IO]("POST", htu, Some("tok")).map { good =>
      val parts   = Jwt.parse(good).fold(e => fail(e.toString), identity)
      val payload = parts.payload.asObject.getOrElse(fail("the payload is not an object")).deepMerge(claims)
      val header  = parts.header.add("typ", typ.asJson).add("jwk", if jwk.isNull then key.jwk.asJson else jwk)
      // Re-sign with a throwaway key only when the jwk is replaced; otherwise the
      // signature would not verify and hide the rule under test.
      header -> payload
    }.flatMap { (header, payload) =>
      IO(Jwt.sign(JwsAlgorithm.ES256, ecPrivate(key), header, Json.fromJsonObject(payload)))
    }

  // The tests sign with the key's private half through this backdoor-free route:
  // they generate their own key pair and wrap it.
  private lazy val pair = AuthFixtures.ec
  private lazy val key: Dpop.Key = Dpop.Key.of(pair, JwsAlgorithm.ES256).fold(e => fail(e.toString), identity)
  private def ecPrivate(k: Dpop.Key) = { val _ = k; pair.getPrivate }

  private def now = System.currentTimeMillis() / 1000

  test("a fresh proof passes and names the key's thumbprint"):
    key.proof[IO]("POST", htu, Some("tok")).map { p =>
      assertEquals(Dpop.check(p, "POST", htu, Some("tok"), now, settings).map(_.thumbprint), Right(key.thumbprint))
    }

  test("each rule of RFC 9449 §4.3 refuses a proof that breaks it"):
    def refused(p: String, htm: String = "POST", url: String = htu, token: Option[String] = Some("tok")) =
      assert(Dpop.check(p, htm, url, token, now, settings).isLeft, p)
    for
      good    <- key.proof[IO]("POST", htu, Some("tok"))
      typ     <- rawProof(key, JsonObject.empty, typ = "JWT")
      old     <- rawProof(key, JsonObject("iat" -> (now - 3600).asJson))
      future  <- rawProof(key, JsonObject("iat" -> (now + 3600).asJson))
      noJti   <- rawProof(key, JsonObject("jti" -> Json.Null))
      priv    <- rawProof(key, JsonObject.empty, jwk = key.jwk.copy(d = Some("AAAA")).asJson)
      other   <- Dpop.Key.generate[IO]
      swapped <- rawProof(key, JsonObject.empty, jwk = other.jwk.asJson)
    yield
      refused(good, htm = "GET")
      refused(good, url = "http://localhost:5309/other")
      refused(good, token = Some("another-token"))
      refused(typ)
      refused(old)
      refused(future)
      refused(noJti)
      refused(priv)
      refused(swapped) // the jwk does not match the signing key
      assert(Dpop.check(good, "POST", "HTTP://LOCALHOST:5309/mcp?x=1", Some("tok"), now, settings).isRight, "htu compares normalized, without query")

  test("a proof is good once"):
    for
      cache <- ReplayCache.inMemory[IO]()
      p     <- key.proof[IO]("POST", htu, Some("tok"))
      first <- Dpop.verify(p, "POST", htu, Some("tok"), now, settings, cache)
      again <- Dpop.verify(p, "POST", htu, Some("tok"), now, settings, cache)
    yield
      assert(first.isRight)
      assertEquals(again.left.map(_.kind), Left("dpop_proof"))

  final case class NoArgs(dummy: Option[String]) derives Decoder, JsonSchemaOf

  private val tool = McpTool[NoArgs]("read_summary", "Reads.")(_ => IO.pure("summary")).requires("mcp:read")

  private def server(policy: DpopPolicy) =
    val config = McpAuthServer.Config(resource, List(issuer), AuthPolicy.fromTools(tool), dpop = policy)
    McpAuthServer.routes(McpServer[IO](Implementation("s", "1"), tools = Some(ToolSet.of(tool))), hsValidator, config).orNotFound

  private def bound(k: Dpop.Key) = hs(claims(scope = "mcp:read", extra = List("cnf" -> Json.obj("jkt" -> k.thumbprint.asJson))))

  private def request(scheme: String, token: String) =
    mcp("tools/call", Some("read_summary"), authorization = Some(s"$scheme $token")).withUri(uri"http://localhost:5309/mcp")

  test("a bound token with its key's proof is served; the client middleware adds the proof"):
    for
      http   <- Dpop.client[IO](Client.fromHttpApp(server(DpopPolicy.Allowed)), key)
      status <- http.run(request("DPoP", bound(key))).use(r => IO.pure(r.status))
    yield assertEquals(status, Status.Ok)

  test("a bound token sent as Bearer is refused: stealing it is not enough"):
    server(DpopPolicy.Allowed).run(request("Bearer", bound(key))).map { r =>
      assertEquals(r.status, Status.Unauthorized)
      assert(challenge(r).nonEmpty)
    }

  test("a stolen bound token with the thief's own key is refused"):
    for
      thief  <- Dpop.Key.generate[IO]
      http   <- Dpop.client[IO](Client.fromHttpApp(server(DpopPolicy.Allowed)), thief)
      result <- http.run(request("DPoP", bound(key))).use(r => r.as[String].map(b => (r.status, b)))
    yield
      assertEquals(result._1, Status.Unauthorized)
      assertEquals(parser.parse(result._2).toOption.flatMap(_.hcursor.get[String]("error").toOption), Some("invalid_dpop_proof"))

  test("a replayed request is refused"):
    val app = server(DpopPolicy.Allowed)
    for
      token <- IO.pure(bound(key))
      proof <- key.proof[IO]("POST", htu, Some(token))
      req    = request("DPoP", token).putHeaders(Header.Raw(Dpop.HeaderName, proof))
      first <- app.run(req)
      again <- app.run(request("DPoP", token).putHeaders(Header.Raw(Dpop.HeaderName, proof)))
    yield
      assertEquals(first.status, Status.Ok)
      assertEquals(again.status, Status.Unauthorized)

  test("DPoP required: an unbound Bearer token is refused with a DPoP challenge, and metadata says so"):
    for
      r    <- server(DpopPolicy.Required).run(request("Bearer", hs(claims(scope = "mcp:read"))))
      meta <- server(DpopPolicy.Required).run(Request[IO](Method.GET, uri"/.well-known/oauth-protected-resource/mcp")).flatMap(_.as[String])
    yield
      assertEquals(r.status, Status.Unauthorized)
      val parsed = AuthChallenge.parse(r.headers.get(CIString("WWW-Authenticate")).toList.flatMap(_.toList.map(_.value)))
      assertEquals(parsed.map(_.scheme), List("DPoP"))
      assert(parsed.head.param("algs").exists(_.contains("ES256")))
      val m = parser.parse(meta).fold(e => fail(e.toString), identity).hcursor
      assertEquals(m.get[Boolean]("dpop_bound_access_tokens_required"), Right(true))
      assert(m.downField("bearer_methods_supported").failed, "bearer_methods_supported must be omitted when DPoP is required")

  test("DPoP allowed: an unbound Bearer token still works, and challenges offer both schemes"):
    for
      ok   <- server(DpopPolicy.Allowed).run(request("Bearer", hs(claims(scope = "mcp:read"))))
      no   <- server(DpopPolicy.Allowed).run(mcp("tools/call", Some("read_summary")))
      meta <- server(DpopPolicy.Allowed).run(Request[IO](Method.GET, uri"/.well-known/oauth-protected-resource/mcp")).flatMap(_.as[String])
    yield
      assertEquals(ok.status, Status.Ok)
      assertEquals(AuthChallenge.parse(no.headers.get(CIString("WWW-Authenticate")).toList.flatMap(_.toList.map(_.value))).map(_.scheme), List("Bearer", "DPoP"))
      val m = parser.parse(meta).fold(e => fail(e.toString), identity).hcursor
      assertEquals(m.get[List[String]]("bearer_methods_supported"), Right(List("header")))

  test("RFC 9449 §4.2/§4.3: proof htu with query or fragment is rejected; trailing slash aligns with ResourceIdentity"):
    for
      withQuery    <- rawProof(key, JsonObject("htu" -> s"$htu?x=1".asJson))
      emptyQuery   <- rawProof(key, JsonObject("htu" -> s"$htu?".asJson))
      withFragment <- rawProof(key, JsonObject("htu" -> s"$htu#sec".asJson))
      emptyFrag    <- rawProof(key, JsonObject("htu" -> s"$htu#".asJson))
      trailing     <- rawProof(key, JsonObject("htu" -> s"$htu/".asJson))
      rootSlash    <- rawProof(key, JsonObject("htu" -> "http://localhost:5309/".asJson))
    yield
      assert(Dpop.check(withQuery, "POST", htu, Some("tok"), now, settings).isLeft, "proof htu with ?query must be rejected")
      assert(Dpop.check(emptyQuery, "POST", htu, Some("tok"), now, settings).isLeft, "proof htu with empty ? must be rejected")
      assert(Dpop.check(withFragment, "POST", htu, Some("tok"), now, settings).isLeft, "proof htu with #fragment must be rejected")
      assert(Dpop.check(emptyFrag, "POST", htu, Some("tok"), now, settings).isLeft, "proof htu with empty # must be rejected")
      assert(Dpop.check(trailing, "POST", htu, Some("tok"), now, settings).isRight, "non-root trailing slash aligns with ResourceIdentity")
      assert(Dpop.check(rootSlash, "POST", "http://localhost:5309", Some("tok"), now, settings).isRight, "root path stays /")

  test("Dpop.client parses WWW-Authenticate properly and caches DPoP-Nonce per origin"):
    for
      seen <- cats.effect.Ref.of[IO, List[(String, Option[String])]](Nil)
      app = HttpApp[IO] { req =>
        val host = req.uri.authority.map(_.renderString).getOrElse("")
        val proofNonce = req.headers.get(Dpop.HeaderName).map(_.head.value).flatMap { p =>
          Jwt.parse(p).toOption.flatMap(_.payload.hcursor.get[String]("nonce").toOption)
        }
        seen.update(_ :+ (host -> proofNonce)) >> {
          if host == "a.localhost" || host == "a.localhost:80" then
            if proofNonce.contains("nonce-a") then IO.pure(Response[IO](Status.Ok))
            else
              IO.pure(
                Response[IO](Status.Unauthorized).putHeaders(
                  Header.Raw(AuthChallenge.HeaderName, """DPoP error="use_dpop_nonce""""),
                  Header.Raw(Dpop.NonceHeader, "nonce-a")
                )
              )
          else if host == "b.localhost" then
            if proofNonce.contains("nonce-b") then IO.pure(Response[IO](Status.Ok))
            else
              IO.pure(
                Response[IO](Status.Unauthorized).putHeaders(
                  Header.Raw(AuthChallenge.HeaderName, """DPoP error="use_dpop_nonce""""),
                  Header.Raw(Dpop.NonceHeader, "nonce-b")
                )
              )
          else
            // False-positive text in error_description on a Bearer challenge must NOT trigger a retry.
            IO.pure(
              Response[IO](Status.Unauthorized).putHeaders(
                Header.Raw(AuthChallenge.HeaderName, """Bearer error="invalid_token", error_description="use_dpop_nonce""""),
                Header.Raw(Dpop.NonceHeader, "nonce-c")
              )
            )
        }
      }
      http <- Dpop.client[IO](Client.fromHttpApp(app), key)
      rA   <- http.run(Request[IO](Method.POST, uri"http://a.localhost/mcp").putHeaders(Header.Raw(CIString("Authorization"), "DPoP tok"))).use(r => IO.pure(r.status))
      rB   <- http.run(Request[IO](Method.POST, uri"http://b.localhost/mcp").putHeaders(Header.Raw(CIString("Authorization"), "DPoP tok"))).use(r => IO.pure(r.status))
      rA2  <- http.run(Request[IO](Method.POST, uri"http://a.localhost:80/mcp").putHeaders(Header.Raw(CIString("Authorization"), "DPoP tok"))).use(r => IO.pure(r.status))
      rC   <- http.run(Request[IO](Method.POST, uri"http://c.localhost/mcp").putHeaders(Header.Raw(CIString("Authorization"), "DPoP tok"))).use(r => IO.pure(r.status))
      log  <- seen.get
    yield
      assertEquals(rA, Status.Ok)
      assertEquals(rB, Status.Ok)
      assertEquals(rA2, Status.Ok)
      assertEquals(rC, Status.Unauthorized)
      // a.localhost: initial None -> retried with nonce-a; b.localhost: initial None (NOT nonce-a!) -> retried with nonce-b;
      // a.localhost:80 reuses cached nonce-a; c.localhost does not retry on Bearer challenge.
      assertEquals(
        log,
        List(
          "a.localhost"    -> None,
          "a.localhost"    -> Some("nonce-a"),
          "b.localhost"    -> None,
          "b.localhost"    -> Some("nonce-b"),
          "a.localhost:80" -> Some("nonce-a"),
          "c.localhost"    -> None
        )
      )

  test("DpopNonce validates key/config, seals URL-safe timestamps, and rejects expired, future, tampered, or mismatched bindings"):
    val rawKey = Array.tabulate[Byte](32)(i => (i * 7 + 3).toByte)
    assert(DpopNonce.fromKey(new Array[Byte](16)).isLeft, "non-32-byte key rejected")
    assert(DpopNonce.fromKey(rawKey, maxAge = 0.seconds).isLeft, "non-positive maxAge rejected")
    assert(DpopNonce.fromKey(rawKey, clockSkew = -(1.second)).isLeft, "negative clockSkew rejected")

    val keyCopy = rawKey.clone()
    val dn = DpopNonce.fromKey(keyCopy, maxAge = 60.seconds, clockSkew = 10.seconds).fold(e => fail(e), identity)
    // Mutating caller's array after construction must not alter the sealed key.
    java.util.Arrays.fill(keyCopy, 0.toByte)

    val t0 = 1_700_000_000L
    val n1 = dn.issueAt(t0)
    val n2 = dn.issueAt(t0)
    assertNotEquals(n1, n2, "each issued nonce uses a fresh IV")
    assert(n1.forall(c => c.isLetterOrDigit || c == '-' || c == '_'), s"nonce must be URL-safe: $n1")

    assertEquals(dn.verifyAt(n1, t0), Right(t0))
    assertEquals(dn.verifyAt(n1, t0 + 60), Right(t0))
    assert(dn.verifyAt(n1, t0 + 61).isLeft, "expired nonce rejected")
    assertEquals(dn.verifyAt(n1, t0 - 10), Right(t0))
    assert(dn.verifyAt(n1, t0 - 11).isLeft, "future nonce beyond skew rejected")

    // Tampered character / wrong key / malformed strings rejected.
    val flipped = (if n1.head == 'A' then "B" else "A") + n1.tail
    assert(dn.verifyAt(flipped, t0).isLeft, "tampered nonce rejected")
    assert(dn.verifyAt("", t0).isLeft)
    assert(dn.verifyAt(n1 + "=", t0).isLeft, "padded base64 rejected")
    val otherKey = DpopNonce.fromKey(Array.fill[Byte](32)(9.toByte)).fold(e => fail(e), identity)
    assert(otherKey.verifyAt(n1, t0).isLeft, "nonce from different key rejected")

    // Optional binding (AEAD AAD) isolates bound and unbound nonces.
    val boundNonce = dn.issueAt(t0, binding = Some("jkt-alice"))
    assertEquals(dn.verifyAt(boundNonce, t0, binding = Some("jkt-alice")), Right(t0))
    assert(dn.verifyAt(boundNonce, t0, binding = Some("jkt-bob")).isLeft, "mismatched binding rejected")
    assert(dn.verifyAt(boundNonce, t0, binding = None).isLeft, "bound nonce rejected when unbound expected")
    assert(dn.verifyAt(n1, t0, binding = Some("jkt-alice")).isLeft, "unbound nonce rejected when bound expected")

  test("Dpop.check enforces DpopNonce and reports UseDpopNonce for missing/expired/tampered nonces"):
    for
      dn     <- DpopNonce.generate[IO](maxAge = 30.seconds, clockSkew = 5.seconds)
      cfg     = Dpop.Settings(nonce = Some(dn))
      t       = now
      goodN   = dn.issueAt(t)
      oldN    = dn.issueAt(t - 120)
      noN    <- key.proof[IO]("POST", htu, Some("tok"), nonce = None)
      okP    <- key.proof[IO]("POST", htu, Some("tok"), nonce = Some(goodN))
      oldP   <- key.proof[IO]("POST", htu, Some("tok"), nonce = Some(oldN))
      badP   <- key.proof[IO]("POST", htu, Some("tok"), nonce = Some("tampered-nonce"))
    yield
      assertEquals(Dpop.check(okP, "POST", htu, Some("tok"), t, cfg).map(_.thumbprint), Right(key.thumbprint))
      assertEquals(Dpop.check(noN, "POST", htu, Some("tok"), t, cfg).left.map(_.code), Left("use_dpop_nonce"))
      assertEquals(Dpop.check(oldP, "POST", htu, Some("tok"), t, cfg).left.map(_.code), Left("use_dpop_nonce"))
      assertEquals(Dpop.check(badP, "POST", htu, Some("tok"), t, cfg).left.map(_.code), Left("use_dpop_nonce"))
      // Wrong key thumbprint fails with invalid_dpop_proof, NOT use_dpop_nonce.
      assertEquals(
        Dpop.check(noN, "POST", htu, Some("tok"), t, cfg, expectedThumbprint = Some("different-jkt")).left.map(_.code),
        Left("invalid_dpop_proof")
      )

  test("McpAuthServer with stateless DpopNonce challenges 401 use_dpop_nonce + DPoP-Nonce and accepts retry"):
    for
      dn     <- DpopNonce.generate[IO](maxAge = 60.seconds, emitOnSuccess = true)
      events <- Ref.of[IO, List[AuthEvent]](Nil)
      cfg     = McpAuthServer.Config(resource, List(issuer), AuthPolicy.fromTools(tool), dpop = DpopPolicy.Allowed).withDpopNonce(dn)
      app     = McpAuthServer
                  .routes(
                    McpServer[IO](Implementation("s", "1"), tools = Some(ToolSet.of(tool))),
                    hsValidator,
                    cfg,
                    McpAuthServer.Hooks.audited[IO](ev => events.update(_ :+ ev))
                  )
                  .orNotFound
      tok     = bound(key)
      p1     <- key.proof[IO]("POST", htu, Some(tok))
      r1     <- app.run(request("DPoP", tok).putHeaders(Header.Raw(Dpop.HeaderName, p1)))
      nonce1  = r1.headers.get(Dpop.NonceHeader).map(_.head.value).getOrElse(fail("missing DPoP-Nonce header"))
      p2     <- key.proof[IO]("POST", htu, Some(tok), nonce = Some(nonce1))
      r2     <- app.run(request("DPoP", tok).putHeaders(Header.Raw(Dpop.HeaderName, p2)))
      pBad   <- key.proof[IO]("POST", htu, Some(tok), nonce = Some("forged"))
      rBad   <- app.run(request("DPoP", tok).putHeaders(Header.Raw(Dpop.HeaderName, pBad)))
      audit  <- events.get
    yield
      assertEquals(r1.status, Status.Unauthorized)
      val cs1 = AuthChallenge.parse(r1.headers.get(AuthChallenge.HeaderName).toList.flatMap(_.toList.map(_.value)))
      assertEquals(cs1.map(_.scheme), List("Bearer", "DPoP"))
      // Bearer challenge carries resource_metadata & scope, NOT error="use_dpop_nonce" or algs.
      assertEquals(cs1(0).error, None)
      assertEquals(cs1(0).param("resource_metadata"), Some(resource.metadataUrl))
      assertEquals(cs1(0).scopes, Set("mcp:read"))
      assertEquals(cs1(0).param("algs"), None)
      // DPoP challenge carries error="use_dpop_nonce", algs, scope, and resource_metadata.
      assertEquals(cs1(1).error, Some("use_dpop_nonce"))
      assertEquals(cs1(1).param("resource_metadata"), Some(resource.metadataUrl))
      assertEquals(cs1(1).scopes, Set("mcp:read"))
      assert(cs1(1).param("algs").exists(_.contains("ES256")))

      assertEquals(r2.status, Status.Ok)
      val nonceOnSuccess = r2.headers.get(Dpop.NonceHeader).map(_.head.value)
      assert(nonceOnSuccess.isDefined, "emitOnSuccess should emit a fresh DPoP-Nonce header on 200 OK")

      assertEquals(rBad.status, Status.Unauthorized)
      assert(rBad.headers.get(Dpop.NonceHeader).isDefined, "tampered nonce gets a fresh DPoP-Nonce")

      assertEquals(audit.map(_.reason), List("use_dpop_nonce", "ok", "use_dpop_nonce"))
      assert(audit.forall(_.jkt.contains(key.thumbprint)))

  test("Dpop.client seamlessly completes stateless DpopNonce handshake and thumbprint-bound nonces"):
    for
      dn     <- DpopNonce.generate[IO](maxAge = 60.seconds, emitOnSuccess = true, bindToThumbprint = true)
      cfg     = McpAuthServer.Config(resource, List(issuer), AuthPolicy.fromTools(tool), dpop = DpopPolicy.Required).withDpopNonce(dn)
      app     = McpAuthServer.routes(McpServer[IO](Implementation("s", "1"), tools = Some(ToolSet.of(tool))), hsValidator, cfg).orNotFound
      client <- Dpop.client[IO](Client.fromHttpApp(app), key)
      tok     = bound(key)
      s1     <- client.run(request("DPoP", tok)).use(r => IO.pure(r.status))
      s2     <- client.run(request("DPoP", tok)).use(r => IO.pure(r.status))
      // A nonce issued for another key's thumbprint is rejected even when unexpired.
      other  <- Dpop.Key.generate[IO]
      otherN  = dn.issueAt(now, binding = Some(other.thumbprint))
      wrongP <- key.proof[IO]("POST", htu, Some(tok), nonce = Some(otherN))
      sWrong <- app.run(request("DPoP", tok).putHeaders(Header.Raw(Dpop.HeaderName, wrongP))).map(_.status)
    yield
      assertEquals(s1, Status.Ok)
      assertEquals(s2, Status.Ok)
      assertEquals(sWrong, Status.Unauthorized)

  test("403 insufficient_scope repeats resource_metadata and scope on dual challenges and includes algs on DPoP"):
    val exported = McpTool[NoArgs]("export", "Exports.")(_ => IO.pure("csv")).requires("mcp:read", "mcp:export")
    val pol      = AuthPolicy.fromTools(tool, exported)
    val reqApp = McpAuthServer
      .routes(McpServer[IO](Implementation("s", "1"), tools = Some(ToolSet.of(tool, exported))), hsValidator, McpAuthServer.Config(resource, List(issuer), pol, dpop = DpopPolicy.Required))
      .orNotFound
    val allowApp = McpAuthServer
      .routes(McpServer[IO](Implementation("s", "1"), tools = Some(ToolSet.of(tool, exported))), hsValidator, McpAuthServer.Config(resource, List(issuer), pol, dpop = DpopPolicy.Allowed))
      .orNotFound
    for
      http   <- Dpop.client[IO](Client.fromHttpApp(reqApp), key)
      rReq   <- http.run(mcp("tools/call", Some("export"), authorization = Some(s"DPoP ${bound(key)}")).withUri(uri"http://localhost:5309/mcp")).use(IO.pure)
      rAllow <- allowApp.run(mcp("tools/call", Some("export"), token = Some(hs(claims(scope = "mcp:read")))).withUri(uri"http://localhost:5309/mcp"))
    yield
      assertEquals(rReq.status, Status.Forbidden)
      val cReq = AuthChallenge.parse(rReq.headers.get(AuthChallenge.HeaderName).toList.flatMap(_.toList.map(_.value)))
      assertEquals(cReq.map(_.scheme), List("DPoP"))
      assertEquals(cReq.head.error, Some("insufficient_scope"))
      assertEquals(cReq.head.scopes, Set("mcp:read", "mcp:export"))
      assertEquals(cReq.head.param("resource_metadata"), Some(resource.metadataUrl))
      assert(cReq.head.param("algs").exists(_.contains("ES256")))

      assertEquals(rAllow.status, Status.Forbidden)
      val cAllow = AuthChallenge.parse(rAllow.headers.get(AuthChallenge.HeaderName).toList.flatMap(_.toList.map(_.value)))
      assertEquals(cAllow.map(_.scheme), List("Bearer", "DPoP"))
      assertEquals(cAllow(0).scopes, Set("mcp:read", "mcp:export"))
      assertEquals(cAllow(0).param("resource_metadata"), Some(resource.metadataUrl))
      assertEquals(cAllow(0).param("algs"), None)
      assertEquals(cAllow(1).error, Some("insufficient_scope"))
      assertEquals(cAllow(1).scopes, Set("mcp:read", "mcp:export"))
      assertEquals(cAllow(1).param("resource_metadata"), Some(resource.metadataUrl))
      assert(cAllow(1).param("algs").exists(_.contains("ES256")))
