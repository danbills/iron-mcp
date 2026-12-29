package ironmcp
package auth

import cats.Id
import cats.effect.IO
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import ironmcp.laws.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll
import org.scalacheck.commands.Commands

import java.math.BigInteger
import java.security.KeyPairGenerator
import java.security.spec.ECGenParameterSpec
import java.util.Base64
import scala.concurrent.duration.*
import scala.util.{Success, Try}

class DpopAndTokenLawsSuite extends LawSuite:

  private val genKey32: Gen[Array[Byte]] =
    Gen.listOfN(32, Gen.choose(0, 255).map(_.toByte)).map(_.toArray)

  private val genBinding: Gen[Option[String]] =
    Gen.frequency(
      3 -> Gen.const(None),
      7 -> Gen.alphaNumStr.suchThat(_.nonEmpty).map(s => Some(s.take(24)))
    )

  private lazy val dpopKey1: Dpop.Key =
    Dpop.Key.of(AuthFixtures.ec, JwsAlgorithm.ES256).fold(e => throw new IllegalStateException(e), identity)

  private lazy val ecPair2 =
    val g = KeyPairGenerator.getInstance("EC")
    g.initialize(new ECGenParameterSpec("secp256r1"))
    g.generateKeyPair()

  private lazy val dpopKey2: Dpop.Key =
    Dpop.Key.of(ecPair2, JwsAlgorithm.ES256).fold(e => throw new IllegalStateException(e), identity)

  private val key32A: Array[Byte] = Array.tabulate[Byte](32)(i => (i * 7 + 3).toByte)

  // ---------------------------------------------------------------------------
  // DpopNonce: AEAD Round-Trip, Exact Clock/Skew Window, Tamper & Param Checks
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "DpopNonce.verifyAt succeeds iff now - maxAge <= t <= now + clockSkew with matching binding",
    Coverage.hit("valid-in-window"),
    Coverage.hit("valid-exact-lower"),
    Coverage.hit("valid-exact-upper"),
    Coverage.hit("rejected-expired"),
    Coverage.hit("rejected-future"),
    Coverage.hit("bound-nonce"),
    Coverage.hit("unbound-nonce")
  ) {
    val genCase =
      for
        maxAgeSec <- Gen.choose(1L, 600L)
        skewSec   <- Gen.choose(0L, 120L)
        now       <- Gen.choose(10000L, 1000000L)
        t <- Gen.oneOf(
               Gen.const(now - maxAgeSec - 1L),
               Gen.const(now - maxAgeSec),
               Gen.const(now),
               Gen.const(now + skewSec),
               Gen.const(now + skewSec + 1L),
               Gen.choose(now - maxAgeSec - 50L, now + skewSec + 50L)
             )
        binding <- genBinding
      yield (maxAgeSec, skewSec, now, t, binding)

    forAll(genCase) { case (maxAgeSec, skewSec, now, t, binding) =>
      val dn = DpopNonce.fromKey(key32A, maxAge = maxAgeSec.seconds, clockSkew = skewSec.seconds)
        .fold(e => fail(e), identity)
      val nonce    = dn.issueAt(t, binding)
      val verified = dn.verifyAt(nonce, now, binding)
      val inWindow = (now - maxAgeSec <= t) && (t <= now + skewSec)
      val ok       = if inWindow then verified == Right(t) else verified.isLeft
      Prop.classify(inWindow, "valid-in-window")(
        Prop.classify(t == now - maxAgeSec, "valid-exact-lower")(
          Prop.classify(t == now + skewSec, "valid-exact-upper")(
            Prop.classify(t < now - maxAgeSec, "rejected-expired")(
              Prop.classify(t > now + skewSec, "rejected-future")(
                Prop.classify(binding.isDefined, "bound-nonce", "unbound-nonce")(
                  Prop(ok) :| s"maxAge=$maxAgeSec skew=$skewSec now=$now t=$t res=$verified"
                )
              )
            )
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "DpopNonce rejects any single-bit tamper, wrong key, or wrong binding",
    Coverage.hit("bit-flip-rejected"),
    Coverage.hit("wrong-key-rejected"),
    Coverage.hit("wrong-binding-rejected")
  ) {
    forAll(genKey32, genKey32, Gen.choose(10000L, 500000L), genBinding, genBinding, Gen.choose(0, 36), Gen.choose(0, 7)) {
      (k1, k2Raw, now, b1, b2Raw, byteIdx, bitIdx) =>
        val k2 =
          if java.util.Arrays.equals(k1, k2Raw) then
            val copy = k2Raw.clone()
            copy(0) = (copy(0) ^ 0x01).toByte
            copy
          else k2Raw
        val dnA   = DpopNonce.fromKey(k1, maxAge = 5.minutes, clockSkew = 30.seconds).fold(e => fail(e), identity)
        val dnB   = DpopNonce.fromKey(k2, maxAge = 5.minutes, clockSkew = 30.seconds).fold(e => fail(e), identity)
        val b2    = if b1 == b2Raw then Some(b1.getOrElse("") + "_other") else b2Raw
        val nonce = dnA.issueAt(now, b1)
        val raw   = Base64.getUrlDecoder.decode(nonce)
        val idx   = math.min(byteIdx, raw.length - 1)
        raw(idx)  = (raw(idx) ^ (1 << bitIdx)).toByte
        val tampered = Base64.getUrlEncoder.withoutPadding.encodeToString(raw)

        val tamperRej  = dnA.verifyAt(tampered, now, b1).isLeft
        val keyRej     = dnB.verifyAt(nonce, now, b1).isLeft
        val bindingRej = dnA.verifyAt(nonce, now, b2).isLeft

        Prop.classify(tamperRej, "bit-flip-rejected")(
          Prop.classify(keyRej, "wrong-key-rejected")(
            Prop.classify(bindingRej, "wrong-binding-rejected")(
              Prop(tamperRej && keyRej && bindingRej)
            )
          )
        )
    }
  }

  propertyWithCoverage(
    "DpopNonce.fromKey validates key length == 32, maxAge > 0, and clockSkew >= 0",
    Coverage.hit("valid-config"),
    Coverage.hit("bad-key-len"),
    Coverage.hit("non-positive-max-age"),
    Coverage.hit("negative-skew")
  ) {
    val genParams =
      for
        keyLen <- Gen.oneOf(0, 16, 31, 32, 32, 32, 33, 64)
        maxAge <- Gen.oneOf(-10L, 0L, 1L, 60L, 300L)
        skew   <- Gen.oneOf(-1L, 0L, 30L)
      yield (keyLen, maxAge, skew)

    forAll(genParams) { case (keyLen, maxAge, skew) =>
      val res   = DpopNonce.fromKey(new Array[Byte](keyLen), maxAge = maxAge.seconds, clockSkew = skew.seconds)
      val valid = keyLen == 32 && maxAge > 0 && skew >= 0
      Prop.classify(valid, "valid-config")(
        Prop.classify(keyLen != 32, "bad-key-len")(
          Prop.classify(maxAge <= 0, "non-positive-max-age")(
            Prop.classify(skew < 0, "negative-skew")(
              Prop(res.isRight == valid)
            )
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Dpop.normalizeHtu Idempotency & Normalization Laws
  // ---------------------------------------------------------------------------

  private val genHtuUrl: Gen[String] =
    val validUrl =
      for
        scheme <- Gen.oneOf("https", "HTTPS", "http", "HTTP")
        host   <- Gen.oneOf("API.Example.COM", "mcp.localhost", "rs.example.org")
        port   <- Gen.oneOf("", ":443", ":80", ":8443", ":3000")
        path   <- Gen.oneOf("", "/", "/mcp", "/mcp/", "/v1/tools/")
        qf     <- Gen.oneOf("", "?a=1&b=2", "#sec", "?x=1#y")
      yield s"$scheme://$host$port$path$qf"
    Gen.frequency(8 -> validUrl, 2 -> Gen.oneOf("", "/relative/path", "not a url", "mailto:a@b"))

  checkLaws(
    AlgebraicLaws.idempotent("Dpop.normalizeHtu", genHtuUrl)(u => Dpop.normalizeHtu(u).getOrElse(u))
  )

  propertyWithCoverage(
    "Dpop.normalizeHtu is idempotent, lowercases scheme/host, drops default ports/query/fragment, and normalizes trailing slash",
    Coverage.hit("default-port-dropped"),
    Coverage.hit("custom-port-kept"),
    Coverage.hit("root-preserved"),
    Coverage.hit("trailing-slash-stripped"),
    Coverage.hit("invalid-none")
  ) {
    forAll(genHtuUrl) { url =>
      val norm = Dpop.normalizeHtu(url)
      val idemp = norm.flatMap(Dpop.normalizeHtu) == norm
      val shapeOk = norm.forall { n =>
        val schemePart = n.takeWhile(_ != ':')
        val hostPort   = n.drop(schemePart.length + 3).takeWhile(_ != '/')
        !n.contains("?") && !n.contains("#") &&
          schemePart == schemePart.toLowerCase &&
          hostPort == hostPort.toLowerCase &&
          !(n.startsWith("https://") && n.contains(":443/")) &&
          !(n.startsWith("http://") && n.contains(":80/")) &&
          n.count(_ == '/') >= 3
      }
      val hasDefaultPort = (url.toLowerCase.startsWith("https://") && url.contains(":443")) ||
        (url.toLowerCase.startsWith("http://") && url.contains(":80/") || url.toLowerCase.startsWith("http://") && url.endsWith(":80"))
      val hasCustomPort  = url.contains(":8443") || url.contains(":3000")
      val isRoot         = norm.exists(n => n.endsWith("/") && n.indexOf('/', n.indexOf("://") + 3) == n.length - 1)
      val hadTrailSlash  = url.contains("/mcp/") || url.contains("/tools/")

      Prop.classify(hasDefaultPort && norm.isDefined, "default-port-dropped")(
        Prop.classify(hasCustomPort && norm.isDefined, "custom-port-kept")(
          Prop.classify(isRoot, "root-preserved")(
            Prop.classify(hadTrailSlash && norm.exists(!_.endsWith("/")), "trailing-slash-stripped")(
              Prop.classify(norm.isEmpty, "invalid-none")(
                Prop(idemp && shapeOk) :| s"url=$url norm=$norm"
              )
            )
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Dpop.check & Dpop.verify Rejection Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "Dpop.check and verify enforce JWK privacy, alg allowlist, htu/htm/ath/jkt/iat/nonce bounds, and single-use replay protection",
    Coverage.hit("valid-and-replayed"),
    Coverage.hit("private-jwk-rejected"),
    Coverage.hit("bad-alg-rejected"),
    Coverage.hit("htu-qf-rejected"),
    Coverage.hit("mismatch-rejected"),
    Coverage.hit("iat-window-rejected"),
    Coverage.hit("nonce-rejected")
  ) {
    val dn = DpopNonce.fromKey(key32A, maxAge = 5.minutes, clockSkew = 30.seconds, bindToThumbprint = true).fold(e => fail(e), identity)
    val baseSettings = Dpop.Settings(window = 120.seconds, clockSkew = 30.seconds)

    def mintProof(
        htm: String,
        htu: String,
        ath: Option[String],
        alg: JwsAlgorithm = JwsAlgorithm.ES256,
        signKey: java.security.Key = AuthFixtures.ec.getPrivate,
        jwk: Jwk = dpopKey1.jwk,
        typ: String = Dpop.ProofType,
        iat: Long = 10000L,
        jti: String = "jti-1",
        nonce: Option[String] = None
    ): String =
      val hdr = JsonObject("typ" -> typ.asJson, "jwk" -> jwk.asJson)
      val claims = JsonObject.fromIterable(
        List("jti" -> jti.asJson, "htm" -> htm.asJson, "htu" -> htu.asJson, "iat" -> iat.asJson) ++
          ath.map("ath" -> _.asJson) ++
          nonce.map("nonce" -> _.asJson)
      )
      Jwt.sign(alg, signKey, hdr, Json.fromJsonObject(claims))

    forAll(Gen.choose(0, 6), Gen.oneOf("POST", "GET"), Gen.alphaNumStr.suchThat(_.nonEmpty).map(_.take(16))) { (kind, method, rawTok) =>
      val now = 10000L
      val htu = "https://rs.example/mcp"
      val ath = Some(Dpop.tokenHash(rawTok))
      kind match
        case 0 =>
          val validNonce = dn.issueAt(now, Some(dpopKey1.thumbprint))
          val proof      = mintProof(htm = method, htu = htu, iat = now, jti = s"j-$rawTok", ath = ath, nonce = Some(validNonce))
          val settings   = baseSettings.copy(nonce = Some(dn))
          val (first, second) = TestRuntime.run(
            for
              cache <- ReplayCache.inMemory[IO](100)
              r1    <- Dpop.verify(proof, method, htu, Some(rawTok), now, settings, cache, Some(dpopKey1.thumbprint))
              r2    <- Dpop.verify(proof, method, htu, Some(rawTok), now, settings, cache, Some(dpopKey1.thumbprint))
            yield (r1, r2)
          )
          Prop.classify(true, "valid-and-replayed")(Prop(first.isRight && second.isLeft))

        case 1 =>
          val privJwk = dpopKey1.jwk.copy(d = Some("private-scalar"))
          val proof   = mintProof(jwk = privJwk, htm = method, htu = htu, ath = ath)
          val res     = Dpop.check(proof, method, htu, Some(rawTok), now, baseSettings)
          Prop.classify(true, "private-jwk-rejected")(Prop(res.isLeft))

        case 2 =>
          val hsProof = mintProof(alg = JwsAlgorithm.HS256, signKey = Jwt.hmacKey(AuthFixtures.hmacSecret), htm = method, htu = htu, ath = ath)
          val noneHdr = Jwt.base64UrlEncode(Json.obj("alg" -> "none".asJson, "typ" -> Dpop.ProofType.asJson, "jwk" -> dpopKey1.jwk.asJson).noSpaces.getBytes)
          val nonePay = Jwt.base64UrlEncode(Json.obj("jti" -> "x".asJson, "htm" -> method.asJson, "htu" -> htu.asJson, "iat" -> now.asJson).noSpaces.getBytes)
          val r1      = Dpop.check(hsProof, method, htu, Some(rawTok), now, baseSettings.copy(algorithms = JwsAlgorithm.values.toSet))
          val r2      = Dpop.check(s"$noneHdr.$nonePay.", method, htu, Some(rawTok), now, baseSettings)
          Prop.classify(true, "bad-alg-rejected")(Prop(r1.isLeft && r2.isLeft))

        case 3 =>
          val pq = mintProof(htm = method, htu = s"$htu?q=1", ath = ath)
          val pf = mintProof(htm = method, htu = s"$htu#frag", ath = ath)
          val r1 = Dpop.check(pq, method, htu, Some(rawTok), now, baseSettings)
          val r2 = Dpop.check(pf, method, htu, Some(rawTok), now, baseSettings)
          Prop.classify(true, "htu-qf-rejected")(Prop(r1.isLeft && r2.isLeft))

        case 4 =>
          val badHtm = Dpop.check(mintProof(htm = "DELETE", htu = htu, ath = ath), method, htu, Some(rawTok), now, baseSettings)
          val badHtu = Dpop.check(mintProof(htm = method, htu = "https://other.example/mcp", ath = ath), method, htu, Some(rawTok), now, baseSettings)
          val badAth = Dpop.check(mintProof(htm = method, htu = htu, ath = Some(Dpop.tokenHash(rawTok + "x"))), method, htu, Some(rawTok), now, baseSettings)
          val badJkt = Dpop.check(mintProof(htm = method, htu = htu, ath = ath), method, htu, Some(rawTok), now, baseSettings, Some(dpopKey2.thumbprint))
          Prop.classify(true, "mismatch-rejected")(Prop(badHtm.isLeft && badHtu.isLeft && badAth.isLeft && badJkt.isLeft))

        case 5 =>
          val tooOld  = Dpop.check(mintProof(htm = method, htu = htu, iat = now - 121L, ath = ath), method, htu, Some(rawTok), now, baseSettings)
          val minOk   = Dpop.check(mintProof(htm = method, htu = htu, iat = now - 120L, ath = ath), method, htu, Some(rawTok), now, baseSettings)
          val maxOk   = Dpop.check(mintProof(htm = method, htu = htu, iat = now + 30L, ath = ath), method, htu, Some(rawTok), now, baseSettings)
          val tooNew  = Dpop.check(mintProof(htm = method, htu = htu, iat = now + 31L, ath = ath), method, htu, Some(rawTok), now, baseSettings)
          Prop.classify(true, "iat-window-rejected")(Prop(tooOld.isLeft && minOk.isRight && maxOk.isRight && tooNew.isLeft))

        case _ =>
          val settings   = baseSettings.copy(nonce = Some(dn))
          val noNonce    = Dpop.check(mintProof(htm = method, htu = htu, ath = ath), method, htu, Some(rawTok), now, settings)
          val wrongBind  = Dpop.check(mintProof(htm = method, htu = htu, ath = ath, nonce = Some(dn.issueAt(now, Some(dpopKey2.thumbprint)))), method, htu, Some(rawTok), now, settings)
          Prop.classify(true, "nonce-rejected")(
            Prop(noNonce.left.exists(_.isInstanceOf[AuthError.UseDpopNonce]) && wrongBind.left.exists(_.isInstanceOf[AuthError.UseDpopNonce]))
          )
    }
  }

  // ---------------------------------------------------------------------------
  // ReplayCacheCommands (EffectCommands + TestRuntime with AdvanceClock)
  // ---------------------------------------------------------------------------

  private object ReplayCacheCommands extends Commands:
    private val MaxEntries: Int  = 10
    private val CallerQuota: Int = math.max(1, MaxEntries / 100) // = 1 once live.size >= 5

    final case class Model(nowSec: Long, entries: Map[String, (Option[String], Long)]):
      def purged(now: Long): Model =
        copy(nowSec = now, entries = entries.filter((_, v) => v._2 >= now))

      def heldBy(caller: String): Int =
        entries.values.count(_._1.contains(caller))

      def hasRoom(caller: Option[String]): Boolean =
        entries.size < MaxEntries &&
          (entries.size < MaxEntries / 2 || caller.forall(c => heldBy(c) < CallerQuota))

    override type State = Model
    override type Sut   = EffectSut[ReplayCache[IO]]

    override def canCreateNewSut(newState: State, initSuts: Iterable[State], runningSuts: Iterable[Sut]): Boolean = true
    override def initialPreCondition(state: State): Boolean = true
    override def newSut(state: State): Sut =
      EffectSut.fromIO(ReplayCache.inMemory[IO](MaxEntries))
    override def destroySut(sut: Sut): Unit = sut.close()
    override def genInitialState: Gen[State] = Gen.const(Model(nowSec = 0L, entries = Map.empty))

    private val callers = (1 to 14).map(i => s"c$i").toList
    private val keys    = (1 to 24).map(i => s"k$i").toList

    private final case class Use(caller: Option[String], key: String, ttlSec: Long) extends Command:
      override type Result = Boolean
      override def preCondition(state: State): Boolean = true
      override def run(sut: Sut): Boolean =
        val until = sut.nowSec + ttlSec
        caller match
          case None    => sut.run(sut.value.firstUse(key, until))
          case Some(c) => sut.run(sut.value.firstUseBy(c, key, until))
      override def nextState(state: State): State =
        val live = state.purged(state.nowSec)
        if live.entries.contains(key) || !live.hasRoom(caller) then live
        else live.copy(entries = live.entries.updated(key, (caller, live.nowSec + ttlSec)))
      override def postCondition(state: State, result: Try[Boolean]): Prop =
        val live           = state.purged(state.nowSec)
        val alreadySeen    = live.entries.contains(key)
        val full           = live.entries.size >= MaxEntries
        val quotaBlocked   = !alreadySeen && !full && live.entries.size >= MaxEntries / 2 && caller.exists(c => live.heldBy(c) >= CallerQuota)
        val distinctOk     = !alreadySeen && !full && live.entries.size >= MaxEntries / 2 && caller.exists(c => live.heldBy(c) < CallerQuota)
        val expected       = !alreadySeen && live.hasRoom(caller)
        val baseProp       = Prop(result == Success(expected)) :| s"Use($caller,$key,ttl=$ttlSec) at t=${live.nowSec} size=${live.entries.size}: got $result expected $expected"
        Prop.classify(expected, "first-use-accepted")(
          Prop.classify(alreadySeen, "replay-rejected")(
            Prop.classify(quotaBlocked, "caller-quota-rejected")(
              Prop.classify(distinctOk, "distinct-caller-allowed-past-half")(
                Prop.classify(!alreadySeen && full, "full-fail-closed")(baseProp)
              )
            )
          )
        )

    private final case class AdvanceClock(deltaSec: Long) extends UnitCommand:
      override def preCondition(state: State): Boolean = deltaSec > 0L
      override def run(sut: Sut): Unit                 = sut.advance(deltaSec.seconds)
      override def nextState(state: State): State      = state.copy(nowSec = state.nowSec + deltaSec)
      override def postCondition(state: State, success: Boolean): Prop =
        val expiredAny = state.entries.values.exists(_._2 < state.nowSec + deltaSec)
        Prop.classify(expiredAny, "clock-expired-entries")(
          EffectCommands.tagCommand("advance-clock")(Prop(success))
        )

    override def genCommand(state: State): Gen[Command] =
      val live = state.purged(state.nowSec)
      val genFreshKey =
        val unused = keys.filterNot(live.entries.contains)
        if unused.nonEmpty then Gen.oneOf(unused) else Gen.oneOf(keys)
      val genReplayCmd =
        if live.entries.nonEmpty then
          Gen.oneOf(live.entries.keys.toList).flatMap(k => Gen.oneOf(None, Some("c1")).map(c => Use(c, k, 5L)))
        else genFreshKey.map(k => Use(Some("c1"), k, 5L))
      val genQuotaCmd =
        val activeCallers = live.entries.values.flatMap(_._1).toList.distinct
        val callerGen     = if activeCallers.nonEmpty then Gen.oneOf(activeCallers) else Gen.oneOf(callers)
        for
          c   <- callerGen
          k   <- genFreshKey
          ttl <- Gen.choose(1L, 10L)
        yield Use(Some(c), k, ttl)
      val genDistinctCmd =
        val activeCallers = live.entries.values.flatMap(_._1).toSet
        val freshCallers  = callers.filterNot(activeCallers.contains)
        val callerGen     = if freshCallers.nonEmpty then Gen.oneOf(freshCallers) else Gen.oneOf(callers)
        for
          c   <- callerGen
          k   <- genFreshKey
          ttl <- Gen.choose(2L, 15L)
        yield Use(Some(c), k, ttl)
      val genUnattributed =
        for
          k   <- genFreshKey
          ttl <- Gen.choose(1L, 10L)
        yield Use(None, k, ttl)
      val genAdvance = Gen.choose(1L, 12L).map(AdvanceClock(_))

      Gen.frequency(
        3 -> genDistinctCmd,
        3 -> genQuotaCmd,
        2 -> genReplayCmd,
        1 -> genUnattributed,
        2 -> genAdvance
      )

  checkLaws(
    Laws.of("ReplayCache.inMemory")(
      EffectCommands.law(
        "state-machine",
        ReplayCacheCommands,
        coverage = List(
          Coverage.hit("first-use-accepted"),
          Coverage.hit("replay-rejected"),
          Coverage.hit("caller-quota-rejected"),
          Coverage.hit("distinct-caller-allowed-past-half"),
          Coverage.hit("full-fail-closed"),
          Coverage.hit("clock-expired-entries"),
          Coverage.hit("advance-clock")
        ),
        scale = 0.6
      )
    )
  )

  // ---------------------------------------------------------------------------
  // TokenValidator, Jwt, Jws, Jwks, RevocationList, ClientRegistry
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "TokenValidator.jwks fails closed on alg=none and HS256 before key lookup",
    Coverage.hit("alg-none-sig-rejected"),
    Coverage.hit("alg-none-empty-rejected"),
    Coverage.hit("alg-hs256-rejected")
  ) {
    val throwingKeys: JwksProvider[IO] = (_, _) => IO.raiseError(new AssertionError("key lookup must not run for disallowed alg"))
    // Even if caller passes HS256 in config.algorithms, TokenValidator.jwks filters _.isAsymmetric
    val validator = TokenValidator.jwks[IO](throwingKeys, AuthFixtures.config.copy(algorithms = JwsAlgorithm.values.toSet))

    forAll(Gen.choose(0, 2), Gen.alphaNumStr.suchThat(_.nonEmpty).map(_.take(12))) { (kind, sub) =>
      val payload = AuthFixtures.claims(sub = sub)
      val h       = Jwt.base64UrlEncode(Json.obj("alg" -> "none".asJson, "typ" -> "at+jwt".asJson).noSpaces.getBytes)
      val p       = Jwt.base64UrlEncode(payload.noSpaces.getBytes)
      kind match
        case 0 =>
          val res = TestRuntime.run(validator.validate(s"$h.$p.fakesig"))
          Prop.classify(true, "alg-none-sig-rejected")(
            Prop(res == Left(AuthError.UnsupportedAlgorithm("none"))) :| s"res=$res"
          )
        case 1 =>
          val res = TestRuntime.run(validator.validate(s"$h.$p."))
          Prop.classify(true, "alg-none-empty-rejected")(
            Prop(res.left.exists(_.isInstanceOf[AuthError.MalformedToken])) :| s"res=$res"
          )
        case _ =>
          val res = TestRuntime.run(validator.validate(AuthFixtures.hs(payload)))
          Prop.classify(true, "alg-hs256-rejected")(
            Prop(res == Left(AuthError.UnsupportedAlgorithm("HS256"))) :| s"res=$res"
          )
    }
  }

  propertyWithCoverage(
    "TokenValidator.checkClaims enforces exact exp, nbf, iat, and maxAge clock-skew boundaries",
    Coverage.hit("exp-boundary-pass"),
    Coverage.hit("exp-boundary-fail"),
    Coverage.hit("nbf-boundary-pass"),
    Coverage.hit("nbf-boundary-fail"),
    Coverage.hit("iat-boundary-pass"),
    Coverage.hit("iat-boundary-fail"),
    Coverage.hit("maxage-missing-iat"),
    Coverage.hit("maxage-boundary-pass"),
    Coverage.hit("maxage-boundary-fail")
  ) {
    val now = 100000L
    def makeParts(exp: Long, nbf: Option[Long], iat: Option[Long]): Jwt.JwtParts =
      val payload = Json.fromJsonObject(
        JsonObject.fromIterable(
          List("iss" -> AuthFixtures.issuer.asJson, "sub" -> "alice".asJson, "aud" -> AuthFixtures.audience.asJson, "exp" -> exp.asJson) ++
            nbf.map("nbf" -> _.asJson) ++ iat.map("iat" -> _.asJson)
        )
      )
      Jwt.JwtParts(JsonObject("alg" -> "RS256".asJson, "typ" -> "at+jwt".asJson), payload, "a.b", Array.emptyByteArray, "RS256", Some("k1"))

    forAll(Gen.choose(0L, 120L), Gen.choose(10L, 600L), Gen.choose(0, 8)) { (skewSec, ageSec, kind) =>
      val cfg = AuthFixtures.config.copy(clockSkew = skewSec.seconds, maxAge = None)
      kind match
        case 0 =>
          val r = TokenValidator.checkClaims(makeParts(now - skewSec, None, None), now, cfg)
          Prop.classify(true, "exp-boundary-pass")(Prop(r.isRight))
        case 1 =>
          val r = TokenValidator.checkClaims(makeParts(now - skewSec - 1L, None, None), now, cfg)
          Prop.classify(true, "exp-boundary-fail")(Prop(r.left.exists(_.isInstanceOf[AuthError.Expired])))
        case 2 =>
          val r = TokenValidator.checkClaims(makeParts(now + 1000L, Some(now + skewSec), None), now, cfg)
          Prop.classify(true, "nbf-boundary-pass")(Prop(r.isRight))
        case 3 =>
          val r = TokenValidator.checkClaims(makeParts(now + 1000L, Some(now + skewSec + 1L), None), now, cfg)
          Prop.classify(true, "nbf-boundary-fail")(Prop(r.left.exists(_.isInstanceOf[AuthError.Premature])))
        case 4 =>
          val r = TokenValidator.checkClaims(makeParts(now + 1000L, None, Some(now + skewSec)), now, cfg)
          Prop.classify(true, "iat-boundary-pass")(Prop(r.isRight))
        case 5 =>
          val r = TokenValidator.checkClaims(makeParts(now + 1000L, None, Some(now + skewSec + 1L)), now, cfg)
          Prop.classify(true, "iat-boundary-fail")(Prop(r.left.exists(_.isInstanceOf[AuthError.IssuedInFuture])))
        case 6 =>
          val r = TokenValidator.checkClaims(makeParts(now + 1000L, None, None), now, cfg.copy(maxAge = Some(ageSec.seconds)))
          Prop.classify(true, "maxage-missing-iat")(Prop(r == Left(AuthError.MissingClaim("iat"))))
        case 7 =>
          val r = TokenValidator.checkClaims(makeParts(now + 1000L, None, Some(now - ageSec - skewSec)), now, cfg.copy(maxAge = Some(ageSec.seconds)))
          Prop.classify(true, "maxage-boundary-pass")(Prop(r.isRight))
        case _ =>
          val r = TokenValidator.checkClaims(makeParts(now + 1000L, None, Some(now - ageSec - skewSec - 1L)), now, cfg.copy(maxAge = Some(ageSec.seconds)))
          Prop.classify(true, "maxage-boundary-fail")(Prop(r.left.exists(_.isInstanceOf[AuthError.TooOld])))
    }
  }

  propertyWithCoverage(
    "Jws.joseToDer / derToJose round-trips non-zero coordinates and rejects r == 0 or s == 0 (CVE-2022-21449)",
    Coverage.hit("p256-roundtrip"),
    Coverage.hit("p384-roundtrip"),
    Coverage.hit("high-bit-coord"),
    Coverage.hit("leading-zero-coord"),
    Coverage.hit("cve-2022-21449-rejected")
  ) {
    def genCoord(n: Int): Gen[Array[Byte]] =
      Gen.frequency(
        2 -> Gen.const(Array.fill[Byte](n - 1)(0) :+ 1.toByte), // leading zeros
        2 -> Gen.const(0xff.toByte +: Array.fill[Byte](n - 1)(0x7f.toByte)), // high bit set
        1 -> Gen.const(Array.fill[Byte](n)(0)), // zero (CVE-2022-21449!)
        5 -> Gen.listOfN(n, Gen.choose(0, 255).map(_.toByte)).map(_.toArray)
      )

    forAll(Gen.oneOf(32, 48).flatMap(n => Gen.zip(Gen.const(n), genCoord(n), genCoord(n)))) { case (n, r, s) =>
      val raw    = r ++ s
      val rZero  = r.forall(_ == 0)
      val sZero  = s.forall(_ == 0)
      val derOpt = Jws.joseToDer(raw, n)
      val ok =
        if rZero || sZero then derOpt.isEmpty
        else derOpt.exists(der => java.util.Arrays.equals(Jws.derToJose(der, n), raw))
      val hasHighBit     = (r(0) & 0x80) != 0 || (s(0) & 0x80) != 0
      val hasLeadingZero = (!rZero && r(0) == 0) || (!sZero && s(0) == 0)

      Prop.classify(!rZero && !sZero && n == 32, "p256-roundtrip")(
        Prop.classify(!rZero && !sZero && n == 48, "p384-roundtrip")(
          Prop.classify(!rZero && !sZero && hasHighBit, "high-bit-coord")(
            Prop.classify(hasLeadingZero, "leading-zero-coord")(
              Prop.classify(rZero || sZero, "cve-2022-21449-rejected")(
                Prop(ok)
              )
            )
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "Jwk.fromPublicKey round-trips to VerificationKey, rejects off-curve EC points, and KeySet.select detects ambiguity",
    Coverage.hit("jwk-roundtrip"),
    Coverage.hit("off-curve-rejected"),
    Coverage.hit("keyset-ambiguous")
  ) {
    val keyPairs = List(
      (AuthFixtures.rsa, JwsAlgorithm.RS256),
      (AuthFixtures.ec, JwsAlgorithm.ES256),
      (AuthFixtures.ed, JwsAlgorithm.EdDSA)
    )
    forAll(Gen.oneOf(keyPairs), Gen.choose(1L, 1000000L), Gen.choose(1L, 1000000L)) { case ((kp, alg), xSeed, ySeed) =>
      val jwkRes = Jwk.fromPublicKey(kp.getPublic, Some("k1"), Some(alg))
      val rtOk = jwkRes.flatMap(j => j.asJson.as[Jwk].left.map(_.message)).flatMap(_.toVerificationKey).exists { vk =>
        val sig = Jws.sign(alg, kp.getPrivate, "msg".getBytes)
        vk.fits(alg) && Jws.verify(alg, vk.key, "msg".getBytes, sig)
      }
      // Check off-curve rejection: for almost all small (x, y), y^2 != x^3 + ax + b (mod p)
      val xBig = BigInteger.valueOf(xSeed)
      val yBig = BigInteger.valueOf(ySeed)
      val offCurveRes = Jwk.ecPublicKey("secp256r1", xBig, yBig)

      // Ambiguity check: two RSA keys without kid
      val vk1 = AuthFixtures.vkey(AuthFixtures.rsa, "r1", Some(JwsAlgorithm.RS256))
      val vk2 = AuthFixtures.vkey(AuthFixtures.rsa2, "r2", Some(JwsAlgorithm.RS256))
      val amb = KeySet.of(vk1, vk2).select(None, JwsAlgorithm.RS256) == Left(KeySet.Miss.Ambiguous)
      val one = KeySet.of(vk1).select(None, JwsAlgorithm.RS256) == Right(vk1)
      val non = KeySet.of(vk1).select(None, JwsAlgorithm.ES256) == Left(KeySet.Miss.Unknown)

      Prop.classify(rtOk, "jwk-roundtrip")(
        Prop.classify(offCurveRes.isLeft, "off-curve-rejected")(
          Prop.classify(amb, "keyset-ambiguous")(
            Prop(rtOk && offCurveRes.isLeft && amb && one && non)
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "ClientRegistry.replayKey is strictly injective across arbitrary clientId and jti (including colons and digits)",
    Coverage.hit("colon-collision-attempt"),
    Coverage.hit("distinct-pairs")
  ) {
    val genPart: Gen[String] =
      GenUtil.tiered(
        boundary = Gen.oneOf("", ":", "1:a", "a:1", "0:", ":0", "a:b:c"),
        nearMiss = Gen.listOfN(6, Gen.oneOf('a', 'b', ':', '0', '1', '2')).map(_.mkString),
        arbitrary = Gen.alphaNumStr.map(_.take(10))
      )
    val genPair = Gen.frequency(
      3 -> Gen.oneOf((("a:1:b", "c"), ("a", "1:b:c")), (("1:a", "b"), ("1", "a:1:b")), (("", "a"), ("a", ""))),
      7 -> Gen.zip(Gen.zip(genPart, genPart), Gen.zip(genPart, genPart))
    )
    forAll(genPair) { case ((c1, j1), (c2, j2)) =>
      val distinct = (c1, j1) != (c2, j2)
      val inj      = !distinct || ClientRegistry.replayKey(c1, j1) != ClientRegistry.replayKey(c2, j2)
      val hasColon = List(c1, j1, c2, j2).exists(_.contains(':'))
      Prop.classify(hasColon && distinct, "colon-collision-attempt")(
        Prop.classify(distinct, "distinct-pairs")(Prop(inj))
      )
    }
  }

  propertyWithCoverage(
    "RevocationList.State.prune retains exact entries >= now, is idempotent, and revocations stay monotone until expiry",
    Coverage.hit("pruned-some"),
    Coverage.hit("kept-some"),
    Coverage.hit("revoked-monotone")
  ) {
    val genState =
      for
        now  <- Gen.choose(100L, 500L)
        toks <- Gen.listOfN(5, Gen.zip(Gen.oneOf("t1", "t2", "t3", "t4"), Gen.choose(50L, 600L))).map(_.toMap)
        sess <- Gen.listOfN(4, Gen.zip(Gen.oneOf("s1", "s2", "s3"), Gen.choose(50L, 600L))).map(_.toMap)
        subs <- Gen.listOfN(3, Gen.zip(Gen.oneOf(("iss", "a"), ("iss", "b")), Gen.zip(Gen.choose(10L, 200L), Gen.choose(50L, 600L)))).map(_.toMap)
      yield (now, RevocationList.State(toks, sess, subs))

    forAll(genState) { case (now, st) =>
      val pruned = st.prune(now)
      val exactTok  = pruned.tokens == st.tokens.filter(_._2 >= now)
      val exactSess = pruned.sessions == st.sessions.filter(_._2 >= now)
      val exactSub  = pruned.subjects == st.subjects.filter(_._2._2 >= now)
      val idemp     = pruned.prune(now) == pruned

      val rt = TestRuntime()
      val list = rt.run(RevocationList.inMemory[IO])
      val claims = TokenClaims(AuthFixtures.issuer, Some("alice"), List(AuthFixtures.audience), exp = 100L, iat = Some(10L), rawJson = Json.obj("jti" -> "j1".asJson))
      rt.run(list.revokeToken("j1", 100L))
      val rAt0   = rt.run(list.revoked(claims))
      rt.advance(50.seconds)
      val rAt50  = rt.run(list.revoked(claims))
      rt.advance(50.seconds)
      // Trigger prune at t=100 (until == now => still retained!)
      rt.run(list.revokeToken("other", 200L))
      val rAt100 = rt.run(list.revoked(claims))
      val monoOk = rAt0.isDefined && rAt50.isDefined && rAt100.isDefined

      val prunedAny = pruned.tokens.size < st.tokens.size || pruned.sessions.size < st.sessions.size || pruned.subjects.size < st.subjects.size
      val keptAny   = pruned.tokens.nonEmpty || pruned.sessions.nonEmpty || pruned.subjects.nonEmpty

      Prop.classify(prunedAny, "pruned-some")(
        Prop.classify(keptAny, "kept-some")(
          Prop.classify(monoOk, "revoked-monotone")(
            Prop(exactTok && exactSess && exactSub && idemp && monoOk)
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // IdJagIssuer: Policy.rules, Who.EmailDomains, idTokenProfile
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "IdJagIssuer.Policy.rules is fail-closed, rejects multi-resource ambiguity and clientId conflict, and intersects granted scopes",
    Coverage.hit("granted"),
    Coverage.hit("denied-invalid-target"),
    Coverage.hit("denied-ambiguous-resource"),
    Coverage.hit("denied-invalid-scope"),
    Coverage.hit("denied-client-conflict")
  ) {
    val scopesAll = List("mcp:read", "mcp:write", "mcp:admin")
    val resources = List("https://rs1.example/mcp", "https://rs2.example/mcp")
    val genRule: Gen[IdJagIssuer.Rule] =
      for
        res      <- Gen.oneOf(resources)
        scopes   <- Gen.someOf(scopesAll).map(_.toSet)
        cidAtSrv <- Gen.oneOf(None, Some("srv-client-a"), Some("srv-client-b"))
      yield IdJagIssuer.Rule(
        client = "cli",
        authorizationServer = "https://as.example",
        resource = res,
        who = IdJagIssuer.Who.Anyone,
        scopes = scopes,
        clientIdAtServer = cidAtSrv
      )

    forAll(
      Gen.choose(0, 3).flatMap(n => Gen.listOfN(n, genRule)),
      Gen.oneOf(None, Some(resources(0)), Some(resources(1))),
      Gen.someOf(scopesAll).map(_.toSet)
    ) { (rules, reqRes, reqScopes) =>
      val id  = TokenClaims("https://sso.example", Some("alice"), List("cli"), exp = 2000L, iat = Some(1000L))
      val req = IdJagIssuer.Request(id, "cli", "https://as.example", reqRes, reqScopes, now = 1050L)

      val emptyDeny = IdJagIssuer.Policy.rules[Id]().decide(req) match
        case IdJagIssuer.Decision.Deny("invalid_target", _) => true
        case _                                              => false

      val matching  = rules.filter(r => reqRes.forall(_ == r.resource))
      val distinctR = matching.map(_.resource).distinct
      val unionSc   = matching.flatMap(_.scopes).toSet
      val clientIds = matching.map(_.clientIdAtServer.getOrElse("cli")).distinct
      val dec       = IdJagIssuer.Policy.rules[Id](rules*).decide(req)

      val ok = dec match
        case IdJagIssuer.Decision.Grant(res, granted, cid) =>
          distinctR == List(res) &&
            clientIds == List(cid) &&
            granted.subsetOf(unionSc) &&
            (if reqScopes.isEmpty then granted == unionSc else granted == reqScopes.intersect(unionSc) && granted.nonEmpty)
        case IdJagIssuer.Decision.Deny("invalid_target", _) =>
          distinctR.isEmpty || distinctR.size >= 2
        case IdJagIssuer.Decision.Deny("invalid_scope", _) =>
          distinctR.size == 1 && reqScopes.nonEmpty && reqScopes.intersect(unionSc).isEmpty
        case IdJagIssuer.Decision.Deny("server_error", _) =>
          distinctR.size == 1 && clientIds.size >= 2
        case _ => false

      Prop.classify(dec.isInstanceOf[IdJagIssuer.Decision.Grant], "granted")(
        Prop.classify(distinctR.isEmpty, "denied-invalid-target")(
          Prop.classify(distinctR.size >= 2, "denied-ambiguous-resource")(
            Prop.classify(dec match { case IdJagIssuer.Decision.Deny("invalid_scope", _) => true; case _ => false }, "denied-invalid-scope")(
              Prop.classify(dec match { case IdJagIssuer.Decision.Deny("server_error", _) => true; case _ => false }, "denied-client-conflict")(
                Prop(emptyDeny && ok) :| s"rules=$rules reqRes=$reqRes reqScopes=$reqScopes dec=$dec"
              )
            )
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "IdJagIssuer.Policy.rules acr and maxAuthAge tightening is monotone toward insufficient_user_authentication with exact auth_time/iat boundary",
    Coverage.hit("both-grant"),
    Coverage.hit("tightened-to-insufficient"),
    Coverage.hit("exact-age-boundary")
  ) {
    val genCase =
      for
        now      <- Gen.choose(10000L, 50000L)
        ageSec   <- Gen.choose(10L, 300L)
        tightSec <- Gen.choose(0L, ageSec)
        authAt   <- Gen.oneOf(now - ageSec, now - ageSec - 1L, now - tightSec, now - tightSec - 1L, now)
        useAuthT <- Gen.oneOf(false, true)
        tokAcr   <- Gen.oneOf(None, Some("aal1"), Some("aal2"))
        looseAcr <- Gen.oneOf(Set.empty[String], Set("aal1", "aal2"))
        tightAcr <- Gen.oneOf(looseAcr, Set("aal2"))
      yield (now, ageSec, tightSec, authAt, useAuthT, tokAcr, looseAcr, tightAcr)

    forAll(genCase) { case (now, ageSec, tightSec, authAt, useAuthT, tokAcr, looseAcr, tightAcr) =>
      val raw = Json.fromJsonObject(
        JsonObject.fromIterable(
          tokAcr.map("acr" -> _.asJson).toList ++ Option.when(useAuthT)("auth_time" -> authAt.asJson)
        )
      )
      val id = TokenClaims(
        "https://sso.example",
        Some("alice"),
        List("cli"),
        exp = now + 3600L,
        iat = if useAuthT then Some(authAt - 500L) else Some(authAt),
        rawJson = raw
      )
      val req = IdJagIssuer.Request(id, "cli", "https://as.example", Some("https://rs.example/mcp"), Set("mcp:read"), now)
      val looseRule = IdJagIssuer.Rule("cli", "https://as.example", "https://rs.example/mcp", IdJagIssuer.Who.Anyone, Set("mcp:read"), acr = looseAcr, maxAuthAge = Some(ageSec.seconds))
      val tightRule = looseRule.copy(acr = tightAcr, maxAuthAge = Some(tightSec.seconds))

      val looseDec = IdJagIssuer.Policy.rules[Id](looseRule).decide(req)
      val tightDec = IdJagIssuer.Policy.rules[Id](tightRule).decide(req)

      val looseOk = looseDec.isInstanceOf[IdJagIssuer.Decision.Grant]
      val tightOk = tightDec.isInstanceOf[IdJagIssuer.Decision.Grant]
      // Tighter rule can never grant when looser rule denied
      val mono = !tightOk || looseOk
      val exactLoose =
        (looseAcr.isEmpty || tokAcr.exists(looseAcr.contains)) && (now - authAt <= ageSec)
      val expectedMatch = looseOk == exactLoose

      Prop.classify(looseOk && tightOk, "both-grant")(
        Prop.classify(looseOk && !tightOk, "tightened-to-insufficient")(
          Prop.classify(now - authAt == ageSec, "exact-age-boundary")(
            Prop(mono && expectedMatch)
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "IdJagIssuer.Who.EmailDomains requires email_verified=true and exact case-insensitive domain after single @",
    Coverage.hit("email-accepted"),
    Coverage.hit("email-unverified-rejected"),
    Coverage.hit("email-malformed-rejected"),
    Coverage.hit("email-wrong-domain-rejected")
  ) {
    val who = IdJagIssuer.Who.EmailDomains(Set("Example.COM", "corp.org"))
    val genEmailCase: Gen[(String, Boolean, Option[String])] = Gen.oneOf(
      Gen.oneOf("alice@example.com", "bob@EXAMPLE.COM", "carol@Corp.Org").map(e => ("email-accepted", true, Some(e))),
      Gen.oneOf("alice@example.com", "bob@corp.org").map(e => ("email-unverified-rejected", false, Some(e))),
      Gen.oneOf("", "@example.com", "alice@", "a@b@example.com", "no-at-sign").map(e => ("email-malformed-rejected", true, Some(e))),
      Gen.oneOf("alice@evil.example.com", "alice@notexample.com", "alice@other.net").map(e => ("email-wrong-domain-rejected", true, Some(e)))
    )
    forAll(genEmailCase) { case (tag, verified, emailOpt) =>
      val raw = Json.fromJsonObject(
        JsonObject.fromIterable(
          List("email_verified" -> verified.asJson) ++ emailOpt.map("email" -> _.asJson)
        )
      )
      val claims = TokenClaims("https://sso.example", Some("u"), List("cli"), exp = 2000L, rawJson = raw)
      val res    = who.covers(claims)
      val ok     = if tag == "email-accepted" then res else !res
      Prop.classify(true, tag)(Prop(ok) :| s"tag=$tag verified=$verified email=$emailOpt res=$res")
    }
  }

  propertyWithCoverage(
    "IdJagIssuer.idTokenProfile rejects at+jwt, oauth-id-jag+jwt, non-ID payload typ, and scope/scp claims",
    Coverage.hit("id-token-accepted"),
    Coverage.hit("header-typ-rejected"),
    Coverage.hit("payload-typ-rejected"),
    Coverage.hit("scope-claim-rejected")
  ) {
    val genIdCase: Gen[(String, Option[String], Option[Json], Option[(String, Json)])] = Gen.oneOf(
      Gen.oneOf(None, Some("JWT"), Some("jwt")).flatMap(h =>
        Gen.oneOf(None, Some(Json.fromString("ID"))).map(p => ("id-token-accepted", h, p, None))
      ),
      Gen.oneOf("at+jwt", "AT+JWT", "application/at+jwt", EnterpriseAuth.IdJagTyp, s"application/${EnterpriseAuth.IdJagTyp}")
        .map(h => ("header-typ-rejected", Some(h), None, None)),
      Gen.oneOf(Json.fromString("Bearer"), Json.fromString("Refresh"), Json.fromString("DPoP"), Json.fromInt(1))
        .map(p => ("payload-typ-rejected", Some("JWT"), Some(p), None)),
      Gen.oneOf("scope" -> "read".asJson, "scp" -> List("read").asJson)
        .map(sc => ("scope-claim-rejected", Some("JWT"), Some(Json.fromString("ID")), Some(sc)))
    )

    forAll(genIdCase) { case (tag, hdrTyp, payTyp, scopeEntry) =>
      val hdr = JsonObject.fromIterable(List("alg" -> "RS256".asJson) ++ hdrTyp.map("typ" -> _.asJson))
      val pay = Json.fromJsonObject(
        JsonObject.fromIterable(
          List("iss" -> "https://sso.example".asJson, "sub" -> "u".asJson) ++
            payTyp.map("typ" -> _) ++
            scopeEntry.toList
        )
      )
      val parts = Jwt.JwtParts(hdr, pay, "a.b", Array.emptyByteArray, "RS256", None)
      val res   = IdJagIssuer.idTokenProfile.accepts(parts, pay)
      val ok    = if tag == "id-token-accepted" then res.isRight else res.isLeft
      Prop.classify(true, tag)(Prop(ok) :| s"tag=$tag res=$res")
    }
  }

  // ---------------------------------------------------------------------------
  // Negative Controls (Broken Mutants Must Be Rejected)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant: joseToDer accepting zero r/s (CVE-2022-21449) is rejected",
    forAll(Gen.oneOf(true, false)) { zeroR =>
      val zeros = Array.fill[Byte](32)(0)
      val ones  = Array.fill[Byte](32)(1)
      val raw   = if zeroR then zeros ++ ones else ones ++ zeros
      // Buggy mutant: skips r == 0 || s == 0 check
      val buggy: Option[Array[Byte]] = if raw.length == 64 then Some(Array(0x30.toByte)) else None
      Prop(buggy.isEmpty)
    }
  )

  assertLawRejects(
    "mutant: DpopNonce ignoring binding is rejected by bound round-trip law",
    forAll(Gen.choose(10000L, 50000L), Gen.alphaNumStr.suchThat(_.nonEmpty)) { (now, b) =>
      val dn    = DpopNonce.fromKey(key32A).fold(e => fail(e), identity)
      val nonce = dn.issueAt(now, None) // Buggy: ignored requested binding Some(b)
      Prop(dn.verifyAt(nonce, now, Some(b)) == Right(now))
    }
  )

  assertLawRejects(
    "mutant: ReplayCache evicting live entries when full is rejected by state-machine law",
    {
      object EvictingReplayCommands extends Commands:
        final case class Model(entries: Set[String])
        override type State = Model
        override type Sut   = scala.collection.mutable.LinkedHashSet[String]
        override def canCreateNewSut(ns: State, is: Iterable[State], rs: Iterable[Sut]): Boolean = true
        override def initialPreCondition(state: State): Boolean = true
        override def newSut(state: State): Sut = scala.collection.mutable.LinkedHashSet.empty
        override def destroySut(sut: Sut): Unit = ()
        override def genInitialState: Gen[State] = Gen.const(Model(Set.empty))
        private val cap = 4
        private final case class Put(k: String) extends Command:
          override type Result = Boolean
          override def preCondition(state: State): Boolean = true
          override def run(sut: Sut): Boolean =
            if sut.contains(k) then false
            else
              // Buggy mutant: evicts oldest live entry when full!
              if sut.size >= cap then
                val _ = sut.remove(sut.head)
              val _ = sut.add(k)
              true
          override def nextState(state: State): State =
            if state.entries.contains(k) || state.entries.size >= cap then state
            else Model(state.entries + k)
          override def postCondition(state: State, result: Try[Boolean]): Prop =
            val expected = !state.entries.contains(k) && state.entries.size < cap
            Prop(result == Success(expected))
        override def genCommand(state: State): Gen[Command] =
          Gen.oneOf("k1", "k2", "k3", "k4", "k5", "k6").map(Put(_))

      EvictingReplayCommands.property(threadCount = 1)
    }
  )
