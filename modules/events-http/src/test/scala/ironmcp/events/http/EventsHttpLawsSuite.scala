package ironmcp
package events
package http

import cats.effect.{IO, Ref}
import io.circe.Json
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.laws.*
import org.http4s.*
import org.http4s.headers.`Content-Type`
import org.http4s.implicits.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll
import org.typelevel.ci.CIString

import java.net.{Inet6Address, InetAddress}
import java.nio.charset.StandardCharsets.UTF_8
import java.security.PublicKey
import java.util.Base64

class EventsHttpLawsSuite extends LawSuite:

  // ---------------------------------------------------------------------------
  // Reference RFC 6890 IPv4 & IPv6 Special-Purpose CIDR Tables
  // ---------------------------------------------------------------------------

  private final case class RefCidr(name: String, prefix: Array[Byte], bits: Int):
    def matches(addr: Array[Byte]): Boolean =
      if addr.length != prefix.length then false
      else
        val full = bits / 8
        val rem  = bits % 8
        var i    = 0
        var eq   = true
        while i < full && eq do
          if addr(i) != prefix(i) then eq = false
          i += 1
        if !eq then false
        else if rem == 0 then true
        else
          val mask = (0xff << (8 - rem)) & 0xff
          (addr(full) & mask) == (prefix(full) & mask)

    def genAddress: Gen[Array[Byte]] =
      Gen.listOfN(prefix.length, Gen.choose(0, 255).map(_.toByte)).map { rand =>
        val out  = rand.toArray
        val full = bits / 8
        val rem  = bits % 8
        var i    = 0
        while i < full do
          out(i) = prefix(i)
          i += 1
        if rem > 0 then
          val mask = (0xff << (8 - rem)) & 0xff
          out(full) = ((prefix(full) & mask) | (out(full) & (~mask & 0xff))).toByte
        out
      }

  private def c4(name: String, a: Int, b: Int, c: Int, d: Int, bits: Int): RefCidr =
    RefCidr(name, Array(a.toByte, b.toByte, c.toByte, d.toByte), bits)

  private def c6(name: String, h0: Int, h1: Int, h2: Int, h3: Int, h4: Int, h5: Int, h6: Int, h7: Int, bits: Int): RefCidr =
    RefCidr(
      name,
      Array(
        ((h0 >>> 8) & 0xff).toByte, (h0 & 0xff).toByte,
        ((h1 >>> 8) & 0xff).toByte, (h1 & 0xff).toByte,
        ((h2 >>> 8) & 0xff).toByte, (h2 & 0xff).toByte,
        ((h3 >>> 8) & 0xff).toByte, (h3 & 0xff).toByte,
        ((h4 >>> 8) & 0xff).toByte, (h4 & 0xff).toByte,
        ((h5 >>> 8) & 0xff).toByte, (h5 & 0xff).toByte,
        ((h6 >>> 8) & 0xff).toByte, (h6 & 0xff).toByte,
        ((h7 >>> 8) & 0xff).toByte, (h7 & 0xff).toByte
      ),
      bits
    )

  /** All 15 RFC 6890 IPv4 special-purpose non-globally-routable CIDRs. */
  private val allSpecialV4: List[RefCidr] = List(
    c4("0/8", 0, 0, 0, 0, 8),
    c4("10/8", 10, 0, 0, 0, 8),
    c4("100.64/10", 100, 64, 0, 0, 10),
    c4("127/8", 127, 0, 0, 0, 8),
    c4("169.254/16", 169, 254, 0, 0, 16),
    c4("172.16/12", 172, 16, 0, 0, 12),
    c4("192.0.0/24", 192, 0, 0, 0, 24),
    c4("192.0.2/24", 192, 0, 2, 0, 24),
    c4("192.88.99/24", 192, 88, 99, 0, 24),
    c4("192.168/16", 192, 168, 0, 0, 16),
    c4("198.18/15", 198, 18, 0, 0, 15),
    c4("198.51.100/24", 198, 51, 100, 0, 24),
    c4("203.0.113/24", 203, 0, 113, 0, 24),
    c4("224/4", 224, 0, 0, 0, 4),
    c4("240/4", 240, 0, 0, 0, 4)
  )

  /** All IANA / RFC 6890 IPv6 special-purpose non-globally-routable CIDRs. */
  private val allSpecialV6: List[RefCidr] = List(
    c6("::/128", 0, 0, 0, 0, 0, 0, 0, 0, 128),
    c6("::1/128", 0, 0, 0, 0, 0, 0, 0, 1, 128),
    c6("::/96", 0, 0, 0, 0, 0, 0, 0, 0, 96),
    c6("::ffff:0:0:0/96", 0, 0, 0, 0, 0xffff, 0, 0, 0, 96),
    c6("64:ff9b::/96", 0x0064, 0xff9b, 0, 0, 0, 0, 0, 0, 96),
    c6("64:ff9b:1::/48", 0x0064, 0xff9b, 1, 0, 0, 0, 0, 0, 48),
    c6("100::/64", 0x0100, 0, 0, 0, 0, 0, 0, 0, 64),
    c6("2001::/23", 0x2001, 0x0000, 0, 0, 0, 0, 0, 0, 23),
    c6("2001:db8::/32", 0x2001, 0x0db8, 0, 0, 0, 0, 0, 0, 32),
    c6("2002::/16", 0x2002, 0x0000, 0, 0, 0, 0, 0, 0, 16),
    c6("fc00::/7", 0xfc00, 0, 0, 0, 0, 0, 0, 0, 7),
    c6("fe80::/10", 0xfe80, 0, 0, 0, 0, 0, 0, 0, 10),
    c6("fec0::/10", 0xfec0, 0, 0, 0, 0, 0, 0, 0, 10),
    c6("ff00::/8", 0xff00, 0, 0, 0, 0, 0, 0, 0, 8)
  )

  private val ipv4MappedPrefix: RefCidr = c6("::ffff:0:0/96", 0, 0, 0, 0, 0, 0xffff, 0, 0, 96)

  private val genRandomV4Bytes: Gen[Array[Byte]] =
    Gen.listOfN(4, Gen.choose(0, 255).map(_.toByte)).map(_.toArray)

  private val genSpecialV4Bytes: Gen[Array[Byte]] =
    Gen.oneOf(allSpecialV4).flatMap(_.genAddress)

  private val genMixedV4Bytes: Gen[Array[Byte]] =
    Gen.frequency(5 -> genSpecialV4Bytes, 5 -> genRandomV4Bytes)

  private val genRandomV6Bytes: Gen[Array[Byte]] =
    Gen.listOfN(16, Gen.choose(0, 255).map(_.toByte)).map(_.toArray)

  private val genPublicV6Bytes: Gen[Array[Byte]] =
    c6("public-2600/12", 0x2600, 0, 0, 0, 0, 0, 0, 0, 12).genAddress

  private def toIpv4Mapped(v4: Array[Byte]): InetAddress =
    val b = new Array[Byte](16)
    b(10) = 0xff.toByte
    b(11) = 0xff.toByte
    System.arraycopy(v4, 0, b, 12, 4)
    Inet6Address.getByAddress(null, b, -1)

  private val genSecret: Gen[WebhookSecret] =
    Gen
      .choose(WebhookSecret.MinBytes, WebhookSecret.MaxBytes)
      .flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray))
      .map(b => WebhookSecret.fromBytes(b).fold(e => throw new IllegalStateException(e), identity))

  private val genWebhookId: Gen[WebhookId] =
    Gen
      .choose(1, 16)
      .flatMap(n => Gen.listOfN(n, Gen.alphaNumChar))
      .map(cs => ("msg_" + cs.mkString).assume[WebhookIdC])

  // ---------------------------------------------------------------------------
  // 1. SsrfGuard.isGloballyRoutable: All 15 RFC 6890 IPv4 CIDRs + random 32-bit
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SsrfGuard.isGloballyRoutable (IPv4): exact agreement with all 15 RFC 6890 special-purpose CIDRs",
    Coverage.atLeast("ipv4-blocked", 0.20),
    Coverage.atLeast("ipv4-allowed", 0.20)
  ) {
    forAll(genMixedV4Bytes) { bytes =>
      val addr     = InetAddress.getByAddress(bytes)
      val actual   = SsrfGuard.isGloballyRoutable(addr)
      val expected = !allSpecialV4.exists(_.matches(bytes))
      Prop.classify(!expected, "ipv4-blocked")(
        Prop.classify(expected, "ipv4-allowed")(
          Prop(actual == expected) :| s"IPv4 ${addr.getHostAddress}: actual=$actual expected=$expected"
        )
      )
    }
  }

  test("SsrfGuard.isGloballyRoutable (IPv4): every one of the 15 RFC 6890 CIDRs has blocked samples"):
    allSpecialV4.foreach { cidr =>
      runCheckedProp(
        forAll(cidr.genAddress) { bytes =>
          val addr = InetAddress.getByAddress(bytes)
          Prop(!SsrfGuard.isGloballyRoutable(addr)) :| s"CIDR ${cidr.name} leaked ${addr.getHostAddress}"
        },
        coverage = Nil,
        params = lawParameters(scale = 0.2)
      )
    }

  // ---------------------------------------------------------------------------
  // 2. SsrfGuard.isGloballyRoutable: All IPv6 Special CIDRs + random 128-bit
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SsrfGuard.isGloballyRoutable (IPv6): exact agreement with all RFC 6890 IPv6 CIDRs + random 128-bit",
    Coverage.atLeast("ipv6-blocked", 0.20),
    Coverage.atLeast("ipv6-allowed", 0.20)
  ) {
    val genV6 = Gen.frequency(
      5 -> Gen.oneOf(allSpecialV6).flatMap(_.genAddress),
      3 -> genPublicV6Bytes,
      2 -> genRandomV6Bytes
    )

    forAll(genV6) { bytes =>
      val addr   = Inet6Address.getByAddress(null, bytes, -1)
      val actual = SsrfGuard.isGloballyRoutable(addr)
      val expected =
        if ipv4MappedPrefix.matches(bytes) then
          val v4 = Array(bytes(12), bytes(13), bytes(14), bytes(15))
          !allSpecialV4.exists(_.matches(v4))
        else !allSpecialV6.exists(_.matches(bytes))

      Prop.classify(!expected, "ipv6-blocked")(
        Prop.classify(expected, "ipv6-allowed")(
          Prop(actual == expected) :| s"IPv6 ${addr.getHostAddress}: actual=$actual expected=$expected"
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 3. IPv4-mapped IPv6 Homomorphism
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SsrfGuard.isGloballyRoutable: IPv4-mapped IPv6 homomorphism (::ffff:a.b.c.d == a.b.c.d)",
    Coverage.atLeast("mapped-allowed", 0.20),
    Coverage.atLeast("mapped-blocked", 0.20)
  ) {
    forAll(genMixedV4Bytes) { v4Bytes =>
      val v4Addr     = InetAddress.getByAddress(v4Bytes)
      val mappedAddr = toIpv4Mapped(v4Bytes)
      val r4         = SsrfGuard.isGloballyRoutable(v4Addr)
      val r6         = SsrfGuard.isGloballyRoutable(mappedAddr)
      Prop.classify(r4, "mapped-allowed")(
        Prop.classify(!r4, "mapped-blocked")(
          Prop(r6 == r4) :| s"::ffff:${v4Addr.getHostAddress}: mapped=$r6 != v4=$r4"
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 4. SsrfGuard.isIpLiteral (Hex / Octal / Single-Int / Trailing-Dot / IPv6)
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SsrfGuard.isIpLiteral: rejects dotted-quad, hex, octal, single-int, trailing-dot, and IPv6 literals; accepts DNS hostnames",
    Coverage.atLeast("literal-hex", 0.04),
    Coverage.atLeast("literal-single-int", 0.04),
    Coverage.atLeast("literal-octal", 0.04),
    Coverage.atLeast("literal-trailing-dot", 0.04),
    Coverage.atLeast("literal-ipv6", 0.04),
    Coverage.atLeast("dns-hostname", 0.10)
  ) {
    val genOctet = Gen.choose(0, 255)
    val genCase: Gen[(String, String, Boolean)] = Gen.frequency(
      2 -> (for (a, b, c, d) <- Gen.zip(genOctet, genOctet, genOctet, genOctet)
            yield (f"0x$a%02x.$b.$c.$d", "literal-hex", true)),
      2 -> Gen.choose(0L, 0xffffffffL).map(n => (n.toString, "literal-single-int", true)),
      2 -> (for (a, b, c, d) <- Gen.zip(genOctet, genOctet, genOctet, genOctet)
            yield (f"0$a%o.0$b%o.0$c%o.0$d%o", "literal-octal", true)),
      2 -> (for (a, b, c, d) <- Gen.zip(genOctet, genOctet, genOctet, genOctet)
            yield (s"$a.$b.$c.$d.", "literal-trailing-dot", true)),
      2 -> Gen.oneOf("::1", "[::1]", "2001:db8::1", "[fe80::1]", "::ffff:127.0.0.1").map(h => (h, "literal-ipv6", true)),
      4 -> (for
        sub <- Gen.oneOf("hooks", "api-1", "a0", "edge2")
        dom <- Gen.oneOf("example", "acme-corp", "webhook")
        tld <- Gen.oneOf("com", "org", "io", "dev")
      yield (s"$sub.$dom.$tld", "dns-hostname", false))
    )

    forAll(genCase) { (host, label, expected) =>
      val actual = SsrfGuard.isIpLiteral(host)
      Laws.tag(label)(Prop(actual == expected) :| s"isIpLiteral($host) = $actual, expected $expected")
    }
  }

  assertLawRejects(
    "SsrfGuard.isIpLiteral mutant: dotted-quad-only check misses hex/single-int/trailing-dot literals", {
      def buggyIsIpLiteral(host: String): Boolean =
        if host.contains(':') then true
        else
          val parts = host.split("\\.", -1)
          parts.length == 4 && parts.forall(p => p.nonEmpty && p.length <= 3 && p.forall(_.isDigit) && p.toIntOption.exists(n => n >= 0 && n <= 255))
      forAll(Gen.oneOf("0x7f.0.0.1", "2130706433", "127.0.0.1.", "0177.0.0.1")) { h =>
        Prop(buggyIsIpLiteral(h))
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 5. Mixed-DNS Fail-Closed resolveAndValidate
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SsrfGuard.resolveAndValidate: succeeds iff non-empty and (allowPrivate || all globally routable)",
    Coverage.atLeast("dns-empty", 0.05),
    Coverage.atLeast("dns-all-public", 0.05),
    Coverage.atLeast("dns-mixed-blocked", 0.05),
    Coverage.atLeast("dns-private-allowed", 0.05)
  ) {
    val genPublicIp  = Gen.oneOf("1.1.1.1", "8.8.8.8", "93.184.216.34", "2606:4700:4700::1111").map(InetAddress.getByName)
    val genPrivateIp = Gen.oneOf("127.0.0.1", "10.0.0.1", "169.254.169.254", "fc00::1", "::1").map(InetAddress.getByName)

    val genAddrs: Gen[List[InetAddress]] = Gen.frequency(
      2 -> Gen.const(Nil),
      3 -> Gen.choose(1, 3).flatMap(n => Gen.listOfN(n, genPublicIp)),
      3 -> (for
        pub  <- genPublicIp
        priv <- genPrivateIp
        flip <- Gen.oneOf(true, false)
      yield if flip then List(pub, priv) else List(priv, pub)),
      2 -> Gen.choose(1, 2).flatMap(n => Gen.listOfN(n, genPrivateIp))
    )

    forAll(genAddrs, Gen.oneOf(false, true)) { (addrs, allowPrivate) =>
      val rt       = TestRuntime(0L)
      val cfg      = SsrfGuard.Config.withResolver[IO](_ => IO.pure(addrs), allowPrivateAddresses = allowPrivate)
      val res      = rt.run(SsrfGuard.resolveAndValidate("hooks.example.com", cfg))
      val allPub   = addrs.forall(SsrfGuard.isGloballyRoutable)
      val expected = addrs.nonEmpty && (allowPrivate || allPub)
      val hasBoth  = addrs.exists(SsrfGuard.isGloballyRoutable) && addrs.exists(a => !SsrfGuard.isGloballyRoutable(a))

      Prop.classify(addrs.isEmpty, "dns-empty")(
        Prop.classify(addrs.nonEmpty && allPub && !allowPrivate, "dns-all-public")(
          Prop.classify(hasBoth && !allowPrivate, "dns-mixed-blocked")(
            Prop.classify(addrs.nonEmpty && !allPub && allowPrivate, "dns-private-allowed")(
              Prop(res.isRight == expected) :| s"addrs=$addrs allowPrivate=$allowPrivate res=$res expected=$expected"
            )
          )
        )
      )
    }
  }

  assertLawRejects(
    "SsrfGuard.resolveAndValidate mutant: exists(isGloballyRoutable) instead of forall passes mixed DNS", {
      val pub  = InetAddress.getByName("93.184.216.34")
      val priv = InetAddress.getByName("169.254.169.254")
      forAll(Gen.oneOf(List(pub, priv), List(priv, pub))) { addrs =>
        val buggyAllowed = addrs.nonEmpty && addrs.exists(SsrfGuard.isGloballyRoutable)
        Prop(!buggyAllowed)
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 6. URL / Header Injection, sanitizeErrorResponse, categorizeStatus
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SsrfGuard & HttpWebhookTransport: URL/header injection rejection",
    Coverage.atLeast("bad-scheme", 0.05),
    Coverage.atLeast("bad-userinfo", 0.05),
    Coverage.atLeast("bad-wellknown-injection", 0.05),
    Coverage.atLeast("bad-header-crlf", 0.05),
    Coverage.atLeast("clean-accepted", 0.10)
  ) {
    val genHost = Gen.oneOf("hooks.example.com", "cb.acme.org", "api.test:8443")
    val genCase = Gen.frequency(
      2 -> genHost.map(h => ("bad-scheme", () => SsrfGuard.parseHttpsUrl(s"http://$h/cb").isLeft && HttpWebhookTransport.wellKnownUrl(s"http://$h").isLeft)),
      2 -> genHost.map(h => ("bad-userinfo", () => SsrfGuard.parseHttpsUrl(s"https://u:p@$h/cb").isLeft && HttpWebhookTransport.wellKnownUrl(s"https://u:p@$h").isLeft)),
      2 -> genHost.flatMap(h =>
        Gen.oneOf(s"$h/evil", s"$h?a=1", s"$h#frag", s"https://$h/extra/path").map(raw =>
          ("bad-wellknown-injection", () => HttpWebhookTransport.wellKnownUrl(raw).isLeft)
        )
      ),
      2 -> Gen.oneOf(
        List("X-Test" -> "ok\r\nInjected: 1"),
        List("X-Bad\nName" -> "v"),
        List("X:Colon" -> "v"),
        List("" -> "v"),
        List("X-Null" -> "a\u0000b")
      ).map(hdrs => ("bad-header-crlf", () => !SsrfGuard.validateHeaders(hdrs))),
      3 -> genHost.map(h => (
        "clean-accepted",
        () =>
          SsrfGuard.parseHttpsUrl(s"https://$h/hooks/v1").isRight &&
            HttpWebhookTransport.wellKnownUrl(s"https://$h").exists(_.endsWith(EventsExtension.WellKnownReceiverPath)) &&
            SsrfGuard.validateHeaders(List("Content-Type" -> "application/json", "X-MCP-Subscription-Id" -> "sub_1"))
      ))
    )

    forAll(genCase) { (label, check) =>
      Laws.tag(label)(Prop(check()))
    }
  }

  propertyWithCoverage(
    "SsrfGuard.sanitizeErrorResponse: empties body, keeps at most Retry-After, never leaks canary secrets",
    Coverage.atLeast("has-retry-after", 0.25),
    Coverage.atLeast("no-retry-after", 0.25)
  ) {
    val genCase = for
      status   <- Gen.oneOf(400, 401, 403, 404, 410, 413, 429, 500, 502, 503)
      canary   <- GenUtil.canarySecret
      retryOpt <- Gen.frequency(1 -> Gen.const(Option.empty[String]), 1 -> Gen.choose(1, 120).map(v => Some(v.toString)))
      retryKey <- Gen.oneOf("Retry-After", "retry-after", "RETRY-AFTER")
    yield (status, canary, retryOpt, retryKey)

    forAll(genCase) { (status, canary, retryOpt, retryKey) =>
      val rawHeaders = Map(
        "X-Internal-Secret" -> canary,
        "Set-Cookie"        -> s"sid=$canary",
        "Location"          -> s"https://internal/$canary"
      ) ++ retryOpt.map(v => retryKey -> v).toMap

      val sanitized = SsrfGuard.sanitizeErrorResponse(status, rawHeaders)
      val emptyBody = sanitized.body.isEmpty
      val keysOk    = sanitized.headers.keySet.subsetOf(Set("Retry-After"))
      val retryOk   = sanitized.header("Retry-After") == retryOpt
      val noLeak    = !sanitized.headers.values.exists(_.contains(canary))

      Prop.classify(retryOpt.isDefined, "has-retry-after")(
        Prop.classify(retryOpt.isEmpty, "no-retry-after")(
          Prop(emptyBody && keysOk && retryOk && noLeak && sanitized.status == status)
        )
      )
    }
  }

  propertyWithCoverage(
    "SsrfGuard.categorizeStatus: total over all Int; 2xx->None, 3xx->Http4xx (no redirects), 4xx->Http4xx, 5xx->Http5xx",
    Coverage.atLeast("2xx", 0.05),
    Coverage.atLeast("3xx-blocked", 0.10),
    Coverage.atLeast("4xx", 0.05),
    Coverage.atLeast("5xx", 0.05),
    Coverage.atLeast("other", 0.05)
  ) {
    val genStatus = Gen.frequency(
      2 -> Gen.choose(200, 299),
      3 -> Gen.choose(300, 399),
      2 -> Gen.choose(400, 499),
      2 -> Gen.choose(500, 599),
      2 -> Gen.oneOf(Gen.choose(0, 199), Gen.choose(600, 999), GenUtil.boundaryInts)
    )

    forAll(genStatus) { code =>
      val cat = SsrfGuard.categorizeStatus(code)
      val (label, expected) =
        if code >= 200 && code < 300 then ("2xx", None)
        else if code >= 300 && code < 400 then ("3xx-blocked", Some(WebhookErrorCategory.Http4xx))
        else if code >= 400 && code < 500 then ("4xx", Some(WebhookErrorCategory.Http4xx))
        else if code >= 500 && code < 600 then ("5xx", Some(WebhookErrorCategory.Http5xx))
        else ("other", Some(WebhookErrorCategory.ConnectionRefused))
      Laws.tag(label)(Prop(cat == expected) :| s"categorizeStatus($code) = $cat, expected $expected")
    }
  }

  assertLawRejects(
    "SsrfGuard.categorizeStatus mutant: treating 3xx redirects as success fails no-redirect law", {
      def buggyCategorize(status: Int): Option[WebhookErrorCategory] =
        if status >= 200 && status < 400 then None else Some(WebhookErrorCategory.Http5xx)
      forAll(Gen.choose(300, 399)) { code =>
        Prop(buggyCategorize(code).contains(WebhookErrorCategory.Http4xx))
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 7. Ed25519WebhookSigner Laws
  // ---------------------------------------------------------------------------

  private val signerA = Ed25519WebhookSigner.generate("ed-law-a")
  private val signerB = Ed25519WebhookSigner.generate("ed-law-b")

  propertyWithCoverage(
    "Ed25519WebhookSigner: sign/verify round-trip and tamper rejection (body, id, ts, sig, wrong key)",
    Coverage.atLeast("tamper-body", 0.05),
    Coverage.atLeast("tamper-id", 0.05),
    Coverage.atLeast("tamper-ts", 0.05),
    Coverage.atLeast("tamper-sig", 0.05),
    Coverage.atLeast("tamper-key", 0.05)
  ) {
    val genCase = for
      id   <- genWebhookId
      ts   <- Gen.choose(1000L, 2_000_000_000L)
      body <- Gen.choose(1, 96).flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray))
      idx  <- Gen.choose(0, body.length - 1)
      mode <- Gen.oneOf("body", "id", "ts", "sig", "key")
    yield (id, ts, body, idx, mode)

    forAll(genCase) { (id, ts, body, idx, mode) =>
      val sig      = signerA.sign(id, ts, body)
      val bare     = sig.stripPrefix("v1a,")
      val roundOk  = sig.startsWith("v1a,") &&
        Ed25519WebhookSigner.verify(signerA.publicKey, id, ts, body, sig) &&
        Ed25519WebhookSigner.verify(signerA.publicKey, id, ts, body, bare)

      val tamperRejected = mode match
        case "body" =>
          val t = body.clone()
          t(idx) = (t(idx) ^ 0x01).toByte
          !Ed25519WebhookSigner.verify(signerA.publicKey, id, ts, t, sig)
        case "id" =>
          val otherId = ((id: String) + "z").assume[WebhookIdC]
          !Ed25519WebhookSigner.verify(signerA.publicKey, otherId, ts, body, sig)
        case "ts" =>
          !Ed25519WebhookSigner.verify(signerA.publicKey, id, ts + 1L, body, sig)
        case "sig" =>
          val raw = Base64.getDecoder.decode(bare)
          raw(0) = (raw(0) ^ 0xff).toByte
          !Ed25519WebhookSigner.verify(signerA.publicKey, id, ts, body, "v1a," + Base64.getEncoder.encodeToString(raw))
        case _ =>
          !Ed25519WebhookSigner.verify(signerB.publicKey, id, ts, body, sig)

      Laws.tag(s"tamper-$mode")(Prop(roundOk && tamperRejected))
    }
  }

  propertyWithCoverage(
    "Ed25519WebhookSigner: JWK round-trip and private-key ('d') refusal",
    Coverage.atLeast("jwk-roundtrip-ok", 0.9)
  ) {
    val genKid = Gen.choose(1, 16).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))
    forAll(genKid, genWebhookId, Gen.choose(1000L, 2_000_000_000L)) { (kid, id, ts) =>
      val signer   = Ed25519WebhookSigner.generate(kid)
      val jwk      = signer.jwk
      val decoded  = Ed25519WebhookSigner.fromJwk(jwk)
      val refusedD = Ed25519WebhookSigner.fromJwk(jwk.add("d", Json.fromString("secret_private_key"))).isLeft
      val body     = s"payload-$kid".getBytes(UTF_8)
      val sig      = signer.sign(id, ts, body)
      val ok = decoded match
        case Right(pub: PublicKey) =>
          java.util.Arrays.equals(pub.getEncoded, signer.publicKey.getEncoded) &&
            Ed25519WebhookSigner.verify(pub, id, ts, body, sig) &&
            refusedD
        case Left(_) => false

      Prop.classify(ok, "jwk-roundtrip-ok")(Prop(ok))
    }
  }

  assertLawRejects(
    "Ed25519WebhookSigner mutant: accepting JWK with private field 'd' fails private-key refusal", {
      val jwkWithD = signerA.jwk.add("d", Json.fromString("leaked_private"))
      forAll(Gen.const(jwkWithD)) { jwk =>
        // Broken mutant ignores 'd' field and strips it before decoding
        val buggyDecode = Ed25519WebhookSigner.fromJwk(jwk.remove("d"))
        Prop(buggyDecode.isLeft)
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 8. WebhookReceiverRoutes: Anti-Oracle (503/425) & 413 Body-Cap Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "WebhookReceiverRoutes: anti-oracle law (unbound subscription returns unknownSubscriptionStatus regardless of JSON validity)",
    Coverage.atLeast("valid-json", 0.25),
    Coverage.atLeast("invalid-json", 0.25)
  ) {
    val genCase = for
      subId      <- Gen.choose(1, 12).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(cs => "sub_" + cs.mkString))
      whId       <- genWebhookId
      wrongSec   <- genSecret
      pendingSec <- genSecret.suchThat(_ != wrongSec)
      unkStatus  <- Gen.oneOf(Status.ServiceUnavailable, Status.TooEarly)
      isValid    <- Gen.oneOf(true, false)
      rawBody <-
        if isValid then
          Gen.oneOf(
            """{"type":"gap","cursor":null}""",
            """{"type":"verification","challenge":"c1"}""",
            """{"eventId":"e1","name":"n","timestamp":"2026-12-17T12:00:00Z","data":{}}"""
          ).map(_.getBytes(UTF_8))
        else
          Gen.oneOf(
            "not-json{{{",
            "[]",
            "\"just-a-string\"",
            "",
            "\u0000\u0001\u0002garbage"
          ).map(_.getBytes(UTF_8))
    yield (subId, whId, wrongSec, pendingSec, unkStatus, isValid, rawBody)

    forAll(genCase) { (subId, whId, wrongSec, pendingSec, unkStatus, isValid, rawBody) =>
      val rt = TestRuntime(0L)
      val (status, deliveredCount) = rt.run(
        for
          now    <- IO.realTime.map(_.toSeconds)
          lookup <- SecretLookup.inMemory[IO]
          _      <- lookup.addPending(pendingSec)
          deliv  <- Ref.of[IO, Int](0)
          cfg     = WebhookReceiverRoutes.Config[IO](unknownSubscriptionStatus = unkStatus)
          app     = WebhookReceiverRoutes.routes[IO](lookup, cfg)(_ => deliv.update(_ + 1)).orNotFound
          sig     = WebhookSigning.sign(wrongSec, whId, now, rawBody)
          req = Request[IO](Method.POST, uri"/webhooks/mcp")
                  .withEntity(rawBody)
                  .withContentType(`Content-Type`(MediaType.application.json))
                  .putHeaders(
                    Header.Raw(CIString(WebhookSigning.WebhookIdHeader), whId: String),
                    Header.Raw(CIString(WebhookSigning.WebhookTimestampHeader), now.toString),
                    Header.Raw(CIString(WebhookSigning.WebhookSignatureHeader), sig),
                    Header.Raw(CIString(EventsExtension.SubscriptionIdHeader), subId)
                  )
          resp <- app.run(req)
          cnt  <- deliv.get
        yield (resp.status, cnt)
      )

      val label = if isValid then "valid-json" else "invalid-json"
      Laws.tag(label)(
        Prop(status == unkStatus && deliveredCount == 0) :|
          s"expected $unkStatus with 0 deliveries, got status=$status deliveries=$deliveredCount"
      )
    }
  }

  propertyWithCoverage(
    "WebhookReceiverRoutes: 413 body-cap law (bodies > maxBodyBytes ALWAYS return 413 before signature/JSON work)",
    Coverage.atLeast("oversized-413", 0.25),
    Coverage.atLeast("at-cap-not-413", 0.25)
  ) {
    val genCase = for
      cap        <- Gen.oneOf(16, 64, 256)
      isOver     <- Gen.oneOf(true, false)
      extra      <- if isOver then Gen.choose(1, 64) else Gen.choose(0, cap)
      bodyLen     = if isOver then cap + extra else extra
      hasHeaders <- Gen.oneOf(true, false)
      sec        <- genSecret
    yield (cap, isOver, bodyLen, hasHeaders, sec)

    forAll(genCase) { (cap, isOver, bodyLen, hasHeaders, sec) =>
      val rt   = TestRuntime(0L)
      val body = Array.fill[Byte](bodyLen)('x'.toByte)
      val (status, deliveredCount) = rt.run(
        for
          now    <- IO.realTime.map(_.toSeconds)
          lookup <- SecretLookup.inMemory[IO]
          _      <- lookup.bind("sub_cap", sec)
          deliv  <- Ref.of[IO, Int](0)
          cfg     = WebhookReceiverRoutes.Config[IO](maxBodyBytes = cap)
          app     = WebhookReceiverRoutes.routes[IO](lookup, cfg)(_ => deliv.update(_ + 1)).orNotFound
          baseReq = Request[IO](Method.POST, uri"/webhooks/mcp").withEntity(body)
          req =
            if hasHeaders then
              val whId: WebhookId = "msg_cap"
              val sig             = WebhookSigning.sign(sec, whId, now, body)
              baseReq.putHeaders(
                Header.Raw(CIString(WebhookSigning.WebhookIdHeader), whId: String),
                Header.Raw(CIString(WebhookSigning.WebhookTimestampHeader), now.toString),
                Header.Raw(CIString(WebhookSigning.WebhookSignatureHeader), sig),
                Header.Raw(CIString(EventsExtension.SubscriptionIdHeader), "sub_cap")
              )
            else baseReq
          resp <- app.run(req)
          cnt  <- deliv.get
        yield (resp.status, cnt)
      )

      val ok =
        if isOver then status == Status.PayloadTooLarge && deliveredCount == 0
        else status != Status.PayloadTooLarge

      Prop.classify(isOver, "oversized-413")(
        Prop.classify(!isOver, "at-cap-not-413")(
          Prop(ok) :| s"cap=$cap bodyLen=$bodyLen isOver=$isOver status=$status delivered=$deliveredCount"
        )
      )
    }
  }
