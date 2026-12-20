package ironmcp
package events
package http

import cats.effect.{IO, Ref, Resource}
import io.github.iltotore.iron.autoRefine
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.headers.`Content-Type`
import org.typelevel.ci.CIString

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.net.{Inet6Address, InetAddress, ServerSocket}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.atomic.AtomicInteger
import javax.net.ssl.SSLHandshakeException

class SsrfGuardSuite extends CatsEffectSuite:

  private def ip(s: String): InetAddress = InetAddress.getByName(s)

  private def rawIpv6(bytes: Array[Byte]): InetAddress =
    Inet6Address.getByAddress(null, bytes, -1)

  test("isGloballyRoutable rejects all IANA IPv4 special-purpose ranges"):
    val blocked = List(
      "0.0.0.0",         // 0.0.0.0/8
      "0.255.255.255",
      "10.0.0.1",        // 10.0.0.0/8
      "10.255.255.254",
      "100.64.0.1",      // 100.64.0.0/10 (CGNAT)
      "100.127.255.254",
      "127.0.0.1",       // 127.0.0.0/8 (loopback)
      "127.255.255.254",
      "169.254.0.1",     // 169.254.0.0/16 (link-local)
      "169.254.169.254", // cloud metadata
      "172.16.0.1",      // 172.16.0.0/12
      "172.31.255.254",
      "192.0.0.1",       // 192.0.0.0/24
      "192.0.2.1",       // 192.0.2.0/24 (TEST-NET-1)
      "192.88.99.1",     // 192.88.99.0/24
      "192.168.0.1",     // 192.168.0.0/16
      "192.168.255.254",
      "198.18.0.1",      // 198.18.0.0/15
      "198.19.255.254",
      "198.51.100.42",   // 198.51.100.0/24 (TEST-NET-2)
      "203.0.113.99",    // 203.0.113.0/24 (TEST-NET-3)
      "224.0.0.1",       // 224.0.0.0/4 (multicast)
      "239.255.255.255",
      "240.0.0.1",       // 240.0.0.0/4 (reserved)
      "255.255.255.255"  // broadcast
    )
    blocked.foreach { addr =>
      assert(!SsrfGuard.isGloballyRoutable(ip(addr)), s"expected IPv4 $addr to be blocked")
    }

  test("isGloballyRoutable accepts public IPv4 addresses including range boundaries"):
    val allowed = List(
      "1.1.1.1",
      "8.8.8.8",
      "93.184.216.34",
      "100.63.255.255",
      "100.128.0.1",
      "172.15.255.255",
      "172.32.0.1",
      "198.17.255.255",
      "198.20.0.1",
      "223.255.255.254"
    )
    allowed.foreach { addr =>
      assert(SsrfGuard.isGloballyRoutable(ip(addr)), s"expected public IPv4 $addr to be allowed")
    }

  test("isGloballyRoutable rejects all IANA IPv6 special-purpose ranges and non-routable IPv4-mapped addresses"):
    val blocked = List(
      "::",
      "::1",
      "::169.254.169.254",  // deprecated IPv4-compatible ::/96 (RFC 4291)
      "::10.0.0.1",
      "::127.0.0.1",
      "::93.184.216.34",
      "::ffff:127.0.0.1",
      "::ffff:10.0.0.1",
      "::ffff:169.254.169.254",
      "::ffff:192.168.1.1",
      "::ffff:0:1.2.3.4",
      "64:ff9b::1.2.3.4",
      "64:ff9b:1::1",
      "100::1",
      "2001:db8::1",
      "2001:2::1",
      "2001:10::1",
      "2001:1f:ffff::1",
      "2001:20::1",
      "2001:2f:ffff::1",
      "2001::1",
      "2001:1::1",          // 2001::/23 IETF Protocol Assignments
      "2002:7f00:1::1",     // 2002::/16 6to4 embedding 127.0.0.1
      "2002:a9fe:a9fe::1",  // 2002::/16 6to4 embedding 169.254.169.254
      "fc00::1",
      "fd12:3456:789a::1",
      "fe80::1",
      "febf::1",
      "fec0::1",
      "ff02::1",
      "ff0e::1"
    )
    blocked.foreach { addr =>
      assert(!SsrfGuard.isGloballyRoutable(ip(addr)), s"expected IPv6 $addr to be blocked")
    }

    // Explicit 16-byte Inet6Address IPv4-mapped loopback ::ffff:127.0.0.1 (bypasses Java's Inet4Address unwrapping)
    val mappedLoopback = rawIpv6(
      Array[Byte](0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xff.toByte, 0xff.toByte, 127, 0, 0, 1)
    )
    val mappedMetadata = rawIpv6(
      Array[Byte](0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xff.toByte, 0xff.toByte, 169.toByte, 254.toByte, 169.toByte, 254.toByte)
    )
    val compatMetadata = rawIpv6(
      Array[Byte](0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 169.toByte, 254.toByte, 169.toByte, 254.toByte)
    )
    val compatPrivate = rawIpv6(
      Array[Byte](0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 10, 0, 0, 1)
    )
    assert(!SsrfGuard.isGloballyRoutable(mappedLoopback))
    assert(!SsrfGuard.isGloballyRoutable(mappedMetadata))
    assert(!SsrfGuard.isGloballyRoutable(compatMetadata))
    assert(!SsrfGuard.isGloballyRoutable(compatPrivate))

  test("isGloballyRoutable accepts public IPv6 unicast addresses"):
    val allowed = List(
      "2001:4860:4860::8888",
      "2606:4700:4700::1111",
      "2620:fe::fe"
    )
    allowed.foreach { addr =>
      assert(SsrfGuard.isGloballyRoutable(ip(addr)), s"expected public IPv6 $addr to be allowed")
    }

  test("resolveAndValidate rejects empty DNS, DNS errors, private IPs, and mixed public+private (DNS rebinding)"):
    val publicIp = ip("93.184.216.34")
    val loopback = ip("127.0.0.1")
    val metadata = ip("169.254.169.254")
    val ula      = ip("fd00::1")

    for
      emptyRes <- SsrfGuard.resolveAndValidate("hooks.example.com", SsrfGuard.Config.withResolver[IO](_ => IO.pure(Nil)))
      errRes   <- SsrfGuard.resolveAndValidate("hooks.example.com", SsrfGuard.Config.withResolver[IO](_ => IO.raiseError(new java.net.UnknownHostException("nx"))))
      mixed1   <- SsrfGuard.resolveAndValidate("hooks.example.com", SsrfGuard.Config.withResolver[IO](_ => IO.pure(List(publicIp, loopback))))
      mixed2   <- SsrfGuard.resolveAndValidate("hooks.example.com", SsrfGuard.Config.withResolver[IO](_ => IO.pure(List(publicIp, metadata))))
      mixed3   <- SsrfGuard.resolveAndValidate("hooks.example.com", SsrfGuard.Config.withResolver[IO](_ => IO.pure(List(publicIp, ula))))
      pubOk    <- SsrfGuard.resolveAndValidate("hooks.example.com", SsrfGuard.Config.withResolver[IO](_ => IO.pure(List(publicIp))))
      privOk   <- SsrfGuard.resolveAndValidate("hooks.example.com", SsrfGuard.Config.withResolver[IO](_ => IO.pure(List(loopback)), allowPrivateAddresses = true))
    yield
      assertEquals(emptyRes, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(errRes, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(mixed1, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(mixed2, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(mixed3, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(pubOk, Right(List(publicIp)))
      assertEquals(privOk, Right(List(loopback)))

  test("delivery-time DNS rebinding is blocked on the second resolution without opening a socket"):
    val calls = new AtomicInteger(0)
    val rebindingResolver: String => IO[List[InetAddress]] = _ =>
      IO(calls.incrementAndGet()).map {
        case 1 => List(ip("93.184.216.34"))
        case _ => List(ip("127.0.0.1"))
      }
    val cfg = SsrfGuard.Config[IO](dnsResolver = rebindingResolver)
    val transport = HttpWebhookTransport[IO](SsrfGuard.Config[IO](dnsResolver = _ => IO.pure(List(ip("127.0.0.1")))))
    for
      first    <- SsrfGuard.resolveAndValidate("rebind.example.com", cfg)
      second   <- SsrfGuard.resolveAndValidate("rebind.example.com", cfg)
      postBlk  <- transport.post("https://rebind.example.com/hook", Nil, Array.emptyByteArray)
      wkBlk    <- transport.getWellKnown("https://rebind.example.com")
    yield
      assertEquals(first, Right(List(ip("93.184.216.34"))))
      assertEquals(second, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(postBlk, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(wkBlk, Left(WebhookErrorCategory.ConnectionRefused))

  test("execute rejects non-https URLs, userinfo, and CR/LF header injection before calling DNS"):
    for
      dnsCalled <- Ref.of[IO, Int](0)
      cfg = SsrfGuard.Config.withResolver[IO](_ => dnsCalled.update(_ + 1).as(List(ip("93.184.216.34"))))
      rHttp     <- SsrfGuard.execute("POST", "http://hooks.example.com/cb", Nil, Some(Array.empty), cfg)
      rFtp      <- SsrfGuard.execute("GET", "ftp://hooks.example.com/cb", Nil, None, cfg)
      rUserInfo <- SsrfGuard.execute("POST", "https://user:pass@hooks.example.com/cb", Nil, Some(Array.empty), cfg)
      rBadHdr   <- SsrfGuard.execute("POST", "https://hooks.example.com/cb", List("X-Test" -> "bad\r\nEvil: 1"), Some(Array.empty), cfg)
      count     <- dnsCalled.get
    yield
      assertEquals(rHttp, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(rFtp, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(rUserInfo, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(rBadHdr, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(count, 0)

  test("exchangeHttp sends original Host header, handles 200 Content-Length and chunked, and refuses 3xx redirects"):
    val out = new ByteArrayOutputStream()
    val okResp =
      "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 19\r\n\r\n{\"challenge\":\"xyz\"}"
    val r1 = SsrfGuard.exchangeHttp(
      method = "POST",
      requestTarget = "/hooks/mcp?v=1",
      hostHeader = "hooks.example.com",
      headers = List("Content-Type" -> "application/json", "Host" -> "evil.spoof", "X-MCP-Subscription-Id" -> "sub_1"),
      body = Some("""{"hi":1}""".getBytes(UTF_8)),
      in = new ByteArrayInputStream(okResp.getBytes(UTF_8)),
      out = out,
      maxResponseBytes = 4096
    )
    val wireReq = out.toString(UTF_8)
    assert(wireReq.startsWith("POST /hooks/mcp?v=1 HTTP/1.1\r\n"))
    assert(wireReq.contains("Host: hooks.example.com\r\n"))
    assert(!wireReq.contains("evil.spoof"))
    assert(wireReq.contains("Connection: close\r\n"))
    assert(wireReq.contains("X-MCP-Subscription-Id: sub_1\r\n"))
    r1 match
      case Right(resp) =>
        assertEquals(resp.status, 200)
        assertEquals(new String(resp.body, UTF_8), """{"challenge":"xyz"}""")
      case Left(err) => fail(s"expected 200 OK, got $err")

    // Chunked transfer encoding
    val chunkedResp =
      "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\n{\"a\"\r\n3\r\n:1}\r\n0\r\n\r\n"
    val rChunked = SsrfGuard.exchangeHttp(
      method = "GET",
      requestTarget = "/.well-known/mcp-webhook-receiver.json",
      hostHeader = "hooks.example.com",
      headers = Nil,
      body = None,
      in = new ByteArrayInputStream(chunkedResp.getBytes(UTF_8)),
      out = new ByteArrayOutputStream(),
      maxResponseBytes = 4096
    )
    assertEquals(rChunked.map(r => new String(r.body, UTF_8)), Right("""{"a":1}"""))

    // 3xx redirects are NEVER followed and return sanitized Http4xx
    List(301, 302, 303, 307, 308).foreach { code =>
      val redirectResp =
        s"HTTP/1.1 $code Redirect\r\nLocation: https://169.254.169.254/latest/meta-data\r\nContent-Length: 10\r\n\r\nsecretbody"
      val res = SsrfGuard.exchangeHttp(
        method = "POST",
        requestTarget = "/hook",
        hostHeader = "hooks.example.com",
        headers = Nil,
        body = Some(Array.emptyByteArray),
        in = new ByteArrayInputStream(redirectResp.getBytes(UTF_8)),
        out = new ByteArrayOutputStream(),
        maxResponseBytes = 4096
      )
      assertEquals(res, Left(WebhookErrorCategory.Http4xx), s"redirect $code must fail without following")
    }

  test("exchangeHttp strips raw error bodies and headers on 4xx/5xx (keeping only Retry-After) and enforces maxResponseBytes"):
    val err429 =
      "HTTP/1.1 429 Too Many Requests\r\nRetry-After: 30\r\nX-Internal-Secret: leak\r\nContent-Length: 21\r\n\r\nstacktrace DB_PASS=42"
    val r429 = SsrfGuard.exchangeHttp(
      method = "POST",
      requestTarget = "/hook",
      hostHeader = "hooks.example.com",
      headers = Nil,
      body = Some(Array.emptyByteArray),
      in = new ByteArrayInputStream(err429.getBytes(UTF_8)),
      out = new ByteArrayOutputStream(),
      maxResponseBytes = 4096
    )
    r429 match
      case Right(resp) =>
        assertEquals(resp.status, 429)
        assert(!resp.isSuccess)
        assertEquals(resp.body.length, 0)
        assertEquals(resp.header("Retry-After"), Some("30"))
        assertEquals(resp.header("X-Internal-Secret"), None)
        assertEquals(SsrfGuard.requireSuccess(resp), Left(WebhookErrorCategory.Http4xx))
      case Left(err) => fail(s"expected sanitized 429 response, got $err")

    val err500 =
      "HTTP/1.1 500 Internal Server Error\r\nX-Trace: secret\r\nContent-Length: 12\r\n\r\nsensitive500"
    val r500 = SsrfGuard.exchangeHttp(
      method = "POST",
      requestTarget = "/hook",
      hostHeader = "hooks.example.com",
      headers = Nil,
      body = Some(Array.emptyByteArray),
      in = new ByteArrayInputStream(err500.getBytes(UTF_8)),
      out = new ByteArrayOutputStream(),
      maxResponseBytes = 4096
    )
    r500 match
      case Right(resp) =>
        assertEquals(resp.status, 500)
        assertEquals(resp.body.length, 0)
        assertEquals(resp.headers, Map.empty)
        assertEquals(SsrfGuard.requireSuccess(resp), Left(WebhookErrorCategory.Http5xx))
      case Left(err) => fail(s"expected sanitized 500 response, got $err")

    // Oversized 200 body rejected
    val bigOk = "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\n" + ("a" * 100)
    val rBig = SsrfGuard.exchangeHttp(
      method = "GET",
      requestTarget = "/hook",
      hostHeader = "hooks.example.com",
      headers = Nil,
      body = None,
      in = new ByteArrayInputStream(bigOk.getBytes(UTF_8)),
      out = new ByteArrayOutputStream(),
      maxResponseBytes = 32
    )
    assertEquals(rBig, Left(WebhookErrorCategory.Http5xx))

  test("categorizeThrowable and real loopback sockets categorize ConnectionRefused, TlsError, and Timeout"):
    assertEquals(SsrfGuard.categorizeThrowable(new SSLHandshakeException("bad cert")), WebhookErrorCategory.TlsError)
    assertEquals(
      SsrfGuard.categorizeThrowable(new RuntimeException(new java.net.SocketTimeoutException("timed out"))),
      WebhookErrorCategory.Timeout
    )
    assertEquals(
      SsrfGuard.categorizeThrowable(new java.net.ConnectException("refused")),
      WebhookErrorCategory.ConnectionRefused
    )

    val loopbackCfg = SsrfGuard.Config.withResolver[IO](
      dnsResolver = _ => IO.pure(List(InetAddress.getLoopbackAddress)),
      allowPrivateAddresses = true,
      connectTimeoutMs = 500,
      readTimeoutMs = 250
    )

    // 1. Closed port -> ConnectionRefused
    val closedPortTest = IO.blocking {
      val s = new ServerSocket(0, 1, InetAddress.getLoopbackAddress)
      val p = s.getLocalPort
      s.close()
      p
    }.flatMap { unusedPort =>
      SsrfGuard.execute("POST", s"https://webhook.test:$unusedPort/hook", Nil, Some(Array.emptyByteArray), loopbackCfg)
    }

    // 2. Plain TCP server sending non-TLS bytes -> TlsError
    val tlsFailureTest = Resource
      .make(IO.blocking(new ServerSocket(0, 1, InetAddress.getLoopbackAddress)))(s => IO.blocking(s.close()))
      .use { srv =>
        val port = srv.getLocalPort
        for
          fiber <- IO.blocking {
                     val sock = srv.accept()
                     try
                       sock.getOutputStream.write("HTTP/1.1 200 OK\r\n\r\n".getBytes(UTF_8))
                       sock.getOutputStream.flush()
                     finally sock.close()
                   }.attempt.start
          res <- SsrfGuard.execute("POST", s"https://webhook.test:$port/hook", Nil, Some(Array.emptyByteArray), loopbackCfg)
          _   <- fiber.join
        yield res
      }

    // 3. Silent TCP server stalling past readTimeoutMs -> Timeout
    val timeoutTest = Resource
      .make(IO.blocking(new ServerSocket(0, 1, InetAddress.getLoopbackAddress)))(s => IO.blocking(s.close()))
      .use { srv =>
        val port = srv.getLocalPort
        for
          fiber <- IO.blocking {
                     val sock = srv.accept()
                     try Thread.sleep(1000)
                     catch case _: InterruptedException => ()
                     finally sock.close()
                   }.attempt.start
          res <- SsrfGuard.execute("POST", s"https://webhook.test:$port/hook", Nil, Some(Array.emptyByteArray), loopbackCfg)
          _   <- fiber.cancel
        yield res
      }

    for
      rRefused <- closedPortTest
      rTls     <- tlsFailureTest
      rTimeout <- timeoutTest
    yield
      assertEquals(rRefused, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(rTls, Left(WebhookErrorCategory.TlsError))
      assertEquals(rTimeout, Left(WebhookErrorCategory.Timeout))

  test("HttpWebhookTransport.fromHttpApp refuses redirects, enforces https, and sanitizes errors"):
    for
      redirectFollowed <- Ref.of[IO, Boolean](false)
      app = HttpApp[IO] { req =>
              req.uri.path.renderString match
                case "/redirect" =>
                  IO.pure(
                    Response[IO](Status.Found)
                      .putHeaders(Header.Raw(CIString("Location"), "https://hooks.example.com/secret"))
                      .withEntity("redirect body")
                  )
                case "/secret" =>
                  redirectFollowed.set(true).as(Response[IO](Status.Ok).withEntity("leaked"))
                case "/err500" =>
                  IO.pure(
                    Response[IO](Status.InternalServerError)
                      .putHeaders(Header.Raw(CIString("X-Leak"), "1"), Header.Raw(CIString("Retry-After"), "12"))
                      .withEntity("raw error stack")
                  )
                case EventsExtension.WellKnownReceiverPath =>
                  IO.pure(
                    Response[IO](Status.Ok)
                      .withEntity("""{"receivers":["/hooks/"]}""")
                      .withContentType(`Content-Type`(MediaType.application.json))
                  )
                case _ =>
                  IO.pure(Response[IO](Status.NotFound).withEntity("not found secret"))
            }
      transport = HttpWebhookTransport.fromHttpApp[IO](app)
      rRedir   <- transport.post("https://hooks.example.com/redirect", Nil, Array.emptyByteArray)
      followed <- redirectFollowed.get
      r500     <- transport.post("https://hooks.example.com/err500", Nil, Array.emptyByteArray)
      rWkOk    <- transport.getWellKnown("https://hooks.example.com")
      rWkHttp  <- transport.getWellKnown("http://hooks.example.com")
      rWkInj   <- transport.getWellKnown("hooks.example.com/evil")
    yield
      assertEquals(rRedir, Left(WebhookErrorCategory.Http4xx))
      assertEquals(followed, false)
      r500 match
        case Right(resp) =>
          assertEquals(resp.status, 500)
          assertEquals(resp.body.length, 0)
          assertEquals(resp.header("Retry-After"), Some("12"))
          assertEquals(resp.header("X-Leak"), None)
        case Left(e) => fail(s"expected sanitized 500 WebhookHttpResponse, got $e")
      assertEquals(rWkOk.map(r => new String(r.body, UTF_8)), Right("""{"receivers":["/hooks/"]}"""))
      assertEquals(rWkHttp, Left(WebhookErrorCategory.ConnectionRefused))
      assertEquals(rWkInj, Left(WebhookErrorCategory.ConnectionRefused))
