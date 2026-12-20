package ironmcp
package auth

import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import com.sun.net.httpserver.{HttpsConfigurator, HttpsServer}
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.net.{InetAddress, InetSocketAddress}
import java.nio.charset.StandardCharsets.UTF_8
import java.security.KeyStore
import javax.net.ssl.{KeyManagerFactory, SSLContext, TrustManagerFactory}

/** `ClientMetadataDocument.fetch` over real TLS on loopback. The server listens
  * on 127.0.0.2 only, while the system resolves `localhost` to 127.0.0.1 (or
  * ::1): a fetch succeeds only if it connects to the address that was checked.
  */
class PinnedHttpsSuite extends CatsEffectSuite:
  import ClientMetadataDocument.{FetchConfig, FetchError}

  private def ip(last: Int) = InetAddress.getByAddress(Array[Byte](127, 0, 0, last.toByte))

  /** A context that presents, and trusts, the self-signed certificate in `name`. */
  private def tls(name: String): SSLContext =
    val password = "changeit".toCharArray
    val store    = KeyStore.getInstance("PKCS12")
    val in       = getClass.getResourceAsStream(s"/pinned-$name.p12")
    try store.load(in, password)
    finally in.close()
    val keys = KeyManagerFactory.getInstance(KeyManagerFactory.getDefaultAlgorithm)
    keys.init(store, password)
    val trust = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
    val anchors = KeyStore.getInstance("PKCS12")
    anchors.load(null, null)
    anchors.setCertificateEntry("k", store.getCertificate("k"))
    trust.init(anchors)
    val context = SSLContext.getInstance("TLS")
    context.init(keys.getKeyManagers, trust.getTrustManagers, null)
    context

  /** Serves `reply(clientId)` at `/client.json`; gives the client id and the `Host` headers seen. */
  private def server(certificate: String, status: Int = 200)(reply: String => String): Resource[IO, (String, Ref[IO, List[String]])] =
    for
      hosts <- Resource.eval(Ref.of[IO, List[String]](Nil))
      port <- Resource
        .make(IO.blocking {
          val s = HttpsServer.create(new InetSocketAddress(ip(2), 0), 0)
          s.setHttpsConfigurator(new HttpsConfigurator(tls(certificate)))
          s
        })(s => IO.blocking(s.stop(0)))
        .evalMap { s =>
          IO.blocking {
            val port = s.getAddress.getPort
            s.createContext(
              "/",
              exchange =>
                import cats.effect.unsafe.implicits.global
                hosts.update(exchange.getRequestHeaders.getFirst("Host") :: _).unsafeRunSync()
                val body = reply(s"https://localhost:$port/client.json").getBytes(UTF_8)
                exchange.getResponseHeaders.add("Content-Type", "application/json")
                if status >= 300 && status < 400 then exchange.getResponseHeaders.add("Location", "/elsewhere")
                exchange.sendResponseHeaders(status, body.length.toLong)
                exchange.getResponseBody.write(body)
                exchange.close()
            )
            s.start()
            port
          }
        }
    yield (s"https://localhost:$port/client.json", hosts)

  private def document(id: String): String = ClientMetadataDocument(id, "App", List("http://127.0.0.1/cb")).asJson.noSpaces

  private def config(addresses: InetAddress*): FetchConfig[IO] =
    FetchConfig(dnsResolver = _ => IO.pure(addresses.toList), allowLoopback = true)

  test("connects to the checked address, not to what the host resolves to, and keeps the hostname"):
    server("localhost")(document).use { (id, hosts) =>
      for
        result <- ClientMetadataDocument.fetchPinned[IO](id, config(ip(2)), Some(tls("localhost")))
        seen   <- hosts.get
      yield
        assertEquals(result.map(_.client_id), Right(id))
        assertEquals(seen, List(id.stripPrefix("https://").stripSuffix("/client.json")))
    }

  test("the host is resolved once: a second, private answer is never asked for"):
    server("localhost")(document).use { (id, _) =>
      for
        lookups <- Ref.of[IO, Int](0)
        rebinding = FetchConfig[IO](
          dnsResolver = _ => lookups.getAndUpdate(_ + 1).map(n => if n == 0 then List(ip(2)) else List(ip(3))),
          allowLoopback = true
        )
        result <- ClientMetadataDocument.fetchPinned[IO](id, rebinding, Some(tls("localhost")))
        n      <- lookups.get
      yield
        assert(result.isRight, result.toString)
        assertEquals(n, 1)
    }

  test("tries the next checked address when one refuses the connection"):
    server("localhost")(document).use { (id, _) =>
      ClientMetadataDocument.fetchPinned[IO](id, config(ip(3), ip(2)), Some(tls("localhost"))).map(r => assert(r.isRight, r.toString))
    }

  test("the certificate must be trusted and must name the host"):
    for
      untrusted <- server("localhost")(document).use((id, _) => ClientMetadataDocument.fetchPinned[IO](id, config(ip(2)), None))
      misnamed  <- server("other")(document).use((id, _) => ClientMetadataDocument.fetchPinned[IO](id, config(ip(2)), Some(tls("other"))))
    yield
      assert(untrusted.left.exists(_.isInstanceOf[FetchError.NetworkError]), untrusted.toString)
      assert(misnamed.left.exists(_.isInstanceOf[FetchError.NetworkError]), misnamed.toString)

  test("redirects are refused and a long body is cut off"):
    for
      (redirect, requests) <- server("localhost", status = 302)(document).use { (id, hosts) =>
        (ClientMetadataDocument.fetchPinned[IO](id, config(ip(2)), Some(tls("localhost"))), hosts.get).tupled
      }
      long <- server("localhost")(_ => "x" * 100000).use((id, _) =>
        ClientMetadataDocument.fetchPinned[IO](id, config(ip(2)), Some(tls("localhost")))
      )
    yield
      assertEquals(redirect.left.map(_.getClass.getSimpleName), Left("RedirectNotAllowed"))
      assertEquals(requests.size, 1)
      assertEquals(long, Left(FetchError.ResponseTooLarge(ClientMetadataDocument.DefaultMaxResponseBytes)))

  test("a private address is refused before any connection"):
    server("localhost")(document).use { (id, hosts) =>
      for
        result <- ClientMetadataDocument.fetch[IO](id, FetchConfig[IO](dnsResolver = _ => IO.pure(List(ip(2)))))
        seen   <- hosts.get
      yield
        assert(result.left.exists(_.isInstanceOf[FetchError.DisallowedAddress]), result.toString)
        assertEquals(seen, Nil)
    }
