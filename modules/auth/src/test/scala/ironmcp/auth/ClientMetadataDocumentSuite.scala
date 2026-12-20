package ironmcp
package auth

import cats.effect.{IO, Ref}
import fs2.Stream
import io.circe.{Json, parser}
import io.circe.syntax.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import org.http4s.headers.{Accept, Location, `Content-Type`}

import java.net.InetAddress

class ClientMetadataDocumentSuite extends CatsEffectSuite:

  private val publicIp: InetAddress = InetAddress.getByAddress(Array(93.toByte, 184.toByte, 216.toByte, 34.toByte))
  private val validClientId         = "https://app.example/client.json"
  private val validRedirect         = "http://127.0.0.1/cb"
  private val publicJwks: Json =
    Json.obj("keys" -> Json.arr(Json.obj("kty" -> "OKP".asJson, "crv" -> "Ed25519".asJson, "x" -> "AAAA".asJson)))

  private def publicConfig: ClientMetadataDocument.FetchConfig[IO] =
    ClientMetadataDocument.FetchConfig(dnsResolver = _ => IO.pure(List(publicIp)))

  private def ip4(a: Int, b: Int, c: Int, d: Int): InetAddress =
    InetAddress.getByAddress(Array(a.toByte, b.toByte, c.toByte, d.toByte))

  private def ip6(bytes: Int*): InetAddress =
    InetAddress.getByAddress(bytes.map(_.toByte).toArray)

  test("default ClientMetadataDocument emits token_endpoint_auth_methods_supported and omits legacy token_endpoint_auth_method"):
    val doc     = ClientMetadataDocument(validClientId, "App", List(validRedirect))
    val encoded = doc.asJson
    val obj     = encoded.asObject.getOrElse(fail("expected JSON object"))
    assertEquals(obj("token_endpoint_auth_methods_supported"), Some(Json.arr(Json.fromString("none"))))
    assertEquals(obj("token_endpoint_auth_method"), None)
    assertEquals(doc.effectiveAuthMethods, List("none"))
    assert(doc.validate.isRight)
    assertEquals(parser.decode[ClientMetadataDocument](encoded.noSpaces), Right(doc))

  test("decodes plural token_endpoint_auth_methods_supported, legacy singular token_endpoint_auth_method, both, or neither"):
    val pluralJson =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"],"token_endpoint_auth_methods_supported":["none","private_key_jwt"],"jwks_uri":"https://app.example/jwks.json"}"""
    val plural = parser.decode[ClientMetadataDocument](pluralJson).fold(fail("plural decode failed", _), identity)
    assertEquals(plural.token_endpoint_auth_methods_supported, Some(List("none", "private_key_jwt")))
    assertEquals(plural.token_endpoint_auth_method, None)
    assertEquals(plural.effectiveAuthMethods, List("none", "private_key_jwt"))
    assert(plural.validate.isRight)

    val legacyJson =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"],"token_endpoint_auth_method":"private_key_jwt","jwks_uri":"https://app.example/jwks.json"}"""
    val legacy = parser.decode[ClientMetadataDocument](legacyJson).fold(fail("legacy decode failed", _), identity)
    assertEquals(legacy.token_endpoint_auth_methods_supported, None)
    assertEquals(legacy.token_endpoint_auth_method, Some("private_key_jwt"))
    assertEquals(legacy.effectiveAuthMethods, List("private_key_jwt"))
    assert(legacy.validate.isRight)

    val bothConsistentJson =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"],"token_endpoint_auth_methods_supported":["none","private_key_jwt"],"token_endpoint_auth_method":"private_key_jwt","jwks_uri":"https://app.example/jwks.json"}"""
    val bothConsistent =
      parser.decode[ClientMetadataDocument](bothConsistentJson).fold(fail("both decode failed", _), identity)
    assertEquals(bothConsistent.token_endpoint_auth_methods_supported, Some(List("none", "private_key_jwt")))
    assertEquals(bothConsistent.token_endpoint_auth_method, Some("private_key_jwt"))
    assert(bothConsistent.validate.isRight)

    val bothConflictJson =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"],"token_endpoint_auth_methods_supported":["none"],"token_endpoint_auth_method":"private_key_jwt","jwks_uri":"https://app.example/jwks.json"}"""
    val bothConflict =
      parser.decode[ClientMetadataDocument](bothConflictJson).fold(fail("conflict decode failed", _), identity)
    assert(bothConflict.validate.isLeft, "singular auth method outside plural list must be rejected")

    val neitherJson =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"]}"""
    val neither = parser.decode[ClientMetadataDocument](neitherJson).fold(fail("neither decode failed", _), identity)
    assertEquals(neither.effectiveAuthMethods, List("none"))
    assert(neither.validate.isRight)

    val explicitNullJson =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"],"token_endpoint_auth_methods_supported":null}"""
    val explicitNull =
      parser.decode[ClientMetadataDocument](explicitNullJson).fold(fail("explicit null decode failed", _), identity)
    assertEquals(explicitNull.token_endpoint_auth_methods_supported, None)
    assertEquals(explicitNull.effectiveAuthMethods, List("none"))
    assert(explicitNull.validate.isRight)

  test("rejects shared-secret auth methods and client_secret properties per draft-03 §4.1"):
    val disallowed = List("client_secret_basic", "client_secret_post", "client_secret_jwt", "client_secret_custom")
    disallowed.foreach { m =>
      val plural = ClientMetadataDocument(
        validClientId,
        "App",
        List(validRedirect),
        token_endpoint_auth_methods_supported = Some(List(m))
      )
      assert(plural.validate.isLeft, s"plural $m must be rejected")

      val mixed = ClientMetadataDocument(
        validClientId,
        "App",
        List(validRedirect),
        token_endpoint_auth_methods_supported = Some(List("none", m))
      )
      assert(mixed.validate.isLeft, s"mixed plural containing $m must be rejected")

      val singular = ClientMetadataDocument(
        validClientId,
        "App",
        List(validRedirect),
        token_endpoint_auth_methods_supported = None,
        token_endpoint_auth_method = Some(m)
      )
      assert(singular.validate.isLeft, s"singular $m must be rejected")
    }

    val emptyList = ClientMetadataDocument(
      validClientId,
      "App",
      List(validRedirect),
      token_endpoint_auth_methods_supported = Some(Nil)
    )
    assert(emptyList.validate.isLeft, "empty token_endpoint_auth_methods_supported must be rejected")

    val withClientSecret =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"],"client_secret":"shh"}"""
    assert(parser.decode[ClientMetadataDocument](withClientSecret).isLeft, "client_secret property must be rejected")

    val withSecretExpiry =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"],"client_secret_expires_at":0}"""
    assert(parser.decode[ClientMetadataDocument](withSecretExpiry).isLeft, "client_secret_expires_at must be rejected")

  test("selectAuthMethod prefers asymmetric methods over none and ignores shared secrets"):
    val dual = ClientMetadataDocument(
      validClientId,
      "App",
      List(validRedirect),
      token_endpoint_auth_methods_supported = Some(List("none", "private_key_jwt")),
      jwks_uri = Some("https://app.example/jwks.json")
    )
    assertEquals(dual.selectAuthMethod(List("none", "private_key_jwt")), Some("private_key_jwt"))
    assertEquals(dual.selectAuthMethod(List("none")), Some("none"))
    assertEquals(dual.selectAuthMethod(List("client_secret_basic")), None)

    val confidential = dual.copy(token_endpoint_auth_methods_supported = Some(List("private_key_jwt")))
    assertEquals(confidential.selectAuthMethod(List("none")), None)
    assertEquals(confidential.selectAuthMethod(List("private_key_jwt")), Some("private_key_jwt"))

  test("validates key material, jwks/jwks_uri exclusivity, URI schemes, and redirect_uris rules"):
    val noKeys = ClientMetadataDocument(
      validClientId,
      "App",
      List(validRedirect),
      token_endpoint_auth_methods_supported = Some(List("private_key_jwt"))
    )
    assert(noKeys.validate.isLeft, "private_key_jwt requires jwks or jwks_uri")

    val bothJwks = noKeys.copy(jwks = Some(publicJwks), jwks_uri = Some("https://app.example/jwks.json"))
    assert(bothJwks.validate.isLeft, "jwks and jwks_uri must not both be present")

    val withJwks = noKeys.copy(jwks = Some(publicJwks))
    assert(withJwks.validate.isRight)

    val privateRsa = Json.obj("keys" -> Json.arr(Json.obj("kty" -> "RSA".asJson, "n" -> "abc".asJson, "d" -> "secret".asJson)))
    assert(noKeys.copy(jwks = Some(privateRsa)).validate.isLeft, "private JWK parameter d must be rejected")

    val symmetricOct = Json.obj("keys" -> Json.arr(Json.obj("kty" -> "oct".asJson, "k" -> "secret".asJson)))
    assert(noKeys.copy(jwks = Some(symmetricOct)).validate.isLeft, "symmetric oct JWK must be rejected")

    assert(noKeys.copy(jwks_uri = Some("http://app.example/jwks.json")).validate.isLeft, "http jwks_uri rejected")
    assert(noKeys.copy(jwks_uri = Some("javascript:alert(1)")).validate.isLeft, "javascript jwks_uri rejected")

    val base = ClientMetadataDocument(validClientId, "App", List(validRedirect))
    assert(base.copy(client_uri = Some("javascript:alert(1)")).validate.isLeft, "javascript client_uri rejected")
    assert(base.copy(logo_uri = Some("data:image/png;base64,AAAA")).validate.isLeft, "data logo_uri rejected")
    assert(base.copy(client_uri = Some("https://other.example"), logo_uri = Some("https://cdn.example/logo.png")).validate.isRight)

    assert(base.copy(redirect_uris = Nil).validate.isLeft, "authorization_code requires redirect_uris")
    val machineOnly = ClientMetadataDocument(
      validClientId,
      "Machine",
      redirect_uris = Nil,
      grant_types = List("client_credentials"),
      response_types = Nil,
      token_endpoint_auth_methods_supported = Some(List("private_key_jwt")),
      jwks_uri = Some("https://app.example/jwks.json")
    )
    assert(machineOnly.validate.isRight, "non-redirect grant types do not require redirect_uris")

  test("validates strict draft-03 §3 client_id URL rules"):
    val validIds = List(
      "https://app.example/client.json",
      "https://app.example:8443/oauth/client.json",
      "https://app.example/.well-known/client.json",
      "https://sub.app.example/a..b/client.json"
    )
    validIds.foreach { id =>
      assert(ClientMetadataDocument.validateClientId(id).isRight, s"expected valid: $id")
    }

    val invalidIds = List(
      "http://app.example/client.json",
      "http://localhost/client.json",
      "HTTPS://app.example/client.json",
      "https://app.example",
      "https://app.example/",
      "https://app.example/client.json?x=1",
      "https://app.example/client.json?",
      "https://app.example/client.json#frag",
      "https://app.example/client.json#",
      "https://user@app.example/client.json",
      "https://user:pass@app.example/client.json",
      "https://@app.example/client.json",
      "https://app.example/.",
      "https://app.example/..",
      "https://app.example/./client.json",
      "https://app.example/a/../client.json",
      "https://app.example/a/.",
      "https://app.example/a/%2e/client.json",
      "https://app.example/a/%2E%2e/client.json",
      "https://app.example/a/.%2e/client.json",
      "https://127.0.0.1/client.json",
      "https://127.0.0.1./client.json",
      "https://192.168.1.1/client.json",
      "https://8.8.8.8/client.json",
      "https://127.1/client.json",
      "https://2130706433/client.json",
      "https://0x7f000001/client.json",
      "https://0x7f.0.0.1/client.json",
      "https://0177.0.0.1/client.json",
      "https://[::1]/client.json",
      "https://[2001:db8::1]/client.json",
      "https://[::ffff:127.0.0.1]/client.json"
    )
    invalidIds.foreach { id =>
      assert(ClientMetadataDocument.validateClientId(id).isLeft, s"expected invalid: $id")
    }

  test("fetch round-trips ClientMetadataDocument.routes, sends Accept: application/json, and accepts +json media types"):
    val doc = ClientMetadataDocument(
      validClientId,
      "App",
      List(validRedirect),
      token_endpoint_auth_methods_supported = Some(List("none", "private_key_jwt")),
      jwks_uri = Some("https://app.example/jwks.json")
    )
    val routes = ClientMetadataDocument.routes[IO](doc).fold(fail(_), identity)
    val plusJsonApp = HttpApp[IO] { _ =>
      IO.pure(
        Response[IO](Status.Ok)
          .withEntity(doc.asJson.noSpaces)
          .withContentType(`Content-Type`(MediaType.unsafeParse("application/oauth-client-metadata+json")))
      )
    }
    for
      seenAccept <- Ref.of[IO, Option[Accept]](None)
      app = HttpApp[IO] { req =>
        seenAccept.set(req.headers.get[Accept]) *> routes.orNotFound(req)
      }
      fetched  <- ClientMetadataDocument.fetchUsing(Client.fromHttpApp(app), validClientId, publicConfig)
      accept   <- seenAccept.get
      plusJson <- ClientMetadataDocument.fetchUsing(Client.fromHttpApp(plusJsonApp), validClientId, publicConfig)
    yield
      assertEquals(fetched, Right(doc))
      assertEquals(accept, Some(Accept(MediaType.application.json)))
      assertEquals(plusJson, Right(doc))

  test("fetch refuses HTTP redirects and never follows them"):
    val redirectStatuses = List(Status.MovedPermanently, Status.Found, Status.TemporaryRedirect, Status.PermanentRedirect)
    redirectStatuses.foldLeft(IO.unit) { (acc, st) =>
      acc *> {
        for
          calls <- Ref.of[IO, Int](0)
          app = HttpApp[IO] { _ =>
            calls.update(_ + 1).as(
              Response[IO](st).putHeaders(Location(Uri.unsafeFromString("https://other.example/client.json")))
            )
          }
          res   <- ClientMetadataDocument.fetchUsing(Client.fromHttpApp(app), validClientId, publicConfig)
          count <- calls.get
        yield
          assertEquals(count, 1)
          res match
            case Left(e @ ClientMetadataDocument.FetchError.RedirectNotAllowed(code, loc)) =>
              assertEquals(code, st.code)
              assertEquals(loc, Some("https://other.example/client.json"))
              assert(!e.isTransient)
            case other => fail(s"expected RedirectNotAllowed for ${st.code}, got $other")
      }
    }

  test("fetch enforces HTTP 200 OK, JSON Content-Type, response size cap, exact client_id match, and document validation"):
    val doc = ClientMetadataDocument(validClientId, "App", List(validRedirect))

    val notFound = Client.fromHttpApp(HttpApp[IO](_ => NotFound("nope")))
    val serverErr = Client.fromHttpApp(HttpApp[IO](_ => InternalServerError("boom")))
    val created = Client.fromHttpApp(HttpApp[IO](_ => Created(doc.asJson.noSpaces)))
    val htmlResp = Client.fromHttpApp(
      HttpApp[IO](_ => Ok("<html></html>").map(_.withContentType(`Content-Type`(MediaType.text.html))))
    )
    val hugeStream = Client.fromHttpApp(
      HttpApp[IO] { _ =>
        val body = Stream.emits(Array.fill[Byte](6000)('a'.toByte))
        IO.pure(Response[IO](Status.Ok, body = body).withContentType(`Content-Type`(MediaType.application.json)))
      }
    )
    val mismatchDoc = doc.copy(client_id = "https://app.example:443/client.json")
    val mismatchClient = Client.fromHttpApp(
      HttpApp[IO](_ => Ok(mismatchDoc.asJson.noSpaces).map(_.withContentType(`Content-Type`(MediaType.application.json))))
    )
    val sharedSecretJson =
      """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"],"token_endpoint_auth_methods_supported":["client_secret_basic"]}"""
    val sharedSecretClient = Client.fromHttpApp(
      HttpApp[IO](_ => Ok(sharedSecretJson).map(_.withContentType(`Content-Type`(MediaType.application.json))))
    )

    for
      r404 <- ClientMetadataDocument.fetchUsing(notFound, validClientId, publicConfig)
      r500 <- ClientMetadataDocument.fetchUsing(serverErr, validClientId, publicConfig)
      r201 <- ClientMetadataDocument.fetchUsing(created, validClientId, publicConfig)
      rHtml <- ClientMetadataDocument.fetchUsing(htmlResp, validClientId, publicConfig)
      rHuge <- ClientMetadataDocument.fetchUsing(hugeStream, validClientId, publicConfig)
      rMis  <- ClientMetadataDocument.fetchUsing(mismatchClient, validClientId, publicConfig)
      rSec  <- ClientMetadataDocument.fetchUsing(sharedSecretClient, validClientId, publicConfig)
      rDis  <- ClientMetadataDocument.fetchUsing(
        Client.fromHttpApp(HttpApp[IO](_ => Ok(doc.asJson.noSpaces))),
        validClientId,
        publicConfig.copy(disallowedClientIds = Set(validClientId))
      )
    yield
      assert(r404.left.exists(e => e == ClientMetadataDocument.FetchError.UnexpectedStatus(404) && !e.isTransient))
      assert(r500.left.exists(e => e == ClientMetadataDocument.FetchError.UnexpectedStatus(500) && e.isTransient))
      assertEquals(r201, Left(ClientMetadataDocument.FetchError.UnexpectedStatus(201)))
      assert(rHtml.left.exists(_.isInstanceOf[ClientMetadataDocument.FetchError.InvalidContentType]))
      assertEquals(rHuge, Left(ClientMetadataDocument.FetchError.ResponseTooLarge(ClientMetadataDocument.DefaultMaxResponseBytes)))
      assertEquals(
        rMis,
        Left(ClientMetadataDocument.FetchError.ClientIdMismatch(validClientId, "https://app.example:443/client.json"))
      )
      assert(rSec.left.exists(_.isInstanceOf[ClientMetadataDocument.FetchError.InvalidDocument]))
      assertEquals(rDis, Left(ClientMetadataDocument.FetchError.DisallowedClientId(validClientId)))

  test("fetch enforces RFC 6890 SSRF protection by default and supports explicit loopback/private opt-in for local testing"):
    val doc = ClientMetadataDocument(validClientId, "App", List(validRedirect))
    val blockedAddresses: List[(String, InetAddress)] = List(
      "loopback IPv4"      -> ip4(127, 0, 0, 1),
      "RFC1918 10/8"       -> ip4(10, 0, 0, 1),
      "RFC1918 172.16/12"  -> ip4(172, 16, 0, 1),
      "RFC1918 192.168/16" -> ip4(192, 168, 1, 1),
      "CGNAT 100.64/10"    -> ip4(100, 64, 0, 1),
      "cloud metadata"     -> ip4(169, 254, 169, 254),
      "unspecified 0/8"    -> ip4(0, 0, 0, 0),
      "TEST-NET-1"         -> ip4(192, 0, 2, 1),
      "multicast"          -> ip4(224, 0, 0, 1),
      "loopback IPv6"      -> ip6(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1),
      "ULA IPv6"           -> ip6(0xfc, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1),
      "link-local IPv6"    -> ip6(0xfe, 0x80, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1),
      "doc IPv6"           -> ip6(0x20, 0x01, 0x0d, 0xb8, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1),
      "IPv4-mapped 127"    -> ip6(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xff, 127, 0, 0, 1),
      "IPv4-mapped meta"   -> ip6(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xff, 169, 254, 169, 254),
      "IPv4-compat meta"   -> ip6(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 169, 254, 169, 254),
      "IPv4-compat 10/8"   -> ip6(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 10, 0, 0, 1),
      "IPv4-compat 127"    -> ip6(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 127, 0, 0, 1)
    )

    for
      calls <- Ref.of[IO, Int](0)
      http = Client.fromHttpApp(
        HttpApp[IO] { _ =>
          calls.update(_ + 1) *>
            Ok(doc.asJson.noSpaces).map(_.withContentType(`Content-Type`(MediaType.application.json)))
        }
      )
      _ <- blockedAddresses.foldLeft(IO.unit) { case (acc, (label, addr)) =>
        acc *> ClientMetadataDocument
          .fetchUsing(http, validClientId, ClientMetadataDocument.FetchConfig(dnsResolver = _ => IO.pure(List(addr))))
          .map { res =>
            assert(
              res.left.exists(_.isInstanceOf[ClientMetadataDocument.FetchError.DisallowedAddress]),
              s"$label ($addr) must be rejected, got $res"
            )
          }
      }
      mixed <- ClientMetadataDocument.fetchUsing(
        http,
        validClientId,
        ClientMetadataDocument.FetchConfig(dnsResolver = _ => IO.pure(List(publicIp, ip4(127, 0, 0, 1))))
      )
      emptyDns <- ClientMetadataDocument.fetchUsing(
        http,
        validClientId,
        ClientMetadataDocument.FetchConfig(dnsResolver = _ => IO.pure(Nil))
      )
      failedDns <- ClientMetadataDocument.fetchUsing(
        http,
        validClientId,
        ClientMetadataDocument.FetchConfig(dnsResolver = _ => IO.raiseError(new java.net.UnknownHostException("nxdomain")))
      )
      badUrl <- ClientMetadataDocument.fetchUsing(http, "https://127.0.0.1/client.json", publicConfig)
      callsBeforeOptIn <- calls.get

      loopbackAllowed <- ClientMetadataDocument.fetchUsing(
        http,
        validClientId,
        ClientMetadataDocument.FetchConfig(
          dnsResolver = _ => IO.pure(List(ip4(127, 0, 0, 1))),
          allowLoopback = true
        )
      )
      loopbackStillBlocksMetadata <- ClientMetadataDocument.fetchUsing(
        http,
        validClientId,
        ClientMetadataDocument.FetchConfig(
          dnsResolver = _ => IO.pure(List(ip4(169, 254, 169, 254))),
          allowLoopback = true
        )
      )
      privateAllowed <- ClientMetadataDocument.fetchUsing(
        http,
        validClientId,
        ClientMetadataDocument.FetchConfig(
          dnsResolver = _ => IO.pure(List(ip4(10, 0, 0, 1))),
          allowPrivateAddresses = true
        )
      )
    yield
      assert(mixed.left.exists(_.isInstanceOf[ClientMetadataDocument.FetchError.DisallowedAddress]))
      assert(emptyDns.left.exists(e => e.isInstanceOf[ClientMetadataDocument.FetchError.DnsResolutionFailed] && e.isTransient))
      assert(failedDns.left.exists(e => e.isInstanceOf[ClientMetadataDocument.FetchError.DnsResolutionFailed] && e.isTransient))
      assert(badUrl.left.exists(_.isInstanceOf[ClientMetadataDocument.FetchError.InvalidClientId]))
      assertEquals(callsBeforeOptIn, 0, "no HTTP request may be sent when URL or SSRF checks fail")
      assertEquals(loopbackAllowed, Right(doc))
      assert(loopbackStillBlocksMetadata.left.exists(_.isInstanceOf[ClientMetadataDocument.FetchError.DisallowedAddress]))
      assertEquals(privateAllowed, Right(doc))
