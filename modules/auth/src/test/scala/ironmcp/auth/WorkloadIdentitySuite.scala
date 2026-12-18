package ironmcp
package auth

import cats.effect.{IO, Ref}
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import org.typelevel.ci.CIString

class WorkloadIdentitySuite extends CatsEffectSuite:
  import AuthFixtures.*

  private val workloadIssuer = "https://issuer.example.org"
  private val asIssuer       = issuer
  private val asKey          = AuthFixtures.rsa
  private val workloadKey    = AuthFixtures.ed
  private val resourceValidator = jwksValidator(vkey(asKey, "k1"))

  private val wagServer = AuthorizationServerMetadata(
    issuer = asIssuer,
    token_endpoint = "http://as.localhost/token",
    grant_types_supported = Some(List(WorkloadIdentity.GrantType)),
    authorization_grant_profiles_supported = Some(List(WorkloadIdentity.GrantProfile)),
    dpop_signing_alg_values_supported = Some(List("ES256"))
  )

  private def wagAssertion(
      typ: Option[String] = Some(WorkloadIdentity.AssertionTyp),
      iss: Option[String] = Some(workloadIssuer),
      sub: Option[String] = Some("wl_7f3d9a53c1"),
      aud: Option[Json] = Some(asIssuer.asJson),
      jti: Option[String] = Some("7d0f5a2b-93c8-4f0e-9c33-1b6a0e6d5f10"),
      exp: Option[Long] = Some(now + 300),
      iat: Option[Long] = Some(now)
  ): String =
    val header = JsonObject.fromIterable(
      typ.map("typ" -> _.asJson).toList :+ ("kid" -> "signing-key-1".asJson)
    )
    val payload = Json.fromJsonObject(
      JsonObject.fromIterable(
        iss.map("iss" -> _.asJson).toList ++
          sub.map("sub" -> _.asJson) ++
          aud.map("aud" -> _) ++
          jti.map("jti" -> _.asJson) ++
          exp.map("exp" -> _.asJson) ++
          iat.map("iat" -> _.asJson) :+
          ("tenant" -> "ten_AdkZdfja".asJson)
      )
    )
    Jwt.sign(JwsAlgorithm.EdDSA, workloadKey.getPrivate, header, payload)

  test("AS metadata detection requires both jwt-bearer grant type and wag grant profile"):
    assert(WorkloadIdentity.supportsWag(wagServer))
    assert(wagServer.supportsWorkloadIdentity)

    // Grant type alone without wag profile must be false.
    assert(!wagServer.copy(authorization_grant_profiles_supported = None).supportsWorkloadIdentity)
    assert(!wagServer.copy(authorization_grant_profiles_supported = Some(List(EnterpriseAuth.IdJagProfile))).supportsWorkloadIdentity)

    // Profile alone without jwt-bearer grant type must be false.
    assert(!wagServer.copy(grant_types_supported = None).supportsWorkloadIdentity)
    assert(!wagServer.copy(grant_types_supported = Some(List("client_credentials"))).supportsWorkloadIdentity)

    // JSON round-trip preserves authorization_grant_profiles_supported.
    val raw =
      """{
        |  "issuer": "https://auth.example.com",
        |  "token_endpoint": "https://auth.example.com/token",
        |  "grant_types_supported": ["urn:ietf:params:oauth:grant-type:jwt-bearer"],
        |  "authorization_grant_profiles_supported": ["urn:ietf:params:oauth:grant-profile:wag"]
        |}""".stripMargin
    val decoded = io.circe.parser.decode[AuthorizationServerMetadata](raw).fold(e => fail(e.toString), identity)
    assert(decoded.supportsWorkloadIdentity)
    assertEquals(decoded.authorization_grant_profiles_supported, Some(List(WorkloadIdentity.GrantProfile)))

  test("checkAssertion enforces typ, iss, sub, jti, aud, and exp without leaking token contents"):
    val good = wagAssertion()
    assertEquals(WorkloadIdentity.checkAssertion(good, asIssuer, now), Right(()))

    val arrayAud = wagAssertion(aud = Some(List("https://other.example", asIssuer).asJson))
    assertEquals(WorkloadIdentity.checkAssertion(arrayAud, asIssuer, now), Right(()))

    val secretMarker = "SUPER-SECRET-ASSERTION-BODY"
    val badCases = List(
      "malformed"  -> s"not.a.$secretMarker",
      "wrong typ"  -> wagAssertion(typ = Some("JWT")),
      "id-jag typ" -> wagAssertion(typ = Some(EnterpriseAuth.IdJagTyp)),
      "no typ"     -> wagAssertion(typ = None),
      "no iss"     -> wagAssertion(iss = None),
      "empty iss"  -> wagAssertion(iss = Some("")),
      "no sub"     -> wagAssertion(sub = None),
      "no jti"     -> wagAssertion(jti = None),
      "wrong aud"  -> wagAssertion(aud = Some("https://wrong-as.example".asJson)),
      "expired"    -> wagAssertion(exp = Some(now - 10)),
      "no exp"     -> wagAssertion(exp = None)
    )
    badCases.foreach { (label, jwt) =>
      val res = WorkloadIdentity.checkAssertion(jwt, asIssuer, now)
      assert(res.isLeft, s"$label must be rejected")
      res.left.foreach { err =>
        assert(!err.getMessage.contains(jwt), s"$label error must not echo assertion")
        assert(!err.getMessage.contains(secretMarker), s"$label error must not echo secret marker")
      }
    }

  test("exchange posts jwt-bearer grant with assertion, resource, and scope without client_id"):
    for
      captured <- Ref.of[IO, Option[(Map[String, String], Headers)]](None)
      app = HttpRoutes
        .of[IO] { case req @ POST -> Root / "token" =>
          req.as[UrlForm].flatMap { form =>
            val map = form.values.view.mapValues(_.headOption.getOrElse("")).toMap
            captured.set(Some((map, req.headers))) *> {
              val tok = rs(claims(scope = map.getOrElse("scope", ""), sub = "wl_7f3d9a53c1", iss = asIssuer))
              Ok(TokenResponse(tok, "Bearer", Some(300), scope = map.get("scope")).asJson)
            }
          }
        }
        .orNotFound
      assertion = wagAssertion()
      tokens   <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(app), wagServer, assertion, Some(audience), Set("mcp:write", "mcp:read"))
      verified <- resourceValidator.validate(tokens.access_token)
      seen     <- captured.get.map(_.getOrElse(fail("token endpoint was not called")))
    yield
      val (form, headers) = seen
      assertEquals(form.get("grant_type"), Some(WorkloadIdentity.GrantType))
      assertEquals(form.get("assertion"), Some(assertion))
      assertEquals(form.get("resource"), Some(audience))
      assertEquals(form.get("scope"), Some("mcp:read mcp:write"))
      assertEquals(form.get("client_id"), None, "WAG must not send client_id")
      assertEquals(headers.get(CIString("Authorization")), None, "WAG must not send client Authorization header")
      assertEquals(verified.map(_.sub), Right(Some("wl_7f3d9a53c1")))
      assertEquals(verified.map(_.scopes), Right(Set("mcp:read", "mcp:write")))

  test("exchange with DPoP sends proof, retries on use_dpop_nonce, and returns DPoP-bound token"):
    for
      dpopKey  <- Dpop.Key.generate[IO]
      attempts <- Ref.of[IO, Int](0)
      app = HttpRoutes
        .of[IO] { case req @ POST -> Root / "token" =>
          attempts.updateAndGet(_ + 1).flatMap { n =>
            val proof = req.headers.get(Dpop.HeaderName).map(_.head.value)
            val proofNonce = proof.flatMap(p => Jwt.parse(p).toOption.flatMap(_.payload.hcursor.get[String]("nonce").toOption))
            val proofOk = proof.exists(p => Dpop.check(p, "POST", wagServer.token_endpoint, None, now, Dpop.Settings()).isRight)
            if !proofOk then BadRequest(Json.obj("error" -> "invalid_dpop_proof".asJson))
            else if n == 1 || !proofNonce.contains("as-nonce-1") then
              BadRequest(Json.obj("error" -> "use_dpop_nonce".asJson)).map(_.putHeaders(Header.Raw(Dpop.NonceHeader, "as-nonce-1")))
            else
              val tok = rs(claims(scope = "mcp:read", sub = "wl_7f3d9a53c1", iss = asIssuer, extra = List("cnf" -> Json.obj("jkt" -> dpopKey.thumbprint.asJson))))
              Ok(TokenResponse(tok, "DPoP", Some(300), scope = Some("mcp:read")).asJson)
          }
        }
        .orNotFound
      tokens   <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(app), wagServer, wagAssertion(), Some(audience), Set("mcp:read"), dpop = Some(dpopKey))
      verified <- resourceValidator.validate(tokens.access_token)
      count    <- attempts.get
    yield
      assertEquals(count, 2)
      assertEquals(tokens.token_type, "DPoP")
      assertEquals(verified.map(_.boundKeyThumbprint), Right(Some(dpopKey.thumbprint)))

  test("exchange fails closed on insecure endpoints/resources, unsupported metadata, bad token_type, and AS errors"):
    for
      called <- Ref.of[IO, Boolean](false)
      errApp = HttpRoutes
        .of[IO] { case POST -> Root / "token" =>
          called.set(true) *> BadRequest(Json.obj("error" -> "invalid_grant".asJson, "error_description" -> "workload not allowed".asJson))
        }
        .orNotFound
      badTypeApp = HttpRoutes
        .of[IO] { case POST -> Root / "token" =>
          Ok(TokenResponse("tok", "N_A").asJson)
        }
        .orNotFound
      assertion = wagAssertion()
      httpEndpoint <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(errApp), wagServer.copy(token_endpoint = "http://as.example.com/token"), assertion).attempt
      httpResource <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(errApp), wagServer, assertion, resource = Some("http://mcp.example.com/mcp")).attempt
      queryRes     <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(errApp), wagServer, assertion, resource = Some("https://mcp.example.com/mcp?x=1")).attempt
      noProfile    <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(errApp), wagServer.copy(authorization_grant_profiles_supported = None), assertion).attempt
      noGrant      <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(errApp), wagServer.copy(grant_types_supported = Some(List("client_credentials"))), assertion).attempt
      wasCalled    <- called.get
      asDenied     <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(errApp), wagServer, assertion, Some(audience)).attempt
      badType      <- WorkloadIdentity.exchange[IO](Client.fromHttpApp(badTypeApp), wagServer, assertion, Some(audience)).attempt
    yield
      assert(!wasCalled, "fail-closed pre-flight checks must not contact the network")
      assert(httpEndpoint.left.exists(_.isInstanceOf[OAuthError.Insecure]))
      assert(httpResource.left.exists(_.isInstanceOf[OAuthError.Insecure]))
      assert(queryRes.left.exists(_.isInstanceOf[OAuthError.Insecure]))
      assert(noProfile.left.exists(_.isInstanceOf[OAuthError.GrantUnsupported]))
      assert(noGrant.left.exists(_.isInstanceOf[OAuthError.GrantUnsupported]))
      assert(asDenied.left.exists {
        case e @ OAuthError.TokenEndpoint(400, "invalid_grant", Some("workload not allowed")) => !e.getMessage.contains(assertion)
        case _                                                                                => false
      })
      assert(badType.left.exists(_.isInstanceOf[OAuthError.UnexpectedTokenType]))

  test("WorkloadIdentity.authorizer integrates with StepUpClient"):
    val app = HttpRoutes
      .of[IO] { case req @ POST -> Root / "token" =>
        req.as[UrlForm].flatMap { form =>
          val scope = form.getFirst("scope").getOrElse("")
          val tok   = rs(claims(scope = scope, sub = "wl_7f3d9a53c1", iss = asIssuer))
          Ok(TokenResponse(tok, "Bearer", Some(300), scope = Option.when(scope.nonEmpty)(scope)).asJson)
        }
      }
      .orNotFound
    for
      authorize <- IO.fromEither(WorkloadIdentity.authorizer[IO](Client.fromHttpApp(app), wagServer, IO(wagAssertion()), audience))
      stepUp    <- StepUpClient.create[IO](authorize)
      first     <- stepUp.initialAuthorize(Set("mcp:read"))
      c1        <- resourceValidator.validate(first.access_token)
      _         <- stepUp
                     .executeWithRetry(
                       IO.raiseError[Unit](ironmcp.client.McpClientError.Http(403, List("""Bearer error="insufficient_scope", scope="mcp:read mcp:export""""), "")),
                       "export",
                       retriesLeft = 1
                     )
                     .attempt
      state <- stepUp.state
    yield
      assertEquals(c1.map(_.sub), Right(Some("wl_7f3d9a53c1")))
      assertEquals(state.grantedScopes, Set("mcp:read", "mcp:export"))
