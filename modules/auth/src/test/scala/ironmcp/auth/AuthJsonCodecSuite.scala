package ironmcp
package auth

import io.circe.{Json, JsonObject, parser}
import io.circe.syntax.*
import munit.FunSuite

class AuthJsonCodecSuite extends FunSuite:

  private def objectOf(json: Json): JsonObject =
    json.asObject.getOrElse(fail(s"expected JSON object, got: ${json.noSpaces}"))

  private def assertNoNullValues(json: Json, label: String): Unit =
    val obj = objectOf(json)
    val nullKeys = obj.toList.collect { case (k, v) if v.isNull => k }
    assertEquals(nullKeys, Nil, s"$label emitted null keys: ${json.noSpaces}")

  test("AuthorizationServerMetadata omits None fields on encode and decodes minimal JSON with defaults"):
    val minimal = AuthorizationServerMetadata(issuer = "https://as.example", token_endpoint = "https://as.example/token")
    val encoded = minimal.asJson
    assertNoNullValues(encoded, "AuthorizationServerMetadata")
    assertEquals(objectOf(encoded).keys.toSet, Set("issuer", "token_endpoint"))
    assertEquals(parser.decode[AuthorizationServerMetadata](encoded.noSpaces), Right(minimal))

  test("SessionTools Session, LockedTool, and SignedOut omit None fields on encode"):
    val locked = SessionTools.LockedTool(name = "export_data", needs = List("data:export"), unlockWith = None)
    assertNoNullValues(locked.asJson, "LockedTool")
    assertEquals(objectOf(locked.asJson).keys.toSet, Set("name", "needs"))

    val session = SessionTools.Session(
      signedIn = false,
      subject = None,
      username = None,
      scopes = Nil,
      unlocked = List("whoami"),
      locked = List(locked),
      expiresAt = None,
      keyBound = false
    )
    val sessionJson = session.asJson
    assertNoNullValues(sessionJson, "Session")
    assertEquals(objectOf(sessionJson).keys.toSet, Set("signedIn", "scopes", "unlocked", "locked", "keyBound"))
    val lockedInSession = sessionJson.hcursor.downField("locked").downArray.focus.getOrElse(fail("missing locked[0]"))
    assertNoNullValues(lockedInSession, "Session.locked[0]")

    val signedOut = SessionTools.SignedOut(signedOut = true, session = None)
    assertNoNullValues(signedOut.asJson, "SignedOut")
    assertEquals(objectOf(signedOut.asJson).keys.toSet, Set("signedOut"))

    assertEquals(parser.decode[SessionTools.NoArguments]("{}"), Right(SessionTools.NoArguments(None)))

  test("StoredToken omits None fields on encode and decodes omitted optional fields"):
    val token = StoredToken(accessToken = "tok-1", refreshToken = None, expiresAt = None, scopes = Set("read"))
    val encoded = token.asJson
    assertNoNullValues(encoded, "StoredToken")
    assertEquals(objectOf(encoded).keys.toSet, Set("accessToken", "scopes"))
    assertEquals(parser.decode[StoredToken](encoded.noSpaces), Right(token))

  test("ProtectedResourceMetadata omits None fields on encode and applies Scala defaults on decode"):
    val dpopOnly = ProtectedResourceMetadata(
      resource = "https://api.example/mcp",
      authorization_servers = List("https://as.example"),
      bearer_methods_supported = None,
      dpop_bound_access_tokens_required = Some(true)
    )
    val encoded = dpopOnly.asJson
    assertNoNullValues(encoded, "ProtectedResourceMetadata")
    assertEquals(objectOf(encoded).keys.toSet, Set("resource", "authorization_servers", "dpop_bound_access_tokens_required"))

    val minimalJson = """{"resource":"https://api.example/mcp","authorization_servers":["https://as.example"]}"""
    val decoded = parser.decode[ProtectedResourceMetadata](minimalJson)
    assertEquals(
      decoded,
      Right(
        ProtectedResourceMetadata(
          resource = "https://api.example/mcp",
          authorization_servers = List("https://as.example"),
          bearer_methods_supported = Some(List("header"))
        )
      )
    )

  test("ClientMetadataDocument omits None fields, preserves nested jwks JSON, and decodes defaults"):
    val jwksWithNull = Json.obj("keys" -> Json.arr(Json.obj("kty" -> "OKP".asJson, "ext" -> Json.Null)))
    val doc = ClientMetadataDocument(
      client_id = "https://app.example/client.json",
      client_name = "App",
      redirect_uris = List("http://127.0.0.1/cb"),
      jwks = Some(jwksWithNull)
    )
    val encoded = doc.asJson
    assertNoNullValues(encoded, "ClientMetadataDocument")
    assertEquals(
      objectOf(encoded).keys.toSet,
      Set("client_id", "client_name", "redirect_uris", "grant_types", "response_types", "token_endpoint_auth_methods_supported", "jwks")
    )
    assertEquals(encoded.hcursor.downField("jwks").focus, Some(jwksWithNull))

    val minimalJson = """{"client_id":"https://app.example/client.json","client_name":"App","redirect_uris":["http://127.0.0.1/cb"]}"""
    assertEquals(
      parser.decode[ClientMetadataDocument](minimalJson),
      Right(ClientMetadataDocument("https://app.example/client.json", "App", List("http://127.0.0.1/cb")))
    )

  test("TokenResponse and Jwk omit None fields on encode and decode minimal JSON"):
    val tr = TokenResponse(access_token = "abc", token_type = "Bearer")
    val trJson = tr.asJson
    assertNoNullValues(trJson, "TokenResponse")
    assertEquals(objectOf(trJson).keys.toSet, Set("access_token", "token_type"))
    assertEquals(parser.decode[TokenResponse](trJson.noSpaces), Right(tr))

    val jwk = Jwk(kty = "OKP", crv = Some("Ed25519"), x = Some("AAAA"))
    val jwkJson = jwk.asJson
    assertNoNullValues(jwkJson, "Jwk")
    assertEquals(objectOf(jwkJson).keys.toSet, Set("kty", "crv", "x"))
    assertEquals(parser.decode[Jwk](jwkJson.noSpaces), Right(jwk))

    val jwks = JwksKeySet(List(jwk))
    val jwksJson = jwks.asJson
    assertNoNullValues(jwksJson, "JwksKeySet")
    assertEquals(parser.decode[JwksKeySet](jwksJson.noSpaces), Right(jwks))

    val wagAs = AuthorizationServerMetadata(
      issuer = "https://as.example",
      token_endpoint = "https://as.example/token",
      grant_types_supported = Some(List(WorkloadIdentity.GrantType)),
      authorization_grant_profiles_supported = Some(List(WorkloadIdentity.GrantProfile))
    )
    val wagJson = wagAs.asJson
    assertNoNullValues(wagJson, "AuthorizationServerMetadata(WAG)")
    assertEquals(
      objectOf(wagJson).keys.toSet,
      Set("issuer", "token_endpoint", "grant_types_supported", "authorization_grant_profiles_supported")
    )
    assertEquals(parser.decode[AuthorizationServerMetadata](wagJson.noSpaces), Right(wagAs))
