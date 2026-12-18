package ironmcp
package auth

import munit.FunSuite

class AuthChallengeSuite extends FunSuite:

  test("parses several challenges, quoted and token values, escapes and odd spacing"):
    val parsed = AuthChallenge.parse(
      List(
        """Bearer error="insufficient_scope", scope="a b",resource_metadata="https://x/.well-known/oauth-protected-resource/mcp" , DPoP algs="ES256 EdDSA", error=invalid_token""",
        """Basic realm="say \"hi\"""""
      )
    )
    assertEquals(parsed.map(_.scheme), List("Bearer", "DPoP", "Basic"))
    assertEquals(parsed(0).scopes, Set("a", "b"))
    assertEquals(parsed(0).param("resource_metadata"), Some("https://x/.well-known/oauth-protected-resource/mcp"))
    assertEquals(parsed(1).param("algs"), Some("ES256 EdDSA"))
    assertEquals(parsed(1).error, Some("invalid_token"))
    assertEquals(parsed(2).param("realm"), Some("say \"hi\""))

  test("render and parse round-trip"):
    val c = AuthChallenge("Bearer", Map("scope" -> "a b", "error_description" -> "x \"y\" \\ z"))
    assertEquals(AuthChallenge.parse(List(c.render)), List(c))

  test("garbage never loops or throws"):
    List("", ",,,", "Bearer", "Bearer =", "Bearer a=\"unterminated", "= = =", "Bearer a=b c=d").foreach(h => AuthChallenge.parse(List(h)))

  test("dual-challenge Bearer + DPoP repeats resource_metadata and scope and sets algs on DPoP only"):
    val metaUrl = "https://mcp.example.com/.well-known/oauth-protected-resource/mcp"
    val res = AuthChallenge.unauthorized[cats.Id](
      error = AuthError.MissingToken,
      resourceMetadataUrl = metaUrl,
      scope = Set("files:read", "files:write"),
      schemes = List("Bearer", "DPoP"),
      // HS256 (symmetric) must be filtered out of DPoP algs!
      dpopAlgs = Set(JwsAlgorithm.ES256, JwsAlgorithm.PS256, JwsAlgorithm.HS256)
    )
    val headers = res.headers.get(AuthChallenge.HeaderName).toList.flatMap(_.toList.map(_.value))
    val parsed  = AuthChallenge.parse(headers)
    assertEquals(parsed.map(_.scheme), List("Bearer", "DPoP"))
    assertEquals(parsed(0).param("resource_metadata"), Some(metaUrl))
    assertEquals(parsed(0).scopes, Set("files:read", "files:write"))
    assertEquals(parsed(0).param("algs"), None)
    assertEquals(parsed(0).error, None)
    assertEquals(parsed(1).param("resource_metadata"), Some(metaUrl))
    assertEquals(parsed(1).scopes, Set("files:read", "files:write"))
    assertEquals(parsed(1).param("algs"), Some("ES256 PS256"))
    assertEquals(parsed(1).error, None)

    // RFC 9110 §11.6.1 single comma-separated dual-challenge header round-trip.
    val combined = AuthChallenge.renderAll(parsed)
    assertEquals(AuthChallenge.parse(List(combined)), parsed)

  test("AuthChallenge.render uses deterministic parameter order even with 5+ parameters"):
    val c = AuthChallenge(
      "DPoP",
      Map(
        "resource_metadata" -> "https://mcp.example.com/.well-known/oauth-protected-resource/mcp",
        "scope"             -> "files:read",
        "algs"              -> "ES256 PS256",
        "error_description" -> "Resource server requires nonce in DPoP proof",
        "error"             -> "use_dpop_nonce"
      )
    )
    assertEquals(
      c.render,
      """DPoP error="use_dpop_nonce", error_description="Resource server requires nonce in DPoP proof", algs="ES256 PS256", scope="files:read", resource_metadata="https://mcp.example.com/.well-known/oauth-protected-resource/mcp""""
    )
    assertEquals(AuthChallenge.parse(List(c.render)), List(c))

  test("UseDpopNonce unauthorized emits DPoP-Nonce header and puts error on DPoP challenge only"):
    val metaUrl = "https://mcp.example.com/.well-known/oauth-protected-resource/mcp"
    val res = AuthChallenge.unauthorized[cats.Id](
      error = AuthError.UseDpopNonce("missing nonce"),
      resourceMetadataUrl = metaUrl,
      scope = Set("mcp:read"),
      schemes = List("Bearer", "DPoP"),
      dpopAlgs = Set(JwsAlgorithm.ES256),
      dpopNonce = Some("opaque-nonce-123")
    )
    assertEquals(res.headers.get(Dpop.NonceHeader).map(_.head.value), Some("opaque-nonce-123"))
    val parsed = AuthChallenge.parse(res.headers.get(AuthChallenge.HeaderName).toList.flatMap(_.toList.map(_.value)))
    assertEquals(parsed.map(_.scheme), List("Bearer", "DPoP"))
    assertEquals(parsed(0).error, None)
    assertEquals(parsed(0).param("resource_metadata"), Some(metaUrl))
    assertEquals(parsed(0).scopes, Set("mcp:read"))
    assertEquals(parsed(1).error, Some("use_dpop_nonce"))
    assertEquals(parsed(1).param("resource_metadata"), Some(metaUrl))
    assertEquals(parsed(1).scopes, Set("mcp:read"))
    assertEquals(parsed(1).param("algs"), Some("ES256"))
