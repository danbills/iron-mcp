package ironmcp
package auth

import cats.effect.Async
import cats.syntax.all.*
import org.http4s.client.Client

/** Workload Identity Federation (`ext-auth`, Workload Authorization Grant / WAG):
  * an MCP client running as an autonomous workload presents a signed WAG JWT
  * (`typ: oauth-wag+jwt`) to an authorization server using the RFC 7523
  * `jwt-bearer` grant type without client registration, `client_id`, or
  * long-lived client credentials.
  */
object WorkloadIdentity:

  val GrantType    = "urn:ietf:params:oauth:grant-type:jwt-bearer"
  val GrantProfile = "urn:ietf:params:oauth:grant-profile:wag"
  val AssertionTyp = "oauth-wag+jwt"

  /** Whether the authorization server's RFC 8414 metadata advertises both the
    * `jwt-bearer` grant type and the `wag` grant profile.
    */
  def supportsWag(server: AuthorizationServerMetadata): Boolean =
    server.authorization_grant_profiles_supported.exists(_.contains(GrantProfile)) &&
      server.grant_types_supported.exists(_.contains(GrantType))

  /** Fail-closed check of the authorization server's metadata and endpoint
    * transport security before sending any workload assertion.
    */
  def checkServer(server: AuthorizationServerMetadata): Either[OAuthError, Unit] =
    for
      _ <- ResourceIdentity.requireSecure(server.token_endpoint).leftMap(OAuthError.Insecure(_))
      _ <- Either.cond(server.grant_types_supported.exists(_.contains(GrantType)), (), OAuthError.GrantUnsupported(server.issuer, GrantType))
      _ <- Either.cond(
        server.authorization_grant_profiles_supported.exists(_.contains(GrantProfile)),
        (),
        OAuthError.GrantUnsupported(server.issuer, GrantProfile)
      )
    yield ()

  /** Client-side pre-flight validation of a workload assertion JWT before
    * sending it to the authorization server: verifies `typ` is `oauth-wag+jwt`,
    * `iss`, `sub`, and `jti` are non-empty, `aud` names `expectedAudience`,
    * and `exp` is in the future. Never includes raw token contents in errors.
    */
  def checkAssertion(assertion: String, expectedAudience: String, now: Long): Either[OAuthError, Unit] =
    def bad(why: String): OAuthError = OAuthError.UnexpectedTokenType(s"WAG: $why")
    for
      parts <- Jwt.parse(assertion).leftMap(_ => bad("malformed assertion"))
      _     <- Either.cond(parts.typ.contains(AssertionTyp), (), bad(s"header typ is not $AssertionTyp"))
      c      = parts.payload.hcursor
      _     <- Either.cond(c.get[String]("iss").toOption.exists(_.nonEmpty), (), bad("missing iss"))
      _     <- Either.cond(c.get[String]("sub").toOption.exists(_.nonEmpty), (), bad("missing sub"))
      _     <- Either.cond(c.get[String]("jti").toOption.exists(_.nonEmpty), (), bad("missing jti"))
      aud    = c.get[String]("aud").map(List(_)).orElse(c.get[List[String]]("aud")).getOrElse(Nil)
      _     <- Either.cond(aud.contains(expectedAudience), (), bad("aud does not match authorization server issuer"))
      _     <- Either.cond(c.get[Long]("exp").toOption.exists(_ > now), (), bad("assertion is expired or missing exp"))
    yield ()

  /** Exchanges a workload assertion (`oauth-wag+jwt`) for an access token at
    * `server.token_endpoint` using `grant_type=urn:ietf:params:oauth:grant-type:jwt-bearer`,
    * with optional RFC 8707 `resource`, optional `scopes`, and optional DPoP
    * proof-of-possession binding.
    */
  def exchange[F[_]: Async](
      http: Client[F],
      server: AuthorizationServerMetadata,
      assertion: String,
      resource: Option[String] = None,
      scopes: Set[String] = Set.empty,
      dpop: Option[Dpop.Key] = None
  ): F[TokenResponse] =
    for
      _   <- checkServer(server).liftTo[F]
      _   <- resource.traverse_(r => ResourceIdentity.from(r).leftMap(OAuthError.Insecure(_))).liftTo[F]
      now <- Async[F].realTime.map(_.toSeconds)
      _   <- checkAssertion(assertion, server.issuer, now).liftTo[F]
      params = List("grant_type" -> GrantType, "assertion" -> assertion) ++
        resource.map("resource" -> _) ++
        Option.when(scopes.nonEmpty)("scope" -> scopes.toList.sorted.mkString(" "))
      tokens <- OAuthEndpoint.postUnauthenticated[F, TokenResponse](http, server.token_endpoint, params, dpop = dpop)
      _      <- OAuthClient.checkTokenType(tokens).liftTo[F]
    yield tokens

  /** `scopes => token` for [[StepUpClient.create]]: validates server metadata
    * and the canonical MCP `resource` URI up front, then acquires a fresh
    * workload assertion and exchanges it on each authorization.
    */
  def authorizer[F[_]: Async](
      http: Client[F],
      server: AuthorizationServerMetadata,
      assertion: F[String],
      resource: String,
      dpop: Option[Dpop.Key] = None
  ): Either[OAuthError, Set[String] => F[TokenResponse]] =
    for
      _ <- checkServer(server)
      _ <- ResourceIdentity.from(resource).leftMap(OAuthError.Insecure(_))
    yield (scopes: Set[String]) => assertion.flatMap(a => exchange(http, server, a, Some(resource), scopes, dpop))
