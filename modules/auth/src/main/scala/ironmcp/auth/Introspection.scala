package ironmcp
package auth

import cats.effect.syntax.all.*
import cats.effect.{Async, Deferred, Outcome, Ref}
import cats.syntax.all.*
import io.circe.Json
import org.http4s.client.Client

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.Base64
import scala.concurrent.duration.*

/** Token validation by asking the authorization server (RFC 7662).
  *
  * Slower than checking a JWT locally, but a revoked token stops working as
  * soon as the cache entry lapses, rather than when the token expires, and it
  * works for opaque tokens. Use it alone, or for high-risk calls only with
  * [[TokenValidator.layered]].
  *
  * The resource server authenticates to the endpoint as a client of its own
  * (`auth`). Answers are cached by the SHA-256 of the token, never the token
  * itself, for at most `cacheTtl` and never past the token's `exp`. Any
  * failure to get an answer is a refusal ([[AuthError.KeysUnavailable]],
  * `503`), never a pass.
  */
object Introspection:

  final case class Config(
      issuer: String,
      audience: String,
      endpoint: String,
      auth: ClientAuth,
      cacheTtl: FiniteDuration = 30.seconds,
      clockSkew: FiniteDuration = 60.seconds,
      /** For accepted and for refused tokens, each. */
      maxCacheEntries: Int = 10000
  )

  private type Answer  = Either[AuthError, TokenClaims]
  private type Answers = Map[String, (Answer, Long)]

  /** Accepted and refused tokens are kept apart, so made-up tokens cannot push
    * real ones out. `asking` holds the questions in flight.
    */
  private final case class Held[F[_]](accepted: Answers, refused: Answers, asking: Map[String, Deferred[F, Option[Answer]]]):
    def get(key: String, now: Long): Option[Answer] =
      accepted.get(key).orElse(refused.get(key)).filter(_._2 > now).map(_._1)

  def apply[F[_]](http: Client[F], config: Config)(using F: Async[F]): F[TokenValidator[F]] =
    ResourceIdentity.requireSecure(config.endpoint).leftMap(OAuthError.Insecure(_)).liftTo[F] *>
      Ref.of[F, Held[F]](Held(Map.empty, Map.empty, Map.empty)).map(held => token => validate(http, config, held, token))

  /** Concurrent lookups of one token share one question. */
  private def validate[F[_]](http: Client[F], config: Config, held: Ref[F, Held[F]], token: String)(using F: Async[F]): F[Answer] =
    val key = Base64.getUrlEncoder.withoutPadding.encodeToString(MessageDigest.getInstance("SHA-256").digest(token.getBytes(UTF_8)))

    def finish(mine: Deferred[F, Option[Answer]], now: Long, answer: Option[Answer]): F[Unit] =
      held.update { h =>
        val done = h.copy(asking = h.asking - key)
        answer match
          case None | Some(Left(AuthError.KeysUnavailable(_))) => done // never cache an outage
          case Some(refusal @ Left(_)) =>
            done.copy(refused = stored(done.refused, key, refusal, now + config.cacheTtl.toSeconds, now, config.maxCacheEntries))
          case Some(pass @ Right(claims)) =>
            val until = math.min(claims.exp, now + config.cacheTtl.toSeconds)
            done.copy(accepted = stored(done.accepted, key, pass, until, now, config.maxCacheEntries))
      } *> mine.complete(answer).void

    val attempt: F[Option[Answer]] =
      (F.realTime.map(_.toSeconds), Deferred[F, Option[Answer]]).flatMapN { (now, mine) =>
        val question: F[Answer] =
          ask(http, config, token)
            .map(json => judge(json, now, config))
            .handleError(e => Left(AuthError.KeysUnavailable(s"introspection: ${e.getMessage}")))
        F.uncancelable { poll =>
          held.modify { h =>
            (h.get(key, now), h.asking.get(key)) match
              case (Some(answer), _)     => (h, F.pure(Option(answer)))
              case (None, Some(running)) => (h, poll(running.get))
              case (None, None) =>
                val asked = poll(question).guaranteeCase {
                  case Outcome.Succeeded(fa) => fa.flatMap(a => finish(mine, now, Some(a)))
                  case _                     => finish(mine, now, None)
                }
                (h.copy(asking = h.asking.updated(key, mine)), asked.map(Option(_)))
          }.flatten
        }
      }

    // None: the caller that was asking was cancelled, so ask again.
    attempt.flatMap(_.fold(validate(http, config, held, token))(F.pure))

  /** At most `max` answers: expired ones go first, then the one closest to expiry. */
  private def stored(answers: Answers, key: String, answer: Answer, until: Long, now: Long, max: Int): Answers =
    val live = if answers.size >= max then answers.filter(_._2._2 > now) else answers
    val room = if live.size >= max then live.minByOption(_._2._2).fold(live)((oldest, _) => live - oldest) else live
    if room.size < max then room.updated(key, (answer, until)) else room

  private def ask[F[_]: Async](http: Client[F], config: Config, token: String): F[Json] =
    OAuthEndpoint.post[F, Json](http, config.issuer, config.endpoint, config.auth, List("token" -> token, "token_type_hint" -> "access_token"))

  /** The answer, checked as strictly as a local JWT would be. */
  private[auth] def judge(json: Json, now: Long, config: Config): Either[AuthError, TokenClaims] =
    val c = json.hcursor
    val skew = config.clockSkew.toSeconds
    if !c.get[Boolean]("active").getOrElse(false) then Left(AuthError.Inactive)
    else
      // `iss` may be left out: the endpoint speaks for its own issuer.
      val withIss = if c.downField("iss").succeeded then json else json.deepMerge(Json.obj("iss" -> Json.fromString(config.issuer)))
      for
        _      <- Either.cond(c.downField("exp").succeeded, (), AuthError.MissingClaim("exp"))
        claims <- withIss.as[TokenClaims].leftMap(e => AuthError.MalformedToken(e.message))
        _      <- Either.cond(claims.iss == config.issuer, (), AuthError.IssuerMismatch(config.issuer, claims.iss))
        _      <- Either.cond(claims.aud.contains(config.audience), (), AuthError.WrongAudience(config.audience, claims.aud))
        _      <- Either.cond(claims.exp + skew >= now, (), AuthError.Expired(claims.exp, now))
        _      <- claims.nbf.traverse_(nbf => Either.cond(nbf - skew <= now, (), AuthError.Premature(nbf, now)))
      yield claims
