package ironmcp
package auth

import cats.Monad
import cats.effect.{Async, Ref, Sync}
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import org.http4s.{Header, Uri}
import org.http4s.client.Client
import org.typelevel.ci.CIString

import java.net.URI
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.{US_ASCII, UTF_8}
import java.security.spec.ECGenParameterSpec
import java.security.{KeyPair, KeyPairGenerator, MessageDigest, SecureRandom}
import java.util.Base64
import javax.crypto.{Cipher, SecretKey}
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}
import scala.collection.immutable.TreeMap
import scala.concurrent.duration.*

/** Whether this resource server takes DPoP-bound tokens (RFC 9449).
  *
  * A token bound to a key (`cnf.jkt`) is useless without that key's private
  * half: each request carries a fresh proof, signed with the key, naming the
  * method, the URL and a hash of the token. A token copied from a log, a proxy
  * or a compromised client cannot be replayed by anyone else.
  */
enum DpopPolicy:
  /** Bearer tokens are accepted; a token bound to a key must come with a
    * valid proof from that key, and is refused as a plain Bearer token.
    */
  case Allowed

  /** Only DPoP-bound tokens, each with a valid proof. */
  case Required

/** Stateless server-provided DPoP nonces (RFC 9449 §9, `ext-auth` DPoP profile).
  *
  * Each nonce is an opaque URL-safe string sealing the server's issue timestamp
  * with AES-256-GCM (and optional associated-data binding, such as a key
  * thumbprint or client identifier). Zero server-side state is kept: any replica
  * sharing the 32-byte key can issue and verify nonces within `maxAge`.
  *
  * @param maxAge           how long an issued nonce remains valid
  * @param clockSkew        tolerance for slightly ahead timestamps across replicas
  * @param emitOnSuccess    when `true`, [[McpAuthServer]] also includes a fresh
  *                         `DPoP-Nonce` header on successful DPoP responses so
  *                         clients can refresh their cached nonce proactively
  * @param bindToThumbprint when `true`, [[McpAuthServer]] binds each issued nonce
  *                         to the token's DPoP key thumbprint (`cnf.jkt`) via AEAD
  *                         associated data
  */
final class DpopNonce private (
    key: SecretKey,
    val maxAge: FiniteDuration,
    val clockSkew: FiniteDuration,
    val emitOnSuccess: Boolean,
    val bindToThumbprint: Boolean
):
  /** Issues a fresh opaque URL-safe nonce sealed at `nowSeconds`. */
  def issueAt(nowSeconds: Long, binding: Option[String] = None): String =
    val iv = new Array[Byte](DpopNonce.IvBytes)
    DpopNonce.random.nextBytes(iv)
    val plain = ByteBuffer.allocate(DpopNonce.PlainBytes).putLong(nowSeconds).array()
    val cipher = Cipher.getInstance("AES/GCM/NoPadding")
    cipher.init(Cipher.ENCRYPT_MODE, key, new GCMParameterSpec(DpopNonce.TagBits, iv))
    cipher.updateAAD(DpopNonce.aad(binding))
    val ciphertext = cipher.doFinal(plain)
    val out = ByteBuffer.allocate(DpopNonce.SealedBytes).put(DpopNonce.Version).put(iv).put(ciphertext).array()
    Base64.getUrlEncoder.withoutPadding.encodeToString(out)

  /** Issues a fresh opaque URL-safe nonce using the effect clock. */
  def issue[F[_]: Sync](binding: Option[String] = None): F[String] =
    Sync[F].realTime.flatMap(now => Sync[F].delay(issueAt(now.toSeconds, binding)))

  /** Decrypts and validates `nonce` against `nowSeconds` and `binding`.
    * Returns the sealed issue timestamp (epoch seconds) on success.
    */
  def verifyAt(nonce: String, nowSeconds: Long, binding: Option[String] = None): Either[String, Long] =
    if nonce.isEmpty || nonce.length > DpopNonce.MaxNonceChars || !DpopNonce.isBase64Url(nonce) then Left("malformed nonce")
    else
      val decoded = Either.catchNonFatal(Base64.getUrlDecoder.decode(nonce)).leftMap(_ => "malformed nonce")
      decoded.flatMap { bytes =>
        if bytes.length != DpopNonce.SealedBytes || bytes(0) != DpopNonce.Version then Left("invalid nonce")
        else
          Either
            .catchNonFatal {
              val iv = bytes.slice(1, 1 + DpopNonce.IvBytes)
              val ct = bytes.drop(1 + DpopNonce.IvBytes)
              val cipher = Cipher.getInstance("AES/GCM/NoPadding")
              cipher.init(Cipher.DECRYPT_MODE, key, new GCMParameterSpec(DpopNonce.TagBits, iv))
              cipher.updateAAD(DpopNonce.aad(binding))
              ByteBuffer.wrap(cipher.doFinal(ct)).getLong
            }
            .leftMap(_ => "invalid nonce")
            .flatMap { issuedAt =>
              if issuedAt > nowSeconds + clockSkew.toSeconds then Left("nonce timestamp is in the future")
              else if issuedAt < nowSeconds - maxAge.toSeconds then Left("nonce has expired")
              else Right(issuedAt)
            }
      }

  /** Validates `nonce` using the effect clock. */
  def verify[F[_]: Sync](nonce: String, binding: Option[String] = None): F[Either[String, Long]] =
    Sync[F].realTime.flatMap(now => Sync[F].delay(verifyAt(nonce, now.toSeconds, binding)))

object DpopNonce:
  private val Version: Byte              = 1
  private val IvBytes: Int               = 12
  private val TagBits: Int               = 128
  private val TagBytes: Int              = TagBits / 8
  private val PlainBytes: Int            = 8
  private val SealedBytes: Int           = 1 + IvBytes + PlainBytes + TagBytes
  private val MaxNonceChars: Int         = 256
  private val DomainUnbound: Array[Byte] = "iron-mcp-dpop-nonce.v1\u0000".getBytes(UTF_8)
  private val DomainBoundPrefix: String  = "iron-mcp-dpop-nonce.v1\u0001"
  private val random                     = new SecureRandom()

  private def aad(binding: Option[String]): Array[Byte] =
    binding.fold(DomainUnbound)(b => (DomainBoundPrefix + b).getBytes(UTF_8))

  private def isBase64Url(s: String): Boolean =
    var i = 0
    while i < s.length do
      val c = s(i)
      val ok = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-' || c == '_'
      if !ok then return false
      i += 1
    true

  /** Creates a stateless AEAD nonce issuer/validator from a 32-byte AES-256 key. */
  def fromKey(
      key: Array[Byte],
      maxAge: FiniteDuration = 5.minutes,
      clockSkew: FiniteDuration = 30.seconds,
      emitOnSuccess: Boolean = false,
      bindToThumbprint: Boolean = false
  ): Either[String, DpopNonce] =
    for
      _ <- Either.cond(key.length == 32, (), "the DPoP nonce key must be 32 bytes (AES-256)")
      _ <- Either.cond(maxAge > Duration.Zero, (), "maxAge must be positive")
      _ <- Either.cond(clockSkew >= Duration.Zero, (), "clockSkew must be non-negative")
    yield new DpopNonce(new SecretKeySpec(key.clone(), "AES"), maxAge, clockSkew, emitOnSuccess, bindToThumbprint)

  /** Generates a random 32-byte AES-256 key for a single-instance server or tests. */
  def generate[F[_]: Sync](
      maxAge: FiniteDuration = 5.minutes,
      clockSkew: FiniteDuration = 30.seconds,
      emitOnSuccess: Boolean = false,
      bindToThumbprint: Boolean = false
  ): F[DpopNonce] =
    Sync[F].delay {
      val raw = new Array[Byte](32)
      random.nextBytes(raw)
      fromKey(raw, maxAge, clockSkew, emitOnSuccess, bindToThumbprint)
        .fold(e => throw new IllegalArgumentException(e), identity)
    }

/** Remembers the proofs already used, so each is good once. */
trait ReplayCache[F[_]]:
  /** `true` the first time `key` is seen before `until`, `false` after. */
  def firstUse(key: String, until: Long): F[Boolean]

  /** [[firstUse]], naming who presented the key (a DPoP key thumbprint, a
    * client id), so a cache with limited room can keep one caller from using
    * all of it. `key` alone must already be unique across callers.
    */
  def firstUseBy(@annotation.unused caller: String, key: String, until: Long): F[Boolean] = firstUse(key, until)

object ReplayCache:
  /** In one process. Several replicas need a shared store (Valkey, with
    * `SET key 1 NX EXAT until`).
    *
    * Keys are dropped once they expire. A full cache refuses rather than
    * forget (fail closed), so past half of `maxEntries` a caller that already
    * holds 1% of them is refused: one busy or hostile caller cannot lock out
    * the rest.
    */
  def inMemory[F[_]: Sync](maxEntries: Int = 200000): F[ReplayCache[F]] =
    Ref.of[F, Seen](Seen.empty).map(fromRef(_, maxEntries))

  /** For constructors that cannot run an effect: the state is allocated
    * eagerly, once, as `Ref.unsafe` does.
    */
  def unsafeInMemory[F[_]: Sync](maxEntries: Int = 200000): ReplayCache[F] =
    fromRef(Ref.unsafe[F, Seen](Seen.empty), maxEntries)

  /** @param held     how many live keys each named caller has
    * @param expiring the same keys by expiry, so dropping them needs no scan
    */
  private final case class Seen(
      keys: Set[String],
      held: Map[String, Int],
      expiring: TreeMap[Long, List[(String, Option[String])]]
  ):
    def purged(now: Long): Seen =
      val gone = expiring.rangeUntil(now)
      if gone.isEmpty then this
      else
        gone.valuesIterator.flatten.foldLeft(copy(expiring = expiring.rangeFrom(now))) { case (s, (key, caller)) =>
          s.copy(keys = s.keys - key, held = caller.fold(s.held)(c => s.held.updatedWith(c)(_.map(_ - 1).filter(_ > 0))))
        }

    def hasRoom(caller: Option[String], maxEntries: Int): Boolean =
      keys.size < maxEntries &&
        (keys.size < maxEntries / 2 || caller.forall(c => held.getOrElse(c, 0) < math.max(1, maxEntries / 100)))

    def added(key: String, caller: Option[String], until: Long): Seen =
      Seen(
        keys + key,
        caller.fold(held)(c => held.updated(c, held.getOrElse(c, 0) + 1)),
        expiring.updated(until, (key, caller) :: expiring.getOrElse(until, Nil))
      )

  private object Seen:
    val empty: Seen = Seen(Set.empty, Map.empty, TreeMap.empty)

  private def fromRef[F[_]: Sync](ref: Ref[F, Seen], maxEntries: Int): ReplayCache[F] = new ReplayCache[F]:
    def firstUse(key: String, until: Long): F[Boolean]                                    = use(None, key, until)
    override def firstUseBy(caller: String, key: String, until: Long): F[Boolean] = use(Some(caller), key, until)

    private def use(caller: Option[String], key: String, until: Long): F[Boolean] =
      Sync[F].realTime.flatMap { now =>
        ref.modify { seen =>
          val live = seen.purged(now.toSeconds)
          if live.keys.contains(key) || !live.hasRoom(caller, maxEntries) then (live, false)
          else (live.added(key, caller, until), true)
        }
      }

/** RFC 9449 Demonstrating Proof of Possession, both sides. */
object Dpop:

  val HeaderName: CIString = CIString("DPoP")
  val NonceHeader: CIString = CIString("DPoP-Nonce")
  val ProofType = "dpop+jwt"

  /** How proofs are checked at the resource server. */
  final case class Settings(
      algorithms: Set[JwsAlgorithm] = Set(JwsAlgorithm.ES256, JwsAlgorithm.EdDSA, JwsAlgorithm.PS256, JwsAlgorithm.RS256),
      /** How old a proof may be; also how long its `jti` is remembered. */
      window: FiniteDuration = 2.minutes,
      clockSkew: FiniteDuration = 30.seconds,
      maxProofBytes: Int = 4096,
      /** Optional server-provided DPoP nonce issuer/validator (RFC 9449 §9).
        * When set, proofs must carry a valid, unexpired `nonce` claim; missing,
        * expired, or invalid nonces fail with [[AuthError.UseDpopNonce]].
        */
      nonce: Option[DpopNonce] = None
  )

  /** What a checked proof says. */
  final case class Proof(thumbprint: String, jti: String, iat: Long)

  /** `BASE64URL(SHA-256(token))`: the `ath` a proof carries for `token`. */
  def tokenHash(token: String): String =
    Base64.getUrlEncoder.withoutPadding.encodeToString(MessageDigest.getInstance("SHA-256").digest(token.getBytes(US_ASCII)))

  /** `htu` as RFC 9449 §4.3 compares it: scheme and host lowercased, default
    * port dropped, no query or fragment.
    */
  def normalizeHtu(url: String): Option[String] =
    scala.util.Try(new URI(url)).toOption.filter(u => u.getScheme != null && u.getHost != null).map { u =>
      val scheme = u.getScheme.toLowerCase
      val port = (scheme, u.getPort) match
        case (_, -1) | ("https", 443) | ("http", 80) => ""
        case (_, p)                                   => s":$p"
      val rawPath = Option(u.getRawPath).filter(_.nonEmpty).getOrElse("/")
      val path    = if rawPath.length > 1 then rawPath.stripSuffix("/") else rawPath
      s"$scheme://${u.getHost.toLowerCase}$port$path"
    }

  /** Checks a proof's form, signature and claims (RFC 9449 §4.3, steps 1-11
    * but replay, which needs state: see [[verify]]).
    *
    * @param htm         the request's method
    * @param htu         the URL the client was sending to (the resource's public URL)
    * @param accessToken the token it accompanies, for `ath`
    */
  def check(
      proof: String,
      htm: String,
      htu: String,
      accessToken: Option[String],
      now: Long,
      settings: Settings,
      expectedThumbprint: Option[String] = None
  ): Either[AuthError, Proof] =
    def bad(reason: String) = AuthError.InvalidDpopProof(reason)
    for
      parts <- Jwt.parse(proof, settings.maxProofBytes).leftMap(e => bad(e.description))
      _     <- Either.cond(parts.typ.contains(ProofType), (), bad(s"typ is not $ProofType"))
      alg   <- Jwt.algorithm(parts, settings.algorithms.filter(_.isAsymmetric)).leftMap(_ => bad(s"algorithm '${parts.algorithm}' is not accepted"))
      jwk   <- parts.header("jwk").toRight(bad("no jwk")).flatMap(_.as[Jwk].leftMap(_ => bad("the jwk is malformed")))
      _     <- Either.cond(jwk.d.isEmpty, (), bad("the jwk holds a private key"))
      key   <- jwk.copy(alg = None, use = None, key_ops = None, kid = None).toVerificationKey.leftMap(bad)
      _     <- Either.cond(key.fits(alg), (), bad("the jwk does not fit the algorithm"))
      _     <- Jwt.verify(parts, key.key, Set(alg)).leftMap(_ => bad("the signature does not verify"))
      thumb <- jwk.thumbprint.leftMap(bad)
      _ <- expectedThumbprint.traverse_ { jkt =>
        Either.cond(
          MessageDigest.isEqual(thumb.getBytes(US_ASCII), jkt.getBytes(US_ASCII)),
          (),
          bad("the proof's key is not the token's")
        )
      }
      c      = parts.payload.hcursor
      jti   <- c.get[String]("jti").leftMap(_ => bad("no jti")).filterOrElse(j => j.nonEmpty && j.length <= 256, bad("jti is empty or too long"))
      m     <- c.get[String]("htm").leftMap(_ => bad("no htm"))
      _     <- Either.cond(m == htm, (), bad(s"htm '$m' is not '$htm'"))
      u     <- c.get[String]("htu").leftMap(_ => bad("no htu"))
      uUri  <- scala.util.Try(new URI(u)).toEither.leftMap(_ => bad("htu is not a valid URI"))
      _     <- Either.cond(uUri.getRawQuery == null && uUri.getRawFragment == null, (), bad("htu must not contain query or fragment"))
      _     <- Either.cond(normalizeHtu(u).isDefined && normalizeHtu(u) == normalizeHtu(htu), (), bad("htu does not name this resource"))
      iat   <- c.get[Long]("iat").leftMap(_ => bad("no iat"))
      _     <- Either.cond(iat <= now + settings.clockSkew.toSeconds, (), bad("iat is in the future"))
      _     <- Either.cond(iat >= now - settings.window.toSeconds, (), bad("the proof is too old"))
      _ <- accessToken.traverse_ { token =>
        c.get[String]("ath").leftMap(_ => bad("no ath")).flatMap { ath =>
          Either.cond(MessageDigest.isEqual(ath.getBytes(UTF_8), tokenHash(token).getBytes(UTF_8)), (), bad("ath does not match the token"))
        }
      }
      _ <- settings.nonce.traverse_ { dn =>
        val binding = Option.when(dn.bindToThumbprint)(thumb)
        c.get[String]("nonce")
          .leftMap(_ => AuthError.UseDpopNonce("missing nonce"))
          .flatMap(n => dn.verifyAt(n, now, binding).leftMap(AuthError.UseDpopNonce(_)))
      }
    yield Proof(thumb, jti, iat)

  /** [[check]], then refuses a proof already used. */
  def verify[F[_]: Monad](
      proof: String,
      htm: String,
      htu: String,
      accessToken: Option[String],
      now: Long,
      settings: Settings,
      replay: ReplayCache[F],
      expectedThumbprint: Option[String] = None
  ): F[Either[AuthError, Proof]] =
    check(proof, htm, htu, accessToken, now, settings, expectedThumbprint) match
      case Left(e) => e.asLeft[Proof].pure[F]
      case Right(p) =>
        replay
          .firstUseBy(p.thumbprint, s"${p.thumbprint}:${p.jti}", p.iat + settings.window.toSeconds + settings.clockSkew.toSeconds)
          .map(first => Either.cond(first, p, AuthError.InvalidDpopProof("the proof was already used")))

  /** A client's DPoP key: it signs a proof for each request.
    *
    * Keep one per client installation for the life of its tokens: the tokens
    * are bound to it, and a new key means new tokens.
    */
  final class Key private (pair: KeyPair, val algorithm: JwsAlgorithm):
    val jwk: Jwk = Jwk.fromPublicKey(pair.getPublic).fold(e => throw new IllegalStateException(e), identity)

    /** RFC 7638 thumbprint: what the authorization server puts in `cnf.jkt`. */
    val thumbprint: String = jwk.thumbprint.fold(e => throw new IllegalStateException(e), identity)

    /** A fresh proof for one request to `url` with `method`, carrying the
      * hash of `accessToken` (to a resource server) and the server's `nonce`
      * if it asked for one.
      */
    def proof[F[_]: Sync](method: String, url: String, accessToken: Option[String] = None, nonce: Option[String] = None): F[String] =
      Sync[F].realTime.flatMap { now =>
        Sync[F].delay {
          val jti = new Array[Byte](16)
          Key.random.nextBytes(jti)
          val claims = JsonObject.fromIterable(
            List(
              "jti" -> Base64.getUrlEncoder.withoutPadding.encodeToString(jti).asJson,
              "htm" -> method.asJson,
              "htu" -> normalizeHtu(url).getOrElse(url).asJson,
              "iat" -> now.toSeconds.asJson
            ) ++ accessToken.map(t => "ath" -> tokenHash(t).asJson) ++ nonce.map(n => "nonce" -> n.asJson)
          )
          Jwt.sign(algorithm, pair.getPrivate, JsonObject("typ" -> ProofType.asJson, "jwk" -> jwk.asJson), Json.fromJsonObject(claims))
        }
      }

  object Key:
    private val random = new SecureRandom()

    /** A new P-256 key (ES256). */
    def generate[F[_]: Sync]: F[Key] =
      Sync[F].delay {
        val g = KeyPairGenerator.getInstance("EC")
        g.initialize(new ECGenParameterSpec("secp256r1"))
        new Key(g.generateKeyPair(), JwsAlgorithm.ES256)
      }

    /** An existing key pair (from a keystore), with its algorithm. */
    def of(pair: KeyPair, algorithm: JwsAlgorithm): Either[String, Key] =
      Jws.keyFits(algorithm, pair.getPublic).as(new Key(pair, algorithm))

  /** Client middleware: every request that carries `Authorization: DPoP
    * <token>` gets a fresh proof for its method and URL. If the server
    * answers `use_dpop_nonce` with a `DPoP-Nonce`, the request is sent once
    * more with that nonce, and the nonce is kept for later requests.
    */
  def client[F[_]: Async](underlying: Client[F], key: Key): F[Client[F]] =
    Ref.of[F, Map[String, String]](Map.empty).map { nonces =>
      Client[F] { request =>
        val token = request.headers.get(CIString("Authorization")).map(_.head.value).collect {
          case v if v.regionMatches(true, 0, "DPoP ", 0, 5) => v.drop(5).trim
        }
        token match
          case None => underlying.run(request)
          case Some(t) =>
            val targetOrigin = originOf(request.uri)
            def send(n: Option[String]) =
              cats.effect.Resource.eval(key.proof[F](request.method.name, urlOf(request.uri), Some(t), n)).flatMap { proof =>
                underlying.run(request.putHeaders(Header.Raw(HeaderName, proof)))
              }
            cats.effect.Resource.eval(nonces.get.map(_.get(targetOrigin))).flatMap(send).flatMap { response =>
              val asked = response.headers.get(NonceHeader).map(_.head.value)
              val challenges = AuthChallenge.parse(response.headers.get(AuthChallenge.HeaderName).toList.flatMap(_.toList.map(_.value)))
              val wantsNonce = response.status.code == 401 &&
                challenges.exists(c => c.scheme.equalsIgnoreCase("DPoP") && c.error.contains("use_dpop_nonce"))
              asked match
                case Some(n) if wantsNonce => cats.effect.Resource.eval(nonces.update(_.updated(targetOrigin, n))) >> send(Some(n))
                case Some(n)               => cats.effect.Resource.eval(nonces.update(_.updated(targetOrigin, n))).as(response)
                case None                  => cats.effect.Resource.pure(response)
            }
      }
    }

  private def originOf(uri: Uri): String =
    val scheme = uri.scheme.map(_.value.toLowerCase).getOrElse("")
    val host   = uri.authority.map(_.host.value.toLowerCase).getOrElse("")
    val port = (scheme, uri.authority.flatMap(_.port)) match
      case (_, None) | ("https", Some(443)) | ("http", Some(80)) => ""
      case (_, Some(p))                                          => s":$p"
    s"$scheme://$host$port"

  private def urlOf(uri: Uri): String = uri.copy(query = org.http4s.Query.empty, fragment = None).renderString
