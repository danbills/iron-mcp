package ironmcp
package auth

import cats.effect.std.SecureRandom
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.*
import org.http4s.client.Client

import scala.concurrent.duration.*

/** What one hostile peer can use up: memory, cache room, sign-in slots. */
class ResourceLimitsSuite extends CatsEffectSuite:
  import AuthFixtures.*

  /** Answers any request with a JSON body that never ends, counting the bytes pulled. */
  private def endless(pulled: Ref[IO, Long], status: Status): Client[IO] =
    val body = Stream.emit('['.toByte) ++ Stream.constant(' '.toByte, 8192).chunks.evalTap(c => pulled.update(_ + c.size)).unchunks
    Client[IO](_ => cats.effect.Resource.pure(Response[IO](status, body = body)))

  private val bound = BoundedBody.MaxBytes.toLong * 3 // discovery tries two URLs

  private def stopsReading(name: String, status: Status = Status.Ok)(call: Client[IO] => IO[Any]): Unit =
    test(s"$name stops reading an endless reply"):
      for
        pulled <- Ref.of[IO, Long](0L)
        _      <- call(endless(pulled, status)).attempt.timeout(20.seconds)
        n      <- pulled.get
      yield
        assert(n > 0L, "the body was never read")
        assert(n <= bound, s"read $n bytes")

  private val tokenEndpoint = (c: Client[IO]) =>
    OAuthEndpoint.post[IO, Json](c, issuer, "http://localhost/token", ClientAuth.SecretBasic("c", "s3cret"), Nil)

  stopsReading("a JWKS fetch")(c => JwksProvider.remote[IO](c, Uri.unsafeFromString("http://localhost/jwks")).flatMap(_.select(Some("k"), JwsAlgorithm.RS256)))
  stopsReading("a token request")(tokenEndpoint)
  stopsReading("a token error", Status.BadRequest)(tokenEndpoint)
  private def oauthClient(c: Client[IO]): IO[OAuthClient[IO]] =
    SecureRandom.javaSecuritySecureRandom[IO].map(OAuthClient(c, _, Set("http://localhost")))

  stopsReading("resource metadata discovery")(c =>
    oauthClient(c).flatMap(_.discoverFrom("http://localhost/.well-known/oauth-protected-resource", "http://localhost/mcp"))
  )
  stopsReading("authorization server discovery")(c => oauthClient(c).flatMap(_.authorizationServer("http://localhost")))
  stopsReading("Keycloak discovery")(c => new KeycloakClient[IO](c, Uri.unsafeFromString("http://localhost/realms/r")).discover)

  test("a full replay cache still has room for callers that hold little of it"):
    for
      cache  <- ReplayCache.inMemory[IO](maxEntries = 200)
      now    <- IO.realTime.map(_.toSeconds)
      greedy <- (1 to 1000).toList.traverse(i => cache.firstUseBy("greedy", s"greedy:$i", now + 600))
      other  <- cache.firstUseBy("other", "other:1", now + 600)
      again  <- cache.firstUseBy("other", "other:1", now + 600)
      replay <- cache.firstUseBy("greedy", "greedy:1", now + 600)
    yield
      assertEquals(greedy.count(identity), 100)
      assert(other, "another caller was locked out")
      assert(!again, "a replay was accepted")
      assert(!replay, "a replay was accepted")

  test("the replay cache never holds more than its maximum, and frees expired keys"):
    for
      cache <- ReplayCache.inMemory[IO](maxEntries = 10)
      now   <- IO.realTime.map(_.toSeconds)
      stale <- (1 to 10).toList.traverse(i => cache.firstUse(s"stale:$i", now - 1))
      live  <- (1 to 50).toList.traverse(i => cache.firstUseBy(s"caller-$i", s"live:$i", now + 600))
    yield
      assertEquals(stale.count(identity), 10)
      assertEquals(live.count(identity), 10)

  private def introspection(reply: String => IO[Json], calls: Ref[IO, List[String]], max: Int) =
    val http = Client.fromHttpApp(HttpApp[IO] { req =>
      req.as[UrlForm].flatMap { form =>
        val token = form.getFirstOrElse("token", "")
        calls.update(token :: _) *> reply(token).map(a => Response[IO](Status.Ok).withEntity(a))
      }
    })
    Introspection[IO](http, Introspection.Config(issuer, audience, "http://localhost/introspect", ClientAuth.SecretBasic("rs", "s3cret"), maxCacheEntries = max))

  private val active = claims(scope = "mcp:read").deepMerge(Json.obj("active" -> true.asJson))

  private def judged(token: String): Json = if token.startsWith("good") then active else Json.obj("active" -> false.asJson)

  test("made-up tokens do not push accepted ones out of the introspection cache"):
    for
      calls <- Ref.of[IO, List[String]](Nil)
      v     <- introspection(t => IO.pure(judged(t)), calls, max = 5)
      _     <- v.validate("good")
      _     <- (1 to 50).toList.traverse(i => v.validate(s"junk-$i"))
      again <- v.validate("good")
      asked <- calls.get
    yield
      assert(again.isRight)
      assertEquals(asked.count(_ == "good"), 1)

  test("a full introspection cache drops one answer, not all of them"):
    for
      calls <- Ref.of[IO, List[String]](Nil)
      v     <- introspection(t => IO.pure(judged(t)), calls, max = 5)
      _     <- (1 to 6).toList.traverse(i => v.validate(s"good-$i"))
      _     <- calls.set(Nil)
      _     <- v.validate("good-6")
      _     <- (1 to 5).toList.traverse(i => v.validate(s"good-$i"))
      asked <- calls.get
    yield assert(asked.size < 5, asked.toString)

  test("concurrent lookups of one token ask once; a cancelled one does not strand the others"):
    for
      calls   <- Ref.of[IO, List[String]](Nil)
      release <- Deferred[IO, Unit]
      v       <- introspection(t => release.get.as(judged(t)), calls, max = 5)
      asked    = calls.get.map(_.size)
      leader  <- v.validate("good").start
      _       <- asked.iterateUntil(_ == 1).timeout(5.seconds)
      rest    <- List.fill(20)(v.validate("good")).parSequence.start
      _       <- IO.sleep(100.millis)
      before  <- asked
      _       <- leader.cancel
      _       <- asked.iterateUntil(_ == 2).timeout(5.seconds)
      _       <- release.complete(())
      results <- rest.joinWithNever.timeout(5.seconds)
      after   <- asked
    yield
      assertEquals(before, 1)
      assertEquals(after, 2)
      assert(results.forall(_.isRight))

  test("sign-ins in progress are limited per user and in total"):
    import DownstreamAuth.{MaxPending, MaxPendingPerOwner, Pending, admit}
    def pending(user: String, until: Long) = Pending(Owner("https://idp.example", user), "v", until)
    val mine = (1 to 100).foldLeft(Map.empty[String, Pending]) { (m, i) =>
      admit(m, s"s$i", pending("alice", 100L + i), now = 0L).getOrElse(fail("refused"))
    }
    assertEquals(mine.keySet, (101 - MaxPendingPerOwner to 100).map(i => s"s$i").toSet)
    val full = (1 to MaxPending).map(i => s"s$i" -> pending(s"user-$i", 100L)).toMap
    assertEquals(admit(full, "new", pending("bob", 100L), now = 0L), None)
    assertEquals(admit(full, "new", pending("bob", 700L), now = 101L).map(_.keySet), Some(Set("new")))
