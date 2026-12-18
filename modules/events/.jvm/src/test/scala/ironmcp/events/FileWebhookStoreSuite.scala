package ironmcp
package events

import cats.effect.IO
import io.circe.JsonObject
import io.circe.syntax.*
import munit.CatsEffectSuite

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class FileWebhookStoreSuite extends CatsEffectSuite:

  private def withTempDir[A](f: Path => IO[A]): IO[A] =
    IO.blocking(Files.createTempDirectory("iron-mcp-webhook-store-")).bracket(f) { dir =>
      IO.blocking {
        val stream = Files.walk(dir)
        try stream.iterator.asScala.toList.sortBy(_.toString.length).reverse.foreach(Files.deleteIfExists)
        finally stream.close()
      }
    }

  test("FileWebhookStore persists no-expiry subscriptions and verified endpoints across restarts"):
    val sec = WebhookSecret.fromBytes(Array.fill[Byte](32)(9)).fold(fail(_), identity)
    val key = SubscriptionKey("principal-a", "https://hooks.example.com/v1", "order.created", Some(JsonObject("region" -> "us".asJson)))

    withTempDir { dir =>
      val firstRun = FileWebhookStore.open[IO](dir).flatMap(WebhookStore.journaled[IO](_)).use { store =>
        for
          up <- store.upsert(key, sec, refreshBeforeMs = None, cursor = Some("42"), schemaEpoch = "epoch-1")
          _  <- store.advanceCursor(up.subscription.id, Some("99"))
          _  <- store.markEndpointVerified("principal-a", "https://hooks.example.com/v1")
        yield up.subscription.id
      }

      val secondRun = FileWebhookStore.open[IO](dir).flatMap(WebhookStore.journaled[IO](_)).use { store =>
        for
          recovered <- store.get(key)
          verified  <- store.isEndpointVerified("principal-a", "https://hooks.example.com/v1")
          other     <- store.isEndpointVerified("principal-b", "https://hooks.example.com/v1")
        yield (recovered, verified, other)
      }

      for
        id                        <- firstRun
        (recovered, verified, oth) <- secondRun
      yield
        val sub = recovered.getOrElse(fail("subscription did not survive restart"))
        assertEquals(sub.id, id)
        assertEquals(sub.refreshBeforeMs, None)
        assertEquals(sub.cursor, Some("99"))
        assertEquals(sub.schemaEpoch, "epoch-1")
        assertEquals(sub.secret, sec)
        assert(verified)
        assert(!oth)
    }
