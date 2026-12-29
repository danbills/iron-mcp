package ironmcp
package events

import cats.effect.IO
import ironmcp.laws.*

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** JVM stateful `Commands` suite verifying [[FileWebhookStore]] + [[WebhookStore.journaled]]
  * persistence, snapshots, secret rotation, endpoint verification cache, and restarts against
  * the pure [[WebhookStoreState]] reference model.
  */
class FileWebhookStoreCommandsSuite extends LawSuite:

  private def deleteRecursive(dir: Path): Unit =
    if Files.exists(dir) then
      val stream = Files.walk(dir)
      try stream.iterator.asScala.toList.sortBy(_.toString.length).reverse.foreach(Files.deleteIfExists)
      finally stream.close()

  private object JournaledWebhookStoreCommands extends WebhookStoreCommandsBase:

    override def supportsRestart: Boolean = true

    def newSut(state: State): Sut =
      val dir = Files.createTempDirectory("iron-mcp-webhook-cmds-")
      def openStore(rt: TestRuntime): (WebhookStore[IO], IO[Unit]) =
        val res = FileWebhookStore
          .open[IO](dir, snapshotEvery = 4, fsync = false)
          .flatMap(WebhookStore.journaled[IO](_))
        rt.acquire(res)

      val rt               = TestRuntime(0L)
      val (store, release) = openStore(rt)
      new WebhookStoreCommandsBase.StoreSut(
        runtime = rt,
        store = store,
        release = release,
        reopenFn = openStore,
        cleanupFn = () => deleteRecursive(dir)
      )

  checkLaws(
    EffectCommands.laws(
      "FileWebhookStore.journaled (with RestartJournal)",
      JournaledWebhookStoreCommands,
      coverage = Coverage.hit("RestartJournal") :: WebhookStoreCommandsBase.baseCoverage,
      scale = 0.35
    )
  )
