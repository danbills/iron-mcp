package ironmcp
package events

import cats.effect.{Resource, Sync}
import ironmcp.eventlog.FileEventJournal

import java.nio.file.Path

/** A [[WebhookJournal]] persisted in a directory via [[FileEventJournal]] (JVM-only).
  *
  * Stores webhook subscriptions (including no-expiry subscriptions and secret rotation state)
  * and per-`(principal, url)` endpoint verification records across server restarts in owner-only
  * JSON-lines segments and atomic snapshots.
  */
object FileWebhookStore:

  def open[F[_]: Sync](
      dir: Path,
      snapshotEvery: Int = 4096,
      fsync: Boolean = true
  ): Resource[F, WebhookJournal[F]] =
    FileEventJournal.open[F, WebhookStoreEvent, WebhookStoreState](dir, snapshotEvery, fsync)
