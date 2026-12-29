package ironmcp.laws

import cats.effect.{IO, Outcome, Resource}
import cats.effect.kernel.testkit.TestContext
import cats.effect.unsafe.{IORuntime, IORuntimeConfig, Scheduler}

import scala.concurrent.duration.FiniteDuration

/** Synchronous, deterministic Cats Effect runtime backed by `TestContext` (JVM, Scala Native, and Scala.js).
  *
  * Executes `IO` programs (including `IO.sleep`, `Clock[IO].realTime`, `Ref`, `Deferred`, `Queue`, `parTupled`,
  * and fiber cancellation) with zero OS threads and zero wall-clock waiting, directly inside `org.scalacheck.Prop`
  * and `org.scalacheck.commands.Commands`.
  */
final class TestRuntime private (val context: TestContext, val runtime: IORuntime):

  def seed: String             = context.seed
  def now: FiniteDuration      = context.now()
  def nowMs: Long              = context.now().toMillis
  def nowSec: Long             = context.now().toSeconds
  def tick(): Unit             = context.tick()
  def tickAll(): Unit          = context.tickAll()
  def hasPendingTasks: Boolean = context.state.tasks.nonEmpty

  /** Advances virtual time by `delta` and ticks all ready fibers and timers instantaneously. */
  def advance(delta: FiniteDuration): Unit = context.advanceAndTick(delta)

  /** Runs `io` synchronously on `context`.
    *
    * When `tickAllTimers` is `false` (default, ideal for step-by-step `Commands`), runs only immediately-ready
    * fibers without advancing virtual time. When `true`, advances virtual time through all scheduled timers.
    * Throws `IllegalStateException` if `io` fails to complete (deadlock or unadvanced timer) or is canceled.
    */
  def run[A](io: IO[A], tickAllTimers: Boolean = false): A =
    var outcome: Option[Outcome[cats.Id, Throwable, A]] = None
    io.unsafeRunAsyncOutcome(o => outcome = Some(o))(using runtime)
    if tickAllTimers then context.tickAll() else context.tick()
    outcome match
      case Some(Outcome.Succeeded(a)) => a
      case Some(Outcome.Errored(e))   => throw e
      case Some(Outcome.Canceled()) =>
        throw new IllegalStateException(s"TestRuntime: IO was canceled (now=${nowMs}ms, seed=$seed)")
      case None =>
        throw new IllegalStateException(
          s"TestRuntime: IO did not complete (deadlock or waiting on timer; now=${nowMs}ms, pendingTasks=${context.state.tasks.size}, seed=$seed)"
        )

  /** Acquires a `Resource[IO, A]` synchronously, returning the resource value and its finalizer `IO[Unit]`. */
  def acquire[A](res: Resource[IO, A]): (A, IO[Unit]) = run(res.allocated)

object TestRuntime:

  private val base64Chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

  /** Encodes a `Long` in the Base64 decimal format expected by `TestContext.apply(seed: String)`,
    * without `java.util.Base64` so it works identically on JVM, Scala Native, and Scala.js.
    */
  private def encodeSeedLong(seed: Long): String =
    val bytes = seed.toString.getBytes(java.nio.charset.StandardCharsets.UTF_8)
    val sb    = new StringBuilder(((bytes.length + 2) / 3) * 4)
    var i     = 0
    while i < bytes.length do
      val b0 = bytes(i) & 0xff
      val b1 = if i + 1 < bytes.length then bytes(i + 1) & 0xff else 0
      val b2 = if i + 2 < bytes.length then bytes(i + 2) & 0xff else 0
      sb.append(base64Chars((b0 >>> 2) & 0x3f))
      sb.append(base64Chars(((b0 & 0x03) << 4) | ((b1 >>> 4) & 0x0f)))
      sb.append(if i + 1 < bytes.length then base64Chars(((b1 & 0x0f) << 2) | ((b2 >>> 6) & 0x03)) else '=')
      sb.append(if i + 2 < bytes.length then base64Chars(b2 & 0x3f) else '=')
      i += 3
    sb.toString

  private def build(tc: TestContext): TestRuntime =
    val scheduler: Scheduler = new Scheduler:
      def sleep(delay: FiniteDuration, task: Runnable): Runnable =
        val cancel = tc.schedule(delay, task)
        () => cancel()
      def nowMillis(): Long      = tc.now().toMillis
      def monotonicNanos(): Long = tc.now().toNanos

    val rt = IORuntime(
      compute = tc,
      blocking = tc.deriveBlocking(),
      scheduler = scheduler,
      shutdown = () => (),
      config = IORuntimeConfig()
    )
    new TestRuntime(tc, rt)

  def apply(seed: Long): TestRuntime   = build(TestContext(encodeSeedLong(seed)))
  def apply(seed: String): TestRuntime = build(TestContext(seed))
  def apply(): TestRuntime             = build(TestContext())

  /** One-shot helper: runs a full `IO[A]` deterministically with `tickAllTimers = true`. */
  def run[A](io: IO[A], seed: Long = 0L, tickAllTimers: Boolean = true): A =
    apply(seed).run(io, tickAllTimers = tickAllTimers)
