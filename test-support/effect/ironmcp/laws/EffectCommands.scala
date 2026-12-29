package ironmcp.laws

import cats.effect.{IO, Resource}
import org.scalacheck.Prop
import org.scalacheck.commands.Commands

import scala.concurrent.duration.FiniteDuration

/** A stateful SUT paired with its own deterministic [[TestRuntime]] and `Resource` finalizer. */
final case class EffectSut[A](value: A, runtime: TestRuntime, release: IO[Unit]):
  def run[B](io: IO[B], tickAllTimers: Boolean = false): B = runtime.run(io, tickAllTimers)
  def advance(delta: FiniteDuration): Unit                 = runtime.advance(delta)
  def nowMs: Long                                          = runtime.nowMs
  def nowSec: Long                                         = runtime.nowSec
  def close(): Unit                                        = runtime.run(release)

object EffectSut:
  def fromIO[A](alloc: IO[A], seed: Long = 0L): EffectSut[A] =
    val rt = TestRuntime(seed)
    EffectSut(rt.run(alloc), rt, IO.unit)

  def fromResource[A](res: Resource[IO, A], seed: Long = 0L): EffectSut[A] =
    val rt             = TestRuntime(seed)
    val (a, finalizer) = rt.acquire(res)
    EffectSut(a, rt, finalizer)

/** Helpers for running `org.scalacheck.commands.Commands` cleanly inside [[LawSuite]] across JVM, Native, and JS. */
object EffectCommands:

  /** Wraps a `Commands` state machine as a single-threaded deterministic [[Law]] (threadCount = 1).
    *
    * Concurrency is driven deterministically inside commands via `TestRuntime` (`parTupled` on `TestContext`)
    * rather than OS threads, keeping results reproducible across JVM, Scala Native, and Scala.js.
    */
  def law(
      name: String,
      cmds: Commands,
      coverage: List[Coverage] = Nil,
      scale: Double = 0.5
  ): Law =
    Law(
      name = name,
      prop = cmds.property(threadCount = 1),
      coverage = coverage,
      scale = scale
    )

  /** Wraps a `Commands` state machine as a single-law [[Laws]] group. */
  def laws(
      name: String,
      cmds: Commands,
      coverage: List[Coverage] = Nil,
      scale: Double = 0.5
  ): Laws =
    Laws.of(name)(law("state-machine", cmds, coverage, scale))

  /** Tags a `Commands.Command.postCondition` so [[LawSuite]] can enforce that every command variant actually ran. */
  def tagCommand(commandName: String)(prop: Prop): Prop =
    Laws.tag(commandName)(prop)
