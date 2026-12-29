package ironmcp.laws

import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.commands.Commands

import scala.concurrent.duration.*
import scala.util.Try

/** Self-tests verifying [[TestRuntime]] and [[EffectCommands]] on JVM and Scala Native. */
class EffectHarnessSuite extends LawSuite:

  test("TestRuntime executes virtual time, Resource finalization, and deterministic parTupled"):
    val rt = TestRuntime(42L)
    val elapsed = rt.run(
      for
        t0 <- IO.realTime
        _  <- IO.sleep(10.minutes)
        t1 <- IO.realTime
      yield t1 - t0,
      tickAllTimers = true
    )
    assertEquals(elapsed, 10.minutes)

    var released = false
    val (v, rel) = rt.acquire(Resource.make(IO.pure("ok"))(_ => IO { released = true }))
    assertEquals(v, "ok")
    assert(!released)
    rt.run(rel)
    assert(released)

    val pair = rt.run((IO.sleep(5.seconds).as(1), IO.sleep(2.seconds).as(2)).parTupled, tickAllTimers = true)
    assertEquals(pair, (1, 2))

  test("TestRuntime fails cleanly on deadlocked IO instead of hanging"):
    val rt = TestRuntime(7L)
    val err = intercept[IllegalStateException](rt.run(IO.never[Unit]))
    assert(err.getMessage.contains("did not complete"), err.getMessage)

  private object TimedCounterCommands extends Commands:
    type State = (Int, Long) // (count, nowMs)
    type Sut   = EffectSut[Ref[IO, Int]]

    def canCreateNewSut(newState: State, initSuts: Iterable[State], runningSuts: Iterable[Sut]): Boolean = true
    def initialPreCondition(state: State): Boolean                                                      = state == (0, 0L)
    def genInitialState: Gen[State]                                                                     = Gen.const((0, 0L))
    def newSut(state: State): Sut                                                                       = EffectSut.fromIO(Ref.of[IO, Int](state._1), seed = 1L)
    def destroySut(sut: Sut): Unit                                                                      = sut.close()

    def genCommand(state: State): Gen[Command] =
      Gen.frequency(
        3 -> Gen.choose(1, 5).map(Inc.apply),
        2 -> Gen.choose(10L, 5000L).map(Tick.apply),
        2 -> Gen.const(Read)
      )

    final case class Inc(delta: Int) extends Command:
      type Result = Int
      def preCondition(state: State): Boolean = true
      def nextState(state: State): State      = (state._1 + delta, state._2)
      def run(sut: Sut): Int                  = sut.run(sut.value.updateAndGet(_ + delta))
      def postCondition(state: State, result: Try[Int]): Prop =
        EffectCommands.tagCommand("inc")(Prop(result.toOption.contains(state._1 + delta)))

    final case class Tick(ms: Long) extends Command:
      type Result = Long
      def preCondition(state: State): Boolean = true
      def nextState(state: State): State      = (state._1, state._2 + ms)
      def run(sut: Sut): Long =
        sut.advance(ms.millis)
        sut.nowMs
      def postCondition(state: State, result: Try[Long]): Prop =
        EffectCommands.tagCommand("tick")(Prop(result.toOption.contains(state._2 + ms)))

    case object Read extends Command:
      type Result = (Int, Long)
      def preCondition(state: State): Boolean = true
      def nextState(state: State): State      = state
      def run(sut: Sut): (Int, Long)          = sut.run((sut.value.get, IO.realTime.map(_.toMillis)).tupled)
      def postCondition(state: State, result: Try[(Int, Long)]): Prop =
        EffectCommands.tagCommand("read")(Prop(result.toOption.contains(state)))

  checkLaws(
    EffectCommands.laws(
      "TimedCounter",
      TimedCounterCommands,
      coverage = List(Coverage.hit("inc"), Coverage.hit("tick"), Coverage.hit("read")),
      scale = 0.5
    )
  )
