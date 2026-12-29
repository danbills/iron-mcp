package ironmcp.apps.view

import cats.effect.{IO, Ref}
import ironmcp.laws.{Coverage, EffectSut, LawSuite, StateMachine, TestRuntime}
import org.scalacheck.{Gen, Prop}

import scala.concurrent.duration.*
import scala.util.Try

/** Verifies [[TestRuntime]] and [[StateMachine]] run deterministically on Scala.js (Node). */
class EffectHarnessSuite extends LawSuite:

  test("TestRuntime advances virtual time synchronously on Scala.js"):
    val elapsed = TestRuntime.run(
      for
        t0 <- IO.realTime
        _  <- IO.sleep(30.seconds)
        t1 <- IO.realTime
      yield t1 - t0
    )
    assertEquals(elapsed, 30.seconds)

  private enum Cmd:
    case Step
    case Reset

  private object JsStateMachine extends StateMachine[Int, EffectSut[Ref[IO, Int]], Cmd]:
    def genInitialState: Gen[Int]                      = Gen.const(0)
    def newSut(state: Int): EffectSut[Ref[IO, Int]]    = EffectSut.fromIO(Ref.of[IO, Int](state))
    def destroySut(sut: EffectSut[Ref[IO, Int]]): Unit = sut.close()
    def genCommand(state: Int): Gen[Cmd]               = Gen.oneOf(Cmd.Step, Cmd.Reset)
    def preCondition(state: Int, cmd: Cmd): Boolean    = true

    def nextState(state: Int, cmd: Cmd): Int = cmd match
      case Cmd.Step  => state + 1
      case Cmd.Reset => 0

    def run(sut: EffectSut[Ref[IO, Int]], cmd: Cmd): Any = cmd match
      case Cmd.Step  => sut.run(sut.value.updateAndGet(_ + 1))
      case Cmd.Reset => sut.run(sut.value.set(0) *> sut.value.get)

    def postCondition(state: Int, cmd: Cmd, result: Try[Any]): Prop =
      Prop(result.toOption.contains(nextState(state, cmd)))

  checkLaws(
    JsStateMachine.laws(
      "JsState",
      coverage = List(Coverage.hit("Step"), Coverage.hit("Reset")),
      scale = 0.4
    )
  )
