package ironmcp.laws

import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

import scala.util.Try

/** Cross-platform stateful property runner (JVM, Scala Native, and Scala.js).
  *
  * Unlike `org.scalacheck.commands.Commands` (whose `runParCmds` prevents Scala.js linking due to `Await.result`
  * and `ExecutionContext.fromExecutor`), `StateMachine` executes purely sequentially with zero thread-pool
  * references, shrinks failing command sequences while preserving preconditions, prints the exact step trace on
  * failure, and tags every executed command via `Prop.classify` for [[Coverage]] anti-vacuity checks.
  */
trait StateMachine[State, Sut, Cmd]:

  def genInitialState: Gen[State]
  def newSut(state: State): Sut
  def destroySut(sut: Sut): Unit
  def genCommand(state: State): Gen[Cmd]
  def preCondition(state: State, cmd: Cmd): Boolean
  def nextState(state: State, cmd: Cmd): State
  def run(sut: Sut, cmd: Cmd): Any
  def postCondition(state: State, cmd: Cmd, result: Try[Any]): Prop
  def commandLabel(cmd: Cmd): String = cmd match
    case p: Product => p.productPrefix
    case other      => other.getClass.getSimpleName.stripSuffix("$")
  def maxCommands: Int               = 25

  private final case class Trace(initial: State, commands: List[Cmd])

  private def genTrace: Gen[Trace] =
    for
      init <- genInitialState
      len  <- Gen.choose(1, maxCommands)
      cmds <- genSteps(init, len, Nil)
    yield Trace(init, cmds)

  private def genSteps(state: State, remaining: Int, acc: List[Cmd]): Gen[List[Cmd]] =
    if remaining <= 0 then Gen.const(acc.reverse)
    else
      genCommand(state).flatMap { cmd =>
        if preCondition(state, cmd) then genSteps(nextState(state, cmd), remaining - 1, cmd :: acc)
        else genSteps(state, remaining - 1, acc)
      }

  private def validTrace(initial: State, cmds: List[Cmd]): Boolean =
    cmds.foldLeft(Option(initial)) { (stOpt, cmd) =>
      stOpt.flatMap(st => if preCondition(st, cmd) then Some(nextState(st, cmd)) else None)
    }.isDefined

  private given shrinkTrace: Shrink[Trace] = Shrink.withLazyList[Trace] { trace =>
    val cmds = trace.commands
    if cmds.size <= 1 then LazyList.empty
    else
      val prefixes = (1 until cmds.size).to(LazyList).map(k => Trace(trace.initial, cmds.take(k)))
      val drops = cmds.indices.to(LazyList).flatMap { i =>
        val candidate = cmds.patch(i, Nil, 1)
        if candidate.nonEmpty && validTrace(trace.initial, candidate) then Some(Trace(trace.initial, candidate))
        else None
      }
      prefixes #::: drops
  }

  /** Builds a ScalaCheck `Prop` that generates valid command traces, runs them against a fresh SUT, and checks all postconditions. */
  def property: Prop =
    forAll(genTrace) { trace =>
      val sut = newSut(trace.initial)
      try
        val (_, prop, _) = trace.commands.zipWithIndex.foldLeft((trace.initial, Prop.passed, List.empty[String])) {
          case ((state, accProp, history), (cmd, idx)) =>
            val label   = commandLabel(cmd)
            val outcome = Try(run(sut, cmd))
            val entry   = s"  [$idx] $cmd -> ${outcome.fold(e => s"THREW ${e.getClass.getSimpleName}: ${e.getMessage}", _.toString)}"
            val nextH   = history :+ entry
            val stepProp =
              Laws.tag(label)(
                postCondition(state, cmd, outcome) :| s"Failed at step $idx ($cmd)\nTrace:\n${nextH.mkString("\n")}"
              )
            (nextState(state, cmd), accProp && stepProp, nextH)
        }
        prop
      finally destroySut(sut)
    }

  def law(name: String, coverage: List[Coverage] = Nil, scale: Double = 0.5): Law =
    Law(name = name, prop = property, coverage = coverage, scale = scale)

  def laws(name: String, coverage: List[Coverage] = Nil, scale: Double = 0.5): Laws =
    Laws.of(name)(law("state-machine", coverage, scale))
