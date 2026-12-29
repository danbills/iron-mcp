package ironmcp
package laws

import cats.effect.{Deferred, Fiber, IO, Ref}
import cats.syntax.all.*
import fs2.concurrent.Channel
import io.circe.Json
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.numeric.Positive
import ironmcp.protocol.*
import ironmcp.server.{NotificationSink, ServerHandler}
import ironmcp.transport.{Stdio, Wire}
import org.scalacheck.{Gen, Prop}
import org.scalacheck.commands.Commands

import scala.util.Try

/** Deterministic model-based stateful test of `Stdio.pipe` using `EffectCommands` + `TestRuntime`:
  * verifies concurrency limits (`-32025`), duplicate in-flight ID rejection (`-32600` with `id: null`),
  * oversized line rejection (`-32600`), `notifications/cancelled` fiber cancellation & slot release,
  * and clean shutdown draining remaining in-flight requests.
  */
class StdioCommandsSuite extends LawSuite:

  import StdioCommandsSuite.StdioSpec

  checkLaws(
    EffectCommands.laws(
      name = "Stdio.pipe",
      cmds = new StdioSpec(brokenOverLimit = false),
      coverage = List(
        Coverage.hit("send-slow", 5),
        Coverage.hit("send-duplicate", 3),
        Coverage.hit("send-over-limit", 3),
        Coverage.hit("send-oversized", 3),
        Coverage.hit("complete-slow", 3),
        Coverage.hit("cancel-in-flight", 3),
        Coverage.hit("clean-shutdown", 2)
      ),
      scale = 0.5
    )
  )

  assertLawRejects(
    "mutant: broken Stdio handler failing to return ResourceExhausted (-32025) over limit is caught",
    new StdioSpec(brokenOverLimit = true).property(threadCount = 1),
    minTests = 50
  )

object StdioCommandsSuite:

  final case class Model(
      maxConcurrent: Int,
      maxLineBytes: Int,
      inFlight: Set[RequestId],
      nextIdNum: Long,
      closed: Boolean
  )

  final class PipeHarness(
      val in: Channel[IO, String],
      val outBuf: Ref[IO, Vector[JsonRpcMessage]],
      val gates: Ref[IO, Map[RequestId, Deferred[IO, Unit]]],
      val canceled: Ref[IO, Set[RequestId]],
      val pipeFiber: Fiber[IO, Throwable, Unit]
  ):
    def drainReplies: IO[Vector[JsonRpcMessage]] =
      outBuf.getAndSet(Vector.empty)

  final class StdioSpec(brokenOverLimit: Boolean) extends Commands:
    override type State = Model
    override type Sut   = EffectSut[PipeHarness]

    private val MaxLineBytes: Int :| Positive = 256

    override def canCreateNewSut(
        newState: State,
        initSuts: Iterable[State],
        runningSuts: Iterable[Sut]
    ): Boolean = true

    override def initialPreCondition(state: State): Boolean =
      state.inFlight.isEmpty && !state.closed && state.maxConcurrent >= 1

    override def newSut(state: State): Sut =
      val rt = TestRuntime(seed = 42L)
      val alloc: IO[PipeHarness] = for
        in       <- Channel.unbounded[IO, String]
        outBuf   <- Ref.of[IO, Vector[JsonRpcMessage]](Vector.empty)
        gates    <- Ref.of[IO, Map[RequestId, Deferred[IO, Unit]]](Map.empty)
        canceled <- Ref.of[IO, Set[RequestId]](Set.empty)
        handler = new ServerHandler[IO]:
          def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = message match
            case JsonRpcMessage.Request(id, _, _) =>
              for
                gate <- Deferred[IO, Unit]
                _    <- gates.update(_.updated(id, gate))
                _    <- gate.get
                          .onCancel(canceled.update(_ + id))
                          .guarantee(gates.update(_ - id))
              yield Some(JsonRpcMessage.Success(id, Json.fromString("done")))
            case _ => IO.pure(None)
          def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
            handle(message)
          override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
            handle(message)
        limits = Stdio.Limits(
          maxLineBytes = MaxLineBytes,
          maxConcurrentRequests = (if brokenOverLimit then 100 else state.maxConcurrent).refineUnsafe[Positive],
          maxQueuedMessages = 64
        )
        fiber <- in.stream
                   .through(Stdio.pipe[IO](handler, limits))
                   .evalMap { line =>
                     Wire.decode(line) match
                       case Right(msg) => outBuf.update(_ :+ msg)
                       case Left(err)  => IO.raiseError(IllegalStateException(s"Stdio emitted undecodable line: $line ($err)"))
                   }
                   .compile
                   .drain
                   .start
      yield new PipeHarness(in, outBuf, gates, canceled, fiber)

      val harness = rt.run(alloc)
      EffectSut(harness, rt, harness.pipeFiber.cancel *> harness.in.close.void)

    override def destroySut(sut: Sut): Unit =
      sut.close()

    override def genInitialState: Gen[State] =
      Gen.choose(1, 3).map(maxC => Model(maxConcurrent = maxC, maxLineBytes = MaxLineBytes, inFlight = Set.empty, nextIdNum = 1L, closed = false))

    private def nextId(s: State): RequestId =
      if s.nextIdNum % 2 == 0 then RequestId.Text(s"req-${s.nextIdNum}".refineUnsafe)
      else RequestId.Num(s.nextIdNum)

    override def genCommand(state: State): Gen[Command] =
      if state.closed then Gen.const(NoOpAfterClose)
      else
        val canAdmit     = state.inFlight.size < state.maxConcurrent
        val atLimit      = state.inFlight.size >= state.maxConcurrent
        val hasInFlight  = state.inFlight.nonEmpty
        val id           = nextId(state)

        val candidates: List[(Int, Gen[Command])] =
          (if canAdmit then List(4 -> Gen.const(SendSlow(id))) else Nil) ++
          (if atLimit then List(4 -> Gen.const(SendOverLimit(id))) else Nil) ++
          (if hasInFlight then
            val pick = Gen.oneOf(state.inFlight.toSeq)
            List(
              3 -> pick.map(SendDuplicate.apply),
              3 -> pick.map(CompleteSlow.apply),
              3 -> pick.map(CancelInFlight.apply)
            )
          else Nil) ++
          List(
            2 -> Gen.const(SendOversized),
            1 -> Gen.const(CleanShutdown)
          )

        Gen.frequency(candidates*)

    // --- Commands ---

    final case class SendSlow(id: RequestId) extends Command:
      override type Result = (Vector[JsonRpcMessage], Boolean)
      override def preCondition(s: State): Boolean = !s.closed && !s.inFlight.contains(id) && s.inFlight.size < s.maxConcurrent
      override def nextState(s: State): State      = s.copy(inFlight = s.inFlight + id, nextIdNum = s.nextIdNum + 1)
      override def run(sut: Sut): Result =
        val reqLine = Wire.encode(JsonRpcMessage.Request(id, "test/slow", None))
        sut.run(sut.value.in.send(reqLine).void)
        sut.runtime.tick()
        val replies = sut.run(sut.value.drainReplies)
        val gated   = sut.run(sut.value.gates.get.map(_.contains(id)))
        (replies, gated)
      override def postCondition(s: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("send-slow") {
          result.fold(
            e => Prop.falsified :| s"SendSlow failed: $e",
            { case (replies, gated) =>
              (Prop(replies.isEmpty) :| s"admitted slow request produced immediate reply: $replies") &&
              (Prop(gated) :| s"admitted slow request $id did not start handler")
            }
          )
        }

    final case class SendDuplicate(id: RequestId) extends Command:
      override type Result = Vector[JsonRpcMessage]
      override def preCondition(s: State): Boolean = !s.closed && s.inFlight.contains(id)
      override def nextState(s: State): State      = s
      override def run(sut: Sut): Result =
        val reqLine = Wire.encode(JsonRpcMessage.Request(id, "test/slow", None))
        sut.run(sut.value.in.send(reqLine).void)
        sut.runtime.tick()
        sut.run(sut.value.drainReplies)
      override def postCondition(s: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("send-duplicate") {
          result.fold(
            e => Prop.falsified :| s"SendDuplicate failed: $e",
            replies =>
              Prop(replies match
                case Vector(JsonRpcMessage.Failure(None, err)) => err.code == ErrorCode.InvalidRequest
                case _                                         => false
              ) :| s"expected Failure(None, InvalidRequest), got $replies"
          )
        }

    final case class SendOverLimit(id: RequestId) extends Command:
      override type Result = Vector[JsonRpcMessage]
      override def preCondition(s: State): Boolean = !s.closed && !s.inFlight.contains(id) && s.inFlight.size >= s.maxConcurrent
      override def nextState(s: State): State      = s.copy(nextIdNum = s.nextIdNum + 1)
      override def run(sut: Sut): Result =
        val reqLine = Wire.encode(JsonRpcMessage.Request(id, "test/slow", None))
        sut.run(sut.value.in.send(reqLine).void)
        sut.runtime.tick()
        sut.run(sut.value.drainReplies)
      override def postCondition(s: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("send-over-limit") {
          result.fold(
            e => Prop.falsified :| s"SendOverLimit failed: $e",
            replies =>
              Prop(replies match
                case Vector(JsonRpcMessage.Failure(Some(rid), err)) => rid == id && err.code == ErrorCode.ResourceExhausted
                case _                                              => false
              ) :| s"expected Failure(Some($id), ResourceExhausted), got $replies"
          )
        }

    case object SendOversized extends Command:
      override type Result = Vector[JsonRpcMessage]
      override def preCondition(s: State): Boolean = !s.closed
      override def nextState(s: State): State      = s
      override def run(sut: Sut): Result =
        val bigLine = "x" * (MaxLineBytes + 10)
        sut.run(sut.value.in.send(bigLine).void)
        sut.runtime.tick()
        sut.run(sut.value.drainReplies)
      override def postCondition(s: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("send-oversized") {
          result.fold(
            e => Prop.falsified :| s"SendOversized failed: $e",
            replies =>
              Prop(replies match
                case Vector(JsonRpcMessage.Failure(None, err)) => err.code == ErrorCode.InvalidRequest
                case _                                         => false
              ) :| s"expected Failure(None, InvalidRequest) for oversized line, got $replies"
          )
        }

    final case class CompleteSlow(id: RequestId) extends Command:
      override type Result = Vector[JsonRpcMessage]
      override def preCondition(s: State): Boolean = !s.closed && s.inFlight.contains(id)
      override def nextState(s: State): State      = s.copy(inFlight = s.inFlight - id)
      override def run(sut: Sut): Result =
        sut.run(sut.value.gates.get.flatMap(_.get(id).traverse_(_.complete(()).void)))
        sut.runtime.tick()
        sut.run(sut.value.drainReplies)
      override def postCondition(s: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("complete-slow") {
          result.fold(
            e => Prop.falsified :| s"CompleteSlow failed: $e",
            replies =>
              Prop(replies == Vector(JsonRpcMessage.Success(id, Json.fromString("done")))) :|
                s"expected Success($id, done), got $replies"
          )
        }

    final case class CancelInFlight(id: RequestId) extends Command:
      override type Result = (Vector[JsonRpcMessage], Boolean)
      override def preCondition(s: State): Boolean = !s.closed && s.inFlight.contains(id)
      override def nextState(s: State): State      = s.copy(inFlight = s.inFlight - id)
      override def run(sut: Sut): Result =
        val cancelLine = Wire.encode(
          JsonRpcMessage.Notification(Method.Cancelled.wire.refineUnsafe, Some(CancelledParams(id).asJson))
        )
        sut.run(sut.value.in.send(cancelLine).void)
        sut.runtime.tick()
        val replies   = sut.run(sut.value.drainReplies)
        val wasCancel = sut.run(sut.value.canceled.get.map(_.contains(id)))
        (replies, wasCancel)
      override def postCondition(s: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("cancel-in-flight") {
          result.fold(
            e => Prop.falsified :| s"CancelInFlight failed: $e",
            { case (replies, wasCancel) =>
              (Prop(replies.isEmpty) :| s"cancelled request emitted reply: $replies") &&
              (Prop(wasCancel) :| s"cancelled request $id fiber was not canceled")
            }
          )
        }

    case object CleanShutdown extends Command:
      override type Result = (Vector[JsonRpcMessage], Boolean)
      override def preCondition(s: State): Boolean = !s.closed
      override def nextState(s: State): State      = s.copy(inFlight = Set.empty, closed = true)
      override def run(sut: Sut): Result =
        // Close input stream, release all remaining in-flight gates so graceful drain finishes, and join pipe fiber.
        sut.run(sut.value.in.close.void)
        sut.runtime.tick()
        sut.run(sut.value.gates.get.flatMap(_.values.toList.traverse_(_.complete(()).void)))
        sut.runtime.tick()
        val outcome = sut.run(sut.value.pipeFiber.join)
        val replies = sut.run(sut.value.drainReplies)
        (replies, outcome.isSuccess)
      override def postCondition(s: State, result: Try[Result]): Prop =
        EffectCommands.tagCommand("clean-shutdown") {
          result.fold(
            e => Prop.falsified :| s"CleanShutdown failed: $e",
            { case (replies, succeeded) =>
              val expected = s.inFlight.map(id => JsonRpcMessage.Success(id, Json.fromString("done")))
              (Prop(succeeded) :| "pipe fiber did not succeed on clean shutdown") &&
              (Prop(replies.toSet == expected && replies.size == expected.size) :|
                s"shutdown replies mismatch: got $replies expected $expected")
            }
          )
        }

    case object NoOpAfterClose extends UnitCommand:
      override def preCondition(s: State): Boolean = s.closed
      override def nextState(s: State): State      = s
      override def run(sut: Sut): Unit             = ()
      override def postCondition(s: State, success: Boolean): Prop = Prop(success)
