package ironmcp
package tasks

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEncoder}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.{CacheTtlMs, CallToolResult, Iso8601Timestamp, JsonRpcError, MetaKey, NonEmptyString, PositiveLong}
import scala.deriving.Mirror

/** The Tasks Extension (SEP-2663, Handbook §7.3).
  *
  * Enables long-running asynchronous operations with server-directed task handles,
  * polling via `tasks/get`, cooperative cancellation via `tasks/cancel`, and
  * mid-flight input via `tasks/update`.
  */
object TaskModels:

  private[tasks] val codecConfig: Configuration = Configuration.default.withDefaults

  private[tasks] inline def wireCodec[A](using Mirror.ProductOf[A]): Codec.AsObject[A] =
    Codec.AsObject.from(
      ConfiguredDecoder.derived[A](using codecConfig),
      ConfiguredEncoder.derived[A](using codecConfig).mapJsonObject(_.filter(!_._2.isNull))
    )

  /** The Tasks capability extension identifier. */
  val CapabilityName: MetaKey = "io.modelcontextprotocol/tasks"

  /** Wire discriminant for `CreateTaskResult`: always `"task"`. */
  type TaskResultTypeC = StrictEqual["task"]
  type TaskResultType  = String :| TaskResultTypeC

  /** Task status lifecycle states. */
  enum TaskStatus(val wire: String):
    case Working       extends TaskStatus("working")
    case InputRequired extends TaskStatus("input_required")
    case Completed     extends TaskStatus("completed")
    case Failed        extends TaskStatus("failed")
    case Cancelled     extends TaskStatus("cancelled")

    def isTerminal: Boolean = this match
      case Completed | Failed | Cancelled => true
      case Working | InputRequired       => false

  object TaskStatus:
    given Codec[TaskStatus] = Codec.from(
      Decoder.decodeString.emap {
        case "working"        => Right(Working)
        case "input_required" => Right(InputRequired)
        case "completed"      => Right(Completed)
        case "failed"         => Right(Failed)
        case "cancelled"      => Right(Cancelled)
        case other            => Left(s"Unknown TaskStatus: '$other'")
      },
      Encoder.encodeString.contramap(_.wire)
    )

  /** Returned by `tools/call` when an operation is executed as an asynchronous task. */
  final case class CreateTaskResult(
      resultType: TaskResultType = "task",
      taskId: NonEmptyString,
      status: TaskStatus = TaskStatus.Working,
      pollIntervalMs: Option[PositiveLong] = None,
      ttlMs: Option[CacheTtlMs] = None,
      createdAt: Option[Iso8601Timestamp] = None,
      lastUpdatedAt: Option[Iso8601Timestamp] = None
  )

  object CreateTaskResult:
    given Codec.AsObject[CreateTaskResult] = wireCodec[CreateTaskResult]

  final case class GetTaskParams(taskId: NonEmptyString)

  object GetTaskParams:
    given Codec.AsObject[GetTaskParams] = wireCodec[GetTaskParams]

  /** Snapshot returned by `tasks/get`.
    *
    * When status is `Completed`, the final `CallToolResult` is inlined in `result`
    * (there is no separate `tasks/result` endpoint). When it is `InputRequired`,
    * `inputRequests` holds what the task is waiting on, keyed as the answers go
    * back in `tasks/update`'s `inputResponses`; each is an `InputRequest`
    * (`elicitation/create`, `sampling/createMessage`, `roots/list`), as in an
    * `input_required` tool result. `statusMessage` is the task's own word on
    * where it is.
    */
  final case class GetTaskResult(
      taskId: NonEmptyString,
      status: TaskStatus,
      pollIntervalMs: Option[PositiveLong] = None,
      ttlMs: Option[CacheTtlMs] = None,
      createdAt: Option[Iso8601Timestamp] = None,
      lastUpdatedAt: Option[Iso8601Timestamp] = None,
      result: Option[CallToolResult] = None,
      error: Option[JsonRpcError] = None,
      inputRequests: Option[Map[String, Json]] = None,
      statusMessage: Option[NonEmptyString] = None
  )

  object GetTaskResult:
    given Codec.AsObject[GetTaskResult] = wireCodec[GetTaskResult]

  final case class CancelTaskParams(taskId: NonEmptyString)

  object CancelTaskParams:
    given Codec.AsObject[CancelTaskParams] = wireCodec[CancelTaskParams]

  final case class CancelTaskResult(
      taskId: NonEmptyString,
      status: TaskStatus = TaskStatus.Cancelled
  )

  object CancelTaskResult:
    given Codec.AsObject[CancelTaskResult] = wireCodec[CancelTaskResult]

  final case class UpdateTaskParams(
      taskId: NonEmptyString,
      inputResponses: Map[String, Json] = Map.empty
  )

  object UpdateTaskParams:
    given Codec.AsObject[UpdateTaskParams] = wireCodec[UpdateTaskParams]

  final case class UpdateTaskResult(
      taskId: NonEmptyString,
      status: TaskStatus
  )

  object UpdateTaskResult:
    given Codec.AsObject[UpdateTaskResult] = wireCodec[UpdateTaskResult]

  /** Result returned by polymorphic tool invocations under the Tasks extension. */
  type ToolCallOrTask = CallToolResult | CreateTaskResult
