package ironmcp
package tasks

import io.circe.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.{
  CacheTtlMs,
  CallToolResult,
  Iso8601Timestamp,
  JsonRpcError,
  MetaKey,
  NonEmptyString,
  PositiveLong,
  ResultMeta,
  ResultType,
  WireCodec
}
import scala.deriving.Mirror

/** The Tasks Extension (SEP-2663, Handbook §7.3).
  *
  * Enables long-running asynchronous operations with server-directed task handles,
  * polling via `tasks/get`, cooperative cancellation via `tasks/cancel`, and
  * mid-flight input via `tasks/update`.
  */
object TaskModels:

  private def requireComplete[A](dec: Decoder[A])(resultTypeOf: A => ResultType): Decoder[A] =
    dec.emap { a =>
      resultTypeOf(a) match
        case ResultType.Complete => Right(a)
        case other               => Left(s"expected resultType 'complete', got '$other'")
    }

  /** Wire codec for `Task`-shaped results (`CreateTaskResult`, `GetTaskResult`):
    * omits `None` optional fields via [[WireCodec]] while always emitting explicit
    * `"ttlMs": null` when unlimited (`ttlMs = None`) per ext-tasks `2026-07-28`.
    */
  private inline def taskWireCodec[A <: Product](using Mirror.ProductOf[A]): WireCodec[A] =
    val enc = WireCodec.encoder[A].mapJsonObject { obj =>
      if obj.contains("ttlMs") then obj else obj.add("ttlMs", Json.Null)
    }
    WireCodec.from(WireCodec.decoder[A], enc)

  private inline def completeWireCodec[A <: Product](resultTypeOf: A => ResultType)(using
      Mirror.ProductOf[A]
  ): WireCodec[A] =
    WireCodec.from(requireComplete(WireCodec.decoder[A])(resultTypeOf), WireCodec.encoder[A])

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
      createdAt: Iso8601Timestamp,
      lastUpdatedAt: Iso8601Timestamp,
      ttlMs: Option[CacheTtlMs] = None,
      pollIntervalMs: Option[PositiveLong] = None,
      statusMessage: Option[NonEmptyString] = None,
      _meta: Option[ResultMeta] = None
  )

  object CreateTaskResult:
    given Codec.AsObject[CreateTaskResult] = taskWireCodec[CreateTaskResult]

  final case class GetTaskParams(taskId: NonEmptyString) derives WireCodec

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
      createdAt: Iso8601Timestamp,
      lastUpdatedAt: Iso8601Timestamp,
      ttlMs: Option[CacheTtlMs] = None,
      pollIntervalMs: Option[PositiveLong] = None,
      result: Option[CallToolResult] = None,
      error: Option[JsonRpcError] = None,
      inputRequests: Option[Map[String, Json]] = None,
      statusMessage: Option[NonEmptyString] = None,
      resultType: ResultType = ResultType.Complete,
      _meta: Option[ResultMeta] = None
  )

  object GetTaskResult:
    private val baseCodec: WireCodec[GetTaskResult] = taskWireCodec[GetTaskResult]
    given Codec.AsObject[GetTaskResult] =
      WireCodec.from(requireComplete(baseCodec)(_.resultType), baseCodec)

  final case class CancelTaskParams(taskId: NonEmptyString) derives WireCodec

  /** Empty acknowledgement returned by `tasks/cancel`. */
  final case class CancelTaskResult(
      resultType: ResultType = ResultType.Complete,
      _meta: Option[ResultMeta] = None
  )

  object CancelTaskResult:
    given Codec.AsObject[CancelTaskResult] = completeWireCodec[CancelTaskResult](_.resultType)

  final case class UpdateTaskParams(
      taskId: NonEmptyString,
      inputResponses: Map[String, Json] = Map.empty
  ) derives WireCodec

  /** Empty acknowledgement returned by `tasks/update`. */
  final case class UpdateTaskResult(
      resultType: ResultType = ResultType.Complete,
      _meta: Option[ResultMeta] = None
  )

  object UpdateTaskResult:
    given Codec.AsObject[UpdateTaskResult] = completeWireCodec[UpdateTaskResult](_.resultType)

  /** Result returned by polymorphic tool invocations under the Tasks extension. */
  type ToolCallOrTask = CallToolResult | CreateTaskResult
