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
  NotificationMeta,
  PositiveLong,
  ResultMeta,
  ResultType,
  WireCodec
}
import scala.compiletime.constValueTuple
import scala.deriving.Mirror

/** JSON-RPC method names reserved by `io.modelcontextprotocol/tasks` (`ext-tasks` `2026-07-28`). */
object TaskMethod:
  val Get: NonEmptyString          = "tasks/get"
  val Cancel: NonEmptyString       = "tasks/cancel"
  val Update: NonEmptyString       = "tasks/update"
  val Notification: NonEmptyString = "notifications/tasks"

/** The Tasks Extension (SEP-2663, Handbook §7.3).
  *
  * Enables long-running asynchronous operations with server-directed task handles,
  * polling via `tasks/get`, cooperative cancellation via `tasks/cancel`,
  * mid-flight input via `tasks/update`, and live status notifications via
  * `notifications/tasks` over `subscriptions/listen`.
  */
object TaskModels:

  private def requireComplete[A](dec: Decoder[A])(resultTypeOf: A => ResultType): Decoder[A] =
    dec.emap { a =>
      resultTypeOf(a) match
        case ResultType.Complete => Right(a)
        case other               => Left(s"expected resultType 'complete', got '$other'")
    }

  /** Wire codec for open `Task`-shaped models (`CreateTaskResult`, `GetTaskResult`,
    * `TaskStatusNotificationParams`):
    *   - omits `None` optional fields via [[WireCodec]]
    *   - always emits explicit `"ttlMs": null` when unlimited (`ttlMs = None`) per ext-tasks `2026-07-28`
    *   - preserves unknown top-level extension fields across decode/encode round-trips (ext-tasks PR #32)
    */
  private inline def openTaskWireCodec[A <: Product](
      extensionsOf: A => Map[String, Json],
      withExtensions: (A, Map[String, Json]) => A
  )(using mirror: Mirror.ProductOf[A]): WireCodec[A] =
    val baseDec   = WireCodec.decoder[A]
    val baseEnc   = WireCodec.encoder[A]
    val knownKeys = constValueTuple[mirror.MirroredElemLabels].productIterator.map(_.toString).toSet - "extensions"

    val dec: Decoder[A] = Decoder.instance { c =>
      c.value.asObject match
        case None => Left(DecodingFailure("Expected JSON object", c.history))
        case Some(obj) =>
          val extras = obj.toMap -- knownKeys
          val parsed =
            if obj.contains("extensions") then baseDec.decodeJson(Json.fromJsonObject(obj.remove("extensions")))
            else baseDec(c)
          parsed.map(withExtensions(_, extras))
    }

    val enc: Encoder.AsObject[A] = Encoder.AsObject.instance { a =>
      val known0 = baseEnc.encodeObject(a).remove("extensions")
      val known  = if known0.contains("ttlMs") then known0 else known0.add("ttlMs", Json.Null)
      val ext    = extensionsOf(a) -- knownKeys
      if ext.isEmpty then known
      else
        val base = JsonObject.fromMap(ext)
        known.toIterable.foldLeft(base) { case (acc, (k, v)) => acc.add(k, v) }
    }

    WireCodec.from(dec, enc)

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
      _meta: Option[ResultMeta] = None,
      extensions: Map[String, Json] = Map.empty
  )

  object CreateTaskResult:
    given Codec.AsObject[CreateTaskResult] =
      openTaskWireCodec[CreateTaskResult](_.extensions, (a, ext) => a.copy(extensions = ext))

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
      _meta: Option[ResultMeta] = None,
      extensions: Map[String, Json] = Map.empty
  )

  object GetTaskResult:
    private val baseCodec: WireCodec[GetTaskResult] =
      openTaskWireCodec[GetTaskResult](_.extensions, (a, ext) => a.copy(extensions = ext))
    given Codec.AsObject[GetTaskResult] =
      WireCodec.from(requireComplete(baseCodec)(_.resultType), baseCodec)

  /** Parameters for a `notifications/tasks` notification (`ext-tasks` `2026-07-28`).
    *
    * Carries a complete `DetailedTask` snapshot (matching `GetTaskResult`, without
    * `resultType`), optional `_meta` (carrying `io.modelcontextprotocol/subscriptionId`
    * when emitted on a `subscriptions/listen` stream), and any unknown top-level
    * extension fields preserved in `extensions`.
    */
  final case class TaskStatusNotificationParams(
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
      _meta: Option[NotificationMeta] = None,
      extensions: Map[String, Json] = Map.empty
  )

  object TaskStatusNotificationParams:
    def fromGetTaskResult(
        snapshot: GetTaskResult,
        meta: Option[NotificationMeta] = None
    ): TaskStatusNotificationParams =
      TaskStatusNotificationParams(
        taskId = snapshot.taskId,
        status = snapshot.status,
        createdAt = snapshot.createdAt,
        lastUpdatedAt = snapshot.lastUpdatedAt,
        ttlMs = snapshot.ttlMs,
        pollIntervalMs = snapshot.pollIntervalMs,
        result = snapshot.result,
        error = snapshot.error,
        inputRequests = snapshot.inputRequests,
        statusMessage = snapshot.statusMessage,
        _meta = meta,
        extensions = snapshot.extensions
      )

    given Codec.AsObject[TaskStatusNotificationParams] =
      openTaskWireCodec[TaskStatusNotificationParams](_.extensions, (a, ext) => a.copy(extensions = ext))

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
