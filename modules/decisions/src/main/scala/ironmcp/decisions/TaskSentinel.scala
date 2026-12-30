package ironmcp
package decisions

import cats.MonadThrow
import cats.syntax.all.*
import io.circe.{Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.Elicit
import ironmcp.tasks.{TaskContext, TaskModels}

/** Projected execution trajectory of a long-running background task. */
enum TaskOutcome:
  case OnTrack, Recoverable, Failing, Complete

/** Single-prefill sentinel verdict for a running task snapshot. */
final case class TaskVerdict[M](
    isStuckLoop: BrandedNoul[M],
    needsHumanInput: BrandedNoul[M],
    likelyOutcome: BrandedChoice[M, TaskOutcome]
)

/** Point-in-time summary of a running task inspected by [[TaskSentinel]]. */
final case class TaskSnapshot(
    taskId: String,
    toolName: String,
    stepIndex: Int,
    elapsedMs: Long,
    statusMessage: Option[String] = None,
    recentSteps: List[String] = Nil,
    errorCount: Int = 0,
    metadata: Option[JsonObject] = None
) derives WireCodec

object TaskSnapshot:
  def fromTask(
      task: TaskModels.GetTaskResult,
      toolName: String,
      stepIndex: Int,
      elapsedMs: Long,
      recentSteps: List[String] = Nil,
      errorCount: Int = 0,
      metadata: Option[JsonObject] = None
  ): TaskSnapshot =
    TaskSnapshot(
      taskId = task.taskId: String,
      toolName = toolName,
      stepIndex = stepIndex,
      elapsedMs = elapsedMs,
      statusMessage = task.statusMessage.map(s => s: String),
      recentSteps = recentSteps,
      errorCount = errorCount,
      metadata = metadata
    )

/** Form schema sent to the caller via `TaskContext.ask` when the sentinel requests human input. */
final case class SentinelGuidance(
    action: NonEmptyString,
    notes: Option[String] = None
) derives WireCodec

/** Action policy when [[TaskSentinel]] detects a confident stuck loop. */
enum StuckAction:
  case AskHuman, StatusOnly

/** Pure control decision produced by [[TaskSentinel.decide]]. */
enum SentinelAction[M]:
  case Continue(verdict: TaskVerdict[M])
  case ReportStatus(message: String, verdict: TaskVerdict[M])
  case RequestHumanInput(message: NonEmptyString, verdict: TaskVerdict[M])

/** Effectful outcome of running [[TaskSentinel.check]] against a live [[TaskContext]]. */
enum CheckOutcome[M]:
  case Continued(verdict: TaskVerdict[M])
  case StatusReported(message: String, verdict: TaskVerdict[M])
  case HumanInputReceived(answers: Map[String, Json], verdict: TaskVerdict[M])
  case DeciderFallback(reason: String)

/** Proactive System-1 watchdog for long-running MCP Tasks (`io.modelcontextprotocol/tasks`).
  *
  * Runs a single-prefill [[TaskVerdict]] query over a [[TaskSnapshot]] and proactively calls
  * `ctx.ask(...)` (transitioning the task to `input_required`) or `ctx.status(...)` on stuck
  * or needs-human verdicts. Falls back cleanly on decider errors so a decider outage never
  * kills or stalls a running task.
  */
final class TaskSentinel[F[_], M] private (
    client: DecisionClient[F],
    config: TaskSentinel.Config[M]
)(using F: MonadThrow[F], brand: DecisionBrand[M]):

  private val effectiveModelId: String = config.modelId.getOrElse(brand.defaultModelId)

  /** Evaluates `snapshot` via a single-prefill decider call, catching transport/runtime errors safely. */
  def evaluate(snapshot: TaskSnapshot): F[Either[DecisionError, TaskVerdict[M]]] =
    client
      .run(effectiveModelId, snapshot.asJson, TaskSentinel.query[M], reuseState = config.reuseState)
      .attempt
      .map {
        case Left(err) =>
          val detail = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName)
          Left(DecisionError.TransportError(detail, retryable = true, cause = Some(err)))
        case Right(res) => res
      }

  /** Evaluates `snapshot` and applies the resulting action to `ctx`:
    *   - `RequestHumanInput` -> `ctx.ask(...)` with `Elicit.form[SentinelGuidance]`
    *   - `ReportStatus` -> `ctx.status(...)`
    *   - `Continue` -> no-op (does not interrupt the task)
    *   - Decider failure -> `CheckOutcome.DeciderFallback` (safe, zero interruption)
    */
  def check(ctx: TaskContext[F], snapshot: TaskSnapshot): F[CheckOutcome[M]] =
    evaluate(snapshot).flatMap {
      case Left(err) =>
        F.pure(CheckOutcome.DeciderFallback(err.message))
      case Right(verdict) =>
        TaskSentinel.decide(verdict, snapshot, config) match
          case SentinelAction.Continue(v) =>
            F.pure(CheckOutcome.Continued(v))
          case SentinelAction.ReportStatus(msg, v) =>
            ctx.status(msg).as(CheckOutcome.StatusReported(msg, v))
          case SentinelAction.RequestHumanInput(msg, v) =>
            val req = Elicit.form[SentinelGuidance](msg)
            ctx.ask(Map(config.inputRequestKey -> req)).map(answers => CheckOutcome.HumanInputReceived(answers, v))
    }

object TaskSentinel:
  val StuckLoopQuestionId: QuestionId       = QuestionId.unsafe("is_stuck_loop")
  val NeedsHumanInputQuestionId: QuestionId = QuestionId.unsafe("needs_human_input")
  val LikelyOutcomeQuestionId: QuestionId   = QuestionId.unsafe("likely_outcome")
  val DefaultInputRequestKey: String        = "sentinel_guidance"

  /** Per-gate task-branded threshold configuration for [[TaskSentinel]]. */
  final case class Config[M](
      stuckLoopThreshold: Threshold[M, DecisionTask.TaskStuckLoop],
      needsHumanInputThreshold: Threshold[M, DecisionTask.TaskNeedsHumanInput],
      outcomeThreshold: Threshold[M, DecisionTask.TaskLikelyOutcome],
      stuckAction: StuckAction = StuckAction.AskHuman,
      inputRequestKey: String = DefaultInputRequestKey,
      modelId: Option[String] = None,
      reuseState: Boolean = true
  )

  object Config:
    def strandsBalanced(stuckAction: StuckAction = StuckAction.AskHuman): Config[StrandsDecider12B] =
      Config[StrandsDecider12B](
        stuckLoopThreshold = StrandsDecider12B.TaskSentinel.stuckLoopHigh,
        needsHumanInputThreshold = StrandsDecider12B.TaskSentinel.needsHumanBalanced,
        outcomeThreshold = StrandsDecider12B.TaskSentinel.outcomeBalanced,
        stuckAction = stuckAction
      )

  /** Pure single-prefill query assessing stuck-loop risk, need for human input, and likely outcome. */
  def query[M]: ModelQuery[M, TaskVerdict[M]] =
    val qStuck = ModelQuery.noul[M](
      id = StuckLoopQuestionId,
      instructions = "Is this background task stuck in a repetitive loop without making forward progress?",
      trueCriteria = Some("Steps or errors repeat cyclically with no progress toward completion."),
      falseCriteria = Some("Task is progressing normally or legitimately waiting.")
    )
    val qHuman = ModelQuery.noul[M](
      id = NeedsHumanInputQuestionId,
      instructions = "Does this task require human clarification, approval, or intervention to proceed safely?",
      trueCriteria = Some("Task cannot safely or accurately continue without human guidance."),
      falseCriteria = Some("Task has sufficient context to proceed autonomously.")
    )
    val qOutcome = ModelQuery.choose[M, TaskOutcome](
      id = LikelyOutcomeQuestionId,
      instructions = "Predict the most likely outcome of this task based on its current snapshot.",
      options = Seq(
        ("on_track", TaskOutcome.OnTrack, Some("Progressing normally toward success.")),
        ("recoverable", TaskOutcome.Recoverable, Some("Encountered issues but likely recoverable.")),
        ("failing", TaskOutcome.Failing, Some("Likely to fail without intervention.")),
        ("complete", TaskOutcome.Complete, Some("Effectively finished or about to complete."))
      )
    )
    (qStuck, qHuman, qOutcome).mapN(TaskVerdict.apply)

  /** Pure decision mapping a [[TaskVerdict]] + [[Config]] to a [[SentinelAction]]. */
  def decide[M](verdict: TaskVerdict[M], snapshot: TaskSnapshot, config: Config[M]): SentinelAction[M] =
    val stuckGate   = verdict.isStuckLoop.gate(config.stuckLoopThreshold)
    val humanGate   = verdict.needsHumanInput.gate(config.needsHumanInputThreshold)
    val outcomeGate = verdict.likelyOutcome.gate(config.outcomeThreshold)

    val needsHuman = humanGate match
      case Right(Confident(true, _, _)) => true
      case _                            => false

    val isStuck = stuckGate match
      case Right(Confident(true, _, _)) => true
      case _                            => false

    if needsHuman then
      val msg = s"Task '${snapshot.taskId}' (${snapshot.toolName}, step ${snapshot.stepIndex}) requires human guidance to continue."
        .assume[Not[Empty]]
      SentinelAction.RequestHumanInput(msg, verdict)
    else if isStuck then
      config.stuckAction match
        case StuckAction.AskHuman =>
          val msg = s"Task '${snapshot.taskId}' (${snapshot.toolName}, step ${snapshot.stepIndex}) appears stuck in a loop; provide guidance."
            .assume[Not[Empty]]
          SentinelAction.RequestHumanInput(msg, verdict)
        case StuckAction.StatusOnly =>
          val msg = s"Task sentinel warning: '${snapshot.taskId}' appears stuck at step ${snapshot.stepIndex}."
          SentinelAction.ReportStatus(msg, verdict)
    else
      outcomeGate match
        case Right(Confident(TaskOutcome.Failing, _, _)) =>
          SentinelAction.ReportStatus(
            s"Task sentinel warning: '${snapshot.taskId}' is projected as failing at step ${snapshot.stepIndex}.",
            verdict
          )
        case Right(Confident(TaskOutcome.Recoverable, _, _)) =>
          SentinelAction.ReportStatus(
            s"Task sentinel notice: '${snapshot.taskId}' is in a recoverable degraded state at step ${snapshot.stepIndex}.",
            verdict
          )
        case Right(Confident(TaskOutcome.OnTrack | TaskOutcome.Complete, _, _)) =>
          SentinelAction.Continue(verdict)
        case Left(_) =>
          SentinelAction.Continue(verdict)

  def apply[F[_]: MonadThrow, M: DecisionBrand](
      client: DecisionClient[F],
      config: Config[M]
  ): TaskSentinel[F, M] =
    new TaskSentinel[F, M](client, config)
