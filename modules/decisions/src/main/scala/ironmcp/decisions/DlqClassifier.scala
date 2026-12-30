package ironmcp
package decisions

import cats.ApplicativeThrow
import cats.syntax.all.*
import io.circe.{Encoder, Json}
import ironmcp.events.{EventOccurrence, WebhookDispatcher}

/** Root-cause taxonomy for abandoned webhook deliveries (`DeliveryOutcome.Abandoned`). */
enum DlqCause(val wire: String):
  case Transient  extends DlqCause("transient")
  case Quota      extends DlqCause("quota")
  case ConfigAuth extends DlqCause("config_auth")
  case Bug        extends DlqCause("bug")
  case PoisonPill extends DlqCause("poison_pill")

object DlqCause:
  val Options: Vector[(String, DlqCause, Option[String])] = Vector(
    ("transient", DlqCause.Transient, Some("Temporary network, timeout, or upstream 5xx outage.")),
    ("quota", DlqCause.Quota, Some("Rate limit, 429 throttling, or receiver capacity exhaustion.")),
    ("config_auth", DlqCause.ConfigAuth, Some("Invalid credentials, expired signing secret, TLS/DNS misconfiguration, or 401/403.")),
    ("bug", DlqCause.Bug, Some("Server or receiver software defect requiring engineering investigation.")),
    ("poison_pill", DlqCause.PoisonPill, Some("Malformed or unprocessable payload that will repeatedly fail if replayed."))
  )

/** Severity rating for an abandoned webhook delivery. */
enum DlqSeverity(val rank: Int):
  case Low      extends DlqSeverity(0)
  case Medium   extends DlqSeverity(1)
  case High     extends DlqSeverity(2)
  case Critical extends DlqSeverity(3)

object DlqSeverity:
  given Ordering[DlqSeverity] = Ordering.by[DlqSeverity, Int](_.rank)

  val OrderedLevels: Vector[(String, DlqSeverity)] = Vector(
    "low: minor isolated failure"              -> DlqSeverity.Low,
    "medium: localized delivery degradation"   -> DlqSeverity.Medium,
    "high: recurring or subscriber-impacting"  -> DlqSeverity.High,
    "critical: systemic or security-sensitive" -> DlqSeverity.Critical
  )

/** Deterministic remediation action chosen from a [[DlqVerdict]]. */
enum DlqAction:
  case BackoffRequeue(cause: DlqCause)
  case Quarantine(cause: DlqCause)
  case SuspendAndRotate(cause: DlqCause)
  case ManualDlq(reason: String)

/** Branded System-1 root-cause verdict for an abandoned webhook delivery. */
final case class DlqVerdict[M](
    cause: BrandedChoice[M, DlqCause],
    safeToRequeue: BrandedNoul[M],
    severity: BrandedScore[M, DlqSeverity]
)

/** Outcome of classifying a [[WebhookDispatcher.DeliveryOutcome.Abandoned]] via [[DlqClassifier]]. */
final case class DlqClassification[M](
    abandoned: WebhookDispatcher.DeliveryOutcome.Abandoned,
    verdict: Either[DecisionError, DlqVerdict[M]],
    action: DlqAction
)

/** Root-cause DLQ classifier hook for [[WebhookDispatcher.DeliveryOutcome.Abandoned]].
  *
  * Maps abandoned webhook deliveries to deterministic remediation actions while
  * failing safe to [[DlqAction.ManualDlq]] on any `Uncertain` gate or [[DecisionError]]
  * so abandoned deliveries are never silently dropped.
  */
object DlqClassifier:

  val CauseQuestionId: String         = "cause"
  val SafeToRequeueQuestionId: String = "safe_to_requeue"
  val SeverityQuestionId: String      = "severity"

  final case class Thresholds[M](
      cause: Threshold[M, DecisionTask.DlqCauseGate],
      safeToRequeue: Threshold[M, DecisionTask.DlqSafeToRequeue],
      severity: Threshold[M, DecisionTask.DlqSeverityGate]
  )

  object Thresholds:
    def fromConfidence[M](c: Confidence): Thresholds[M] =
      Thresholds(
        cause = Threshold[M, DecisionTask.DlqCauseGate](c),
        safeToRequeue = Threshold[M, DecisionTask.DlqSafeToRequeue](c),
        severity = Threshold[M, DecisionTask.DlqSeverityGate](c)
      )

    val strands: Thresholds[StrandsDecider12B] = Thresholds(
      cause = StrandsDecider12B.Dlq.causeBalanced,
      safeToRequeue = StrandsDecider12B.Dlq.safeToRequeueHigh,
      severity = StrandsDecider12B.Dlq.severityPermissive
    )

  /** Pure single-prefill [[ModelQuery]] classifying cause, requeue safety, and severity. */
  def query[M]: ModelQuery[M, DlqVerdict[M]] =
    val causeQ = ModelQuery.choose[M, DlqCause](
      id = CauseQuestionId,
      instructions = "Classify the primary root cause of this abandoned webhook delivery.",
      options = DlqCause.Options
    )
    val requeueQ = ModelQuery.noul[M](
      id = SafeToRequeueQuestionId,
      instructions = "Is it safe to requeue this delivery with backoff without causing side-effect duplication or poison-pill loops?",
      trueCriteria = Some("Transient outage or quota throttle where delayed replay is idempotent and safe."),
      falseCriteria = Some("Poison pill, auth/config failure, software bug, or unsafe replay risk.")
    )
    val severityQ = ModelQuery.ordinal[M, DlqSeverity](
      id = SeverityQuestionId,
      instructions = "Rate the operational severity of this abandoned webhook delivery.",
      levels = DlqSeverity.OrderedLevels
    )
    causeQ.map2(requeueQ)((c, r) => (c, r)).map2(severityQ) { case ((c, r), s) =>
      DlqVerdict(cause = c, safeToRequeue = r, severity = s)
    }

  /** Pure total decision function from a branded [[DlqVerdict]] to a [[DlqAction]].
    *
    *   - ANY `Uncertain` gate (`cause`, `safeToRequeue`, or `severity`) -> [[DlqAction.ManualDlq]]
    *   - Confident `PoisonPill` -> [[DlqAction.Quarantine]]
    *   - Confident `Quota` or `Transient` + confident `safeToRequeue == true` -> [[DlqAction.BackoffRequeue]]
    *   - Confident `Quota` or `Transient` + confident `safeToRequeue == false` -> [[DlqAction.ManualDlq]]
    *   - Confident `ConfigAuth` -> [[DlqAction.SuspendAndRotate]]
    *   - Confident `Bug` -> [[DlqAction.ManualDlq]]
    */
  def decideAction[M](verdict: DlqVerdict[M], thresholds: Thresholds[M]): DlqAction =
    (
      verdict.cause.gate(thresholds.cause),
      verdict.safeToRequeue.gate(thresholds.safeToRequeue),
      verdict.severity.gate(thresholds.severity)
    ) match
      case (Left(u), _, _) =>
        DlqAction.ManualDlq(s"uncertain cause '${u.bestGuess.wire}' (confidence ${u.confidence.raw} < ${u.threshold.raw})")
      case (_, Left(u), _) =>
        DlqAction.ManualDlq(s"uncertain safeToRequeue=${u.bestGuess} (confidence ${u.confidence.raw} < ${u.threshold.raw})")
      case (_, _, Left(u)) =>
        DlqAction.ManualDlq(s"uncertain severity '${u.bestGuess}' (confidence ${u.confidence.raw} < ${u.threshold.raw})")
      case (Right(Confident(DlqCause.PoisonPill, _, _)), Right(_), Right(_)) =>
        DlqAction.Quarantine(DlqCause.PoisonPill)
      case (Right(Confident(c @ (DlqCause.Quota | DlqCause.Transient), _, _)), Right(Confident(true, _, _)), Right(_)) =>
        DlqAction.BackoffRequeue(c)
      case (Right(Confident(c @ (DlqCause.Quota | DlqCause.Transient), _, _)), Right(Confident(false, _, _)), Right(_)) =>
        DlqAction.ManualDlq(s"cause '${c.wire}' marked unsafe to requeue")
      case (Right(Confident(DlqCause.ConfigAuth, _, _)), Right(_), Right(_)) =>
        DlqAction.SuspendAndRotate(DlqCause.ConfigAuth)
      case (Right(Confident(DlqCause.Bug, _, _)), Right(_), Right(_)) =>
        DlqAction.ManualDlq("suspected software bug requires manual triage")

  /** Renders an abandoned webhook delivery context as JSON `state` for the decider. */
  def renderAbandoned(
      abandoned: WebhookDispatcher.DeliveryOutcome.Abandoned,
      subscriptionId: Option[String] = None,
      occurrence: Option[EventOccurrence] = None,
      detail: Option[String] = None
  ): Json =
    val fields = List.newBuilder[(String, Json)]
    fields += ("outcome"   -> Json.fromString("abandoned"))
    fields += ("lastError" -> Json.fromString(abandoned.lastError.wire))
    subscriptionId.foreach(id => fields += ("subscriptionId" -> Json.fromString(id)))
    detail.foreach(d => fields += ("detail" -> Json.fromString(d)))
    occurrence.foreach(occ => fields += ("occurrence" -> Json.fromJsonObject(Encoder.AsObject[EventOccurrence].encodeObject(occ))))
    Json.fromFields(fields.result())

  /** Classifies a [[WebhookDispatcher.DeliveryOutcome.Abandoned]] via `client`.
    *
    * Any decider error or raised exception falls back safely to [[DlqAction.ManualDlq]]
    * so abandoned deliveries are never silently dropped.
    */
  def classifyAbandoned[F[_]: ApplicativeThrow, M: DecisionBrand](
      client: DecisionClient[F],
      abandoned: WebhookDispatcher.DeliveryOutcome.Abandoned,
      thresholds: Thresholds[M],
      subscriptionId: Option[String] = None,
      occurrence: Option[EventOccurrence] = None,
      detail: Option[String] = None,
      modelId: Option[String] = None,
      reuseState: Boolean = true
  ): F[DlqClassification[M]] =
    val state = renderAbandoned(abandoned, subscriptionId, occurrence, detail)
    val model = modelId.getOrElse(DecisionBrand[M].defaultModelId)
    client
      .run[M, DlqVerdict[M]](model, state, query[M], reuseState = reuseState)
      .handleError(err =>
        Left(
          DecisionError.TransportError(
            detail = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName),
            retryable = true,
            cause = Some(err)
          )
        )
      )
      .map {
        case Right(verdict) =>
          DlqClassification(abandoned, Right(verdict), decideAction(verdict, thresholds))
        case Left(err) =>
          DlqClassification(abandoned, Left(err), DlqAction.ManualDlq(s"decider error: ${err.message}"))
      }
