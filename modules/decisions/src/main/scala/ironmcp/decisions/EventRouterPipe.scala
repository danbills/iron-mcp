package ironmcp
package decisions

import cats.ApplicativeThrow
import cats.syntax.all.*
import fs2.Pipe
import io.circe.{Encoder, Json}
import ironmcp.events.EventOccurrence

/** Urgency classification tier for routed MCP events (`P0` highest, `P3` lowest). */
enum Urgency(val priorityRank: Int):
  case P0 extends Urgency(3)
  case P1 extends Urgency(2)
  case P2 extends Urgency(1)
  case P3 extends Urgency(0)

  /** True when this urgency is at least as urgent as `floor` (`P0 >= P1 >= P2 >= P3`). */
  def isAtLeast(floor: Urgency): Boolean =
    priorityRank >= floor.priorityRank

object Urgency:
  given Ordering[Urgency] = Ordering.by[Urgency, Int](_.priorityRank)

  /** Levels ordered from lowest urgency (score index 0) to highest urgency (score index 3). */
  val OrderedLevels: Vector[(String, Urgency)] = Vector(
    "P3: low urgency, background or informational" -> Urgency.P3,
    "P2: normal urgency, standard processing"      -> Urgency.P2,
    "P1: high urgency, prompt attention required"  -> Urgency.P1,
    "P0: critical urgency, immediate escalation"   -> Urgency.P0
  )

/** Branded System-1 semantic enrichment attached to a routed [[EventOccurrence]]. */
final case class EventEnrichment[M](
    urgency: BrandedScore[M, Urgency],
    topic: BrandedChoice[M, String],
    isDuplicateLike: BrandedNoul[M]
)

/** Outcome of semantic event routing for a single [[EventOccurrence]].
  *
  * Routing is strictly fail-open: every input occurrence is emitted unchanged
  * even when the decider fails (`enrichment = Left(err)`, `highPriority = false`,
  * `coalesced = false`).
  */
final case class RoutedEvent[M](
    occurrence: EventOccurrence,
    enrichment: Either[DecisionError, EventEnrichment[M]],
    highPriority: Boolean,
    coalesced: Boolean
)

/** Semantic `fs2.Pipe` event router operating strictly outside `EventLog` / `Evolve`.
  *
  * Enriches [[EventOccurrence]] streams in a single prefill with urgency (`P0..P3`),
  * topic classification, and duplicate-likeness so downstream fan-out can prioritize
  * critical events or coalesce noisy duplicates without ever modifying durable journal
  * state or dropping events on decider failure.
  */
object EventRouterPipe:

  val UrgencyQuestionId: String       = "urgency"
  val TopicQuestionId: String         = "topic"
  val DuplicateLikeQuestionId: String = "is_duplicate_like"

  final case class Config[M](
      urgencyThreshold: Threshold[M, DecisionTask.EventUrgency],
      duplicateThreshold: Threshold[M, DecisionTask.EventDuplicate],
      highPriorityFloor: Urgency = Urgency.P1,
      modelId: Option[String] = None,
      reuseState: Boolean = true
  )

  object Config:
    val strands: Config[StrandsDecider12B] = Config(
      urgencyThreshold = StrandsDecider12B.EventRouting.urgencyBalanced,
      duplicateThreshold = StrandsDecider12B.EventRouting.duplicateHigh
    )

  /** Pure single-prefill [[ModelQuery]] classifying event urgency, topic, and duplicate-likeness. */
  def query[M](topics: Seq[(String, Option[String])]): ModelQuery[M, EventEnrichment[M]] =
    val urgencyQ = ModelQuery.ordinal[M, Urgency](
      id = UrgencyQuestionId,
      instructions = "Rate the operational urgency of this event from P3 (low/background) to P0 (critical/immediate).",
      levels = Urgency.OrderedLevels
    )
    val topicQ = ModelQuery.chooseRaw[M](
      id = TopicQuestionId,
      instructions = "Select the single topic that best categorizes this event.",
      options = topics
    )
    val dupQ = ModelQuery.noul[M](
      id = DuplicateLikeQuestionId,
      instructions = "Is this event a repetitive/duplicate-like signal safe to coalesce when non-urgent?",
      trueCriteria = Some("Event is a noisy repeat, heartbeat-like chatter, or redundant update."),
      falseCriteria = Some("Event represents a distinct state change or actionable incident.")
    )
    urgencyQ.map2(topicQ)((u, t) => (u, t)).map2(dupQ) { case ((u, t), d) =>
      EventEnrichment(urgency = u, topic = t, isDuplicateLike = d)
    }

  /** Renders an [[EventOccurrence]] into the JSON `state` passed to the decider. */
  def renderOccurrence(occurrence: EventOccurrence): Json =
    Json.fromJsonObject(Encoder.AsObject[EventOccurrence].encodeObject(occurrence))

  /** Pure decision step mapping a branded [[EventEnrichment]] to `(highPriority, coalesced)`.
    *
    *   - `highPriority` is `true` iff `urgency` confidently meets `config.urgencyThreshold`
    *     and `modalLevel.isAtLeast(config.highPriorityFloor)`.
    *   - `coalesced` is `true` iff the event is NOT `highPriority` and `isDuplicateLike`
    *     confidently evaluates to `true` at `config.duplicateThreshold`.
    */
  def evaluate[M](enrichment: EventEnrichment[M], config: Config[M]): (Boolean, Boolean) =
    val highPriority = enrichment.urgency.gate(config.urgencyThreshold) match
      case Right(Confident(level, _, _)) => level.isAtLeast(config.highPriorityFloor)
      case Left(_)                       => false
    val coalesced =
      if highPriority then false
      else
        enrichment.isDuplicateLike.gate(config.duplicateThreshold) match
          case Right(Confident(true, _, _)) => true
          case _                            => false
    (highPriority, coalesced)

  /** Pure total assembly of a [[RoutedEvent]] from a decider outcome (fail-open on `Left`). */
  def toRouted[M](
      occurrence: EventOccurrence,
      result: Either[DecisionError, EventEnrichment[M]],
      config: Config[M]
  ): RoutedEvent[M] =
    result match
      case Left(err) =>
        RoutedEvent(
          occurrence = occurrence,
          enrichment = Left(err),
          highPriority = false,
          coalesced = false
        )
      case Right(enrichment) =>
        val (highPriority, coalesced) = evaluate(enrichment, config)
        RoutedEvent(
          occurrence = occurrence,
          enrichment = Right(enrichment),
          highPriority = highPriority,
          coalesced = coalesced
        )

  /** Classifies a single [[EventOccurrence]] via `client`, failing open on any [[DecisionError]] or raised exception. */
  def classify[F[_]: ApplicativeThrow, M: DecisionBrand](
      client: DecisionClient[F],
      occurrence: EventOccurrence,
      topics: Seq[(String, Option[String])],
      config: Config[M]
  ): F[RoutedEvent[M]] =
    val q     = query[M](topics)
    val state = renderOccurrence(occurrence)
    val model = config.modelId.getOrElse(DecisionBrand[M].defaultModelId)
    client
      .run[M, EventEnrichment[M]](model, state, q, reuseState = config.reuseState)
      .handleError(err =>
        Left(
          DecisionError.TransportError(
            detail = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName),
            retryable = true,
            cause = Some(err)
          )
        )
      )
      .map(res => toRouted(occurrence, res, config))

  /** Fail-open `fs2.Pipe` enriching every [[EventOccurrence]] in order without ever dropping events. */
  def route[F[_]: ApplicativeThrow, M: DecisionBrand](
      client: DecisionClient[F],
      topics: Seq[(String, Option[String])],
      config: Config[M]
  ): Pipe[F, EventOccurrence, RoutedEvent[M]] =
    _.evalMap(occ => classify[F, M](client, occ, topics, config))
