package ironmcp
package decisions

import cats.MonadThrow
import cats.syntax.all.*
import io.circe.Json
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.{McpTool, ToolProvider}

/** A ranked candidate suggestion returned by [[RoutedTools]] or [[RoutedSkills]]. */
final case class RankedCandidate(
    id: String,
    probability: Confidence,
    description: Option[String] = None
) derives WireCodec

/** Outcome of dynamic caller-scoped routing over visible tools or skills.
  *
  *   - [[Matched]]: decider reached `Confident` at or above the configured threshold.
  *   - [[Ambiguous]]: decider was `Uncertain`; callers receive ranked top-K candidates.
  *   - [[Fallback]]: fail-open convenience fallback (decider error/unavailable, or `< 2` visible targets).
  */
enum RouteResult[M, T, +A]:
  case Matched(
      selected: Confident[M, T, String],
      target: A,
      alternatives: List[RankedCandidate]
  )
  case Ambiguous(
      uncertain: Uncertain[M, T, String],
      candidates: List[RankedCandidate]
  )
  case Fallback(
      reason: String,
      candidates: List[A]
  )

/** Input schema for the ready-to-mount `route_tool` MCP tool. */
final case class RouteToolArgs(
    intent: NonEmptyString,
    topK: Option[Int :| Interval.Closed[1, 20]] = None
) derives WireCodec

/** Structured output schema for the ready-to-mount `route_tool` MCP tool. */
final case class RouteToolOutput(
    status: String,
    selected: Option[String] = None,
    confidence: Option[Double] = None,
    candidates: List[RankedCandidate] = Nil,
    fallbackTools: List[String] = Nil,
    fallbackReason: Option[String] = None
) derives WireCodec

/** Dynamic caller-scoped tool router powered by `ModelQuery.chooseRaw[M]`.
  *
  * Strictly operates on the already caller-filtered `tools.list(...)` (such as `ScopedTools[F]`),
  * bounding candidates to `min(config.maxCandidates, brand.maxChoices)` so hidden tools never
  * enter the `DecisionRequest` or result. Convenience routing is fail-open on decider errors.
  */
final class RoutedTools[F[_], M] private (
    tools: ToolProvider[F],
    client: DecisionClient[F],
    config: RoutedTools.Config[M]
)(using F: MonadThrow[F], brand: DecisionBrand[M]):

  private val effectiveModelId: String = config.modelId.getOrElse(brand.defaultModelId)
  private val effectiveMax: Int        = math.max(0, math.min(config.maxCandidates, brand.maxChoices))

  /** Routes `intent` across the tools visible to the caller in `tools.list`. */
  def route(
      intent: String,
      meta: RequestMeta = RoutedTools.DefaultRequestMeta,
      topKOverride: Option[Int] = None,
      context: Option[Json] = None
  ): F[RouteResult[M, DecisionTask.ToolRouting, Tool]] =
    val topK = math.max(1, topKOverride.getOrElse(config.topK))
    tools.list(ListToolsParams(meta)).flatMap { listed =>
      val visible = listed.tools
        .filterNot(t => config.excludeTools.contains(t.name: String))
        .distinctBy(_.name: String)
        .take(effectiveMax)

      if visible.isEmpty then
        F.pure(RouteResult.Fallback("No visible tools available for caller", Nil))
      else if visible.size == 1 then
        F.pure(RouteResult.Fallback("Single visible tool available; routing skipped", visible))
      else
        val byName = visible.map(t => (t.name: String) -> t).toMap
        val options: Vector[(String, Option[String])] =
          visible.map(t => (t.name: String) -> t.description.map(d => d: String)).toVector
        val query = ModelQuery.chooseRaw[M](
          id = RoutedTools.RouteQuestionId,
          instructions = config.instructions,
          options = options
        )
        val baseState = List(
          "intent"             -> Json.fromString(intent),
          "visible_tool_count" -> Json.fromInt(visible.size)
        )
        val state = Json.fromFields(context.fold(baseState)(c => baseState :+ ("context" -> c)))

        client
          .run(effectiveModelId, state, query, reuseState = config.reuseState)
          .attempt
          .map {
            case Left(err) =>
              val detail = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName)
              RouteResult.Fallback(s"Decider unavailable: $detail", visible.take(config.fallbackLimit))
            case Right(Left(decErr)) =>
              RouteResult.Fallback(decErr.message, visible.take(config.fallbackLimit))
            case Right(Right(choice)) =>
              val ranked = choice.topK(topK).map { case (name, prob) =>
                RankedCandidate(
                  id = name,
                  probability = prob,
                  description = byName.get(name).flatMap(_.description).map(d => d: String)
                )
              }
              choice.gate(config.threshold) match
                case Right(confident) =>
                  byName.get(confident.value) match
                    case Some(tool) => RouteResult.Matched(confident, tool, ranked)
                    case None       => RouteResult.Fallback(s"Selected tool '${confident.value}' not in caller scope", visible.take(config.fallbackLimit))
                case Left(uncertain) =>
                  RouteResult.Ambiguous(uncertain, ranked)
          }
    }

  /** Builds a ready-to-mount `route_tool` [[McpTool]] backed by this caller-scoped router. */
  def asTool(
      name: ToolName = RoutedTools.DefaultToolName,
      description: NonEmptyString = RoutedTools.DefaultToolDescription,
      meta: RequestMeta = RoutedTools.DefaultRequestMeta
  ): McpTool[F] =
    McpTool[RouteToolArgs](
      name = name,
      description = description,
      annotations = Some(ToolAnnotations(readOnlyHint = Some(true), idempotentHint = Some(true), openWorldHint = Some(false)))
    ) { args =>
      route(args.intent, meta = meta, topKOverride = args.topK.map(k => k: Int)).map(RoutedTools.toOutput)
    }

object RoutedTools:
  val RouteQuestionId: QuestionId           = QuestionId.unsafe("route_tool")
  val DefaultToolName: ToolName             = "route_tool"
  val DefaultToolDescription: NonEmptyString = "Select the most relevant available tool for a user intent."
  val DefaultInstructions: String =
    "Choose the single tool whose description best satisfies the caller's stated intent."

  val DefaultRequestMeta: RequestMeta =
    RequestMeta(protocolVersion = LatestProtocolVersion, clientCapabilities = ClientCapabilities.none)

  final case class Config[M](
      threshold: Threshold[M, DecisionTask.ToolRouting],
      topK: Int = 5,
      maxCandidates: Int = 255,
      fallbackLimit: Int = 20,
      excludeTools: Set[String] = Set(DefaultToolName),
      instructions: String = DefaultInstructions,
      modelId: Option[String] = None,
      reuseState: Boolean = true
  )

  def apply[F[_]: MonadThrow, M: DecisionBrand](
      tools: ToolProvider[F],
      client: DecisionClient[F],
      config: Config[M]
  ): RoutedTools[F, M] =
    new RoutedTools[F, M](tools, client, config)

  /** Convenience builder for a ready-to-mount `route_tool` [[McpTool]]. */
  def tool[F[_]: MonadThrow, M: DecisionBrand](
      tools: ToolProvider[F],
      client: DecisionClient[F],
      config: Config[M],
      name: ToolName = DefaultToolName,
      description: NonEmptyString = DefaultToolDescription,
      meta: RequestMeta = DefaultRequestMeta
  ): McpTool[F] =
    apply(tools, client, config).asTool(name = name, description = description, meta = meta)

  def toOutput[M, T](result: RouteResult[M, T, Tool]): RouteToolOutput = result match
    case RouteResult.Matched(selected, _, alts) =>
      RouteToolOutput(
        status = "confident",
        selected = Some(selected.value),
        confidence = Some(selected.confidence.raw),
        candidates = alts
      )
    case RouteResult.Ambiguous(uncertain, candidates) =>
      RouteToolOutput(
        status = "ambiguous",
        selected = Some(uncertain.bestGuess),
        confidence = Some(uncertain.confidence.raw),
        candidates = candidates
      )
    case RouteResult.Fallback(reason, fallbackTools) =>
      RouteToolOutput(
        status = "fallback",
        fallbackTools = fallbackTools.map(_.name: String),
        fallbackReason = Some(reason)
      )
