package ironmcp
package decisions

import cats.{MonadThrow, ~>}
import cats.syntax.all.*
import io.circe.Json
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.McpTool
import ironmcp.skills.{Skill, SkillCatalog, SkillOp}

/** Input schema for the ready-to-mount `suggest_skill` MCP tool. */
final case class SuggestSkillArgs(
    intent: NonEmptyString,
    topK: Option[Int :| Interval.Closed[1, 20]] = None
) derives WireCodec

/** Structured output schema for the ready-to-mount `suggest_skill` MCP tool. */
final case class SuggestSkillOutput(
    status: String,
    selectedUri: Option[String] = None,
    confidence: Option[Double] = None,
    candidates: List[RankedCandidate] = Nil,
    fallbackUris: List[String] = Nil,
    fallbackReason: Option[String] = None
) derives WireCodec

/** Dynamic caller-scoped skill router powered by `ModelQuery.chooseRaw[M]`.
  *
  * Strictly operates on the already caller-filtered `SkillOp ~> F` interpreter (e.g.
  * `catalog.forCaller(allows)` or `catalog.forCallerWith(allows, ...)`), bounding
  * candidates to `min(config.maxCandidates, brand.maxChoices)` so hidden skills never
  * enter the `DecisionRequest` or returned suggestion. Convenience routing is fail-open
  * on decider errors.
  */
final class RoutedSkills[F[_], M] private (
    skills: SkillOp ~> F,
    client: DecisionClient[F],
    config: RoutedSkills.Config[M]
)(using F: MonadThrow[F], brand: DecisionBrand[M]):

  private val effectiveModelId: String = config.modelId.getOrElse(brand.defaultModelId)
  private val effectiveMax: Int        = math.max(0, math.min(config.maxCandidates, brand.maxChoices))

  /** Suggests the best matching caller-visible skill(s) for `intent`. */
  def suggest(
      intent: String,
      topKOverride: Option[Int] = None,
      context: Option[Json] = None
  ): F[RouteResult[M, DecisionTask.SkillRouting, Skill]] =
    val topK = math.max(1, topKOverride.getOrElse(config.topK))
    collectVisibleSkills(cursor = None, acc = Vector.empty, seenCursors = Set.empty).flatMap {
      case Left(errMsg) =>
        F.pure(RouteResult.Fallback(s"Skill listing failed: $errMsg", Nil))
      case Right(visible) =>
        val deduped = visible.distinctBy(_.uri: String).take(effectiveMax)
        if deduped.isEmpty then
          F.pure(RouteResult.Fallback("No visible skills available for caller", Nil))
        else if deduped.size == 1 then
          F.pure(RouteResult.Fallback("Single visible skill available; routing skipped", deduped.toList))
        else
          val byUri = deduped.map(s => (s.uri: String) -> s).toMap
          val options: Vector[(String, Option[String])] =
            deduped.map(s => (s.uri: String) -> RoutedSkills.skillSummary(s))
          val query = ModelQuery.chooseRaw[M](
            id = RoutedSkills.SkillQuestionId,
            instructions = config.instructions,
            options = options
          )
          val baseState = List(
            "intent"              -> Json.fromString(intent),
            "visible_skill_count" -> Json.fromInt(deduped.size)
          )
          val state = Json.fromFields(context.fold(baseState)(c => baseState :+ ("context" -> c)))

          client
            .run(effectiveModelId, state, query, reuseState = config.reuseState)
            .attempt
            .map {
              case Left(err) =>
                val detail = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName)
                RouteResult.Fallback(s"Decider unavailable: $detail", deduped.take(config.fallbackLimit).toList)
              case Right(Left(decErr)) =>
                RouteResult.Fallback(decErr.message, deduped.take(config.fallbackLimit).toList)
              case Right(Right(choice)) =>
                val ranked = choice.topK(topK).map { case (uri, prob) =>
                  RankedCandidate(
                    id = uri,
                    probability = prob,
                    description = byUri.get(uri).flatMap(RoutedSkills.skillSummary)
                  )
                }
                choice.gate(config.threshold) match
                  case Right(confident) =>
                    byUri.get(confident.value) match
                      case Some(skill) => RouteResult.Matched(confident, skill, ranked)
                      case None =>
                        RouteResult.Fallback(
                          s"Selected skill '${confident.value}' not in caller scope",
                          deduped.take(config.fallbackLimit).toList
                        )
                  case Left(uncertain) =>
                    RouteResult.Ambiguous(uncertain, ranked)
            }
    }

  private def collectVisibleSkills(
      cursor: Option[Cursor],
      acc: Vector[Skill],
      seenCursors: Set[String]
  ): F[Either[String, Vector[Skill]]] =
    if acc.size >= effectiveMax then F.pure(Right(acc.take(effectiveMax)))
    else
      skills(SkillOp.ListPage(cursor)).flatMap {
        case Left(rpcErr) =>
          if acc.nonEmpty then F.pure(Right(acc.take(effectiveMax)))
          else F.pure(Left(rpcErr.message: String))
        case Right(page) =>
          val merged = acc ++ page.skills
          page.nextCursor match
            case Some(next) if merged.size < effectiveMax && !seenCursors.contains(next: String) =>
              collectVisibleSkills(Some(next), merged, seenCursors + (next: String))
            case _ =>
              F.pure(Right(merged.take(effectiveMax)))
      }

  /** Builds a ready-to-mount `suggest_skill` [[McpTool]] backed by this caller-scoped router. */
  def asTool(
      name: ToolName = RoutedSkills.DefaultToolName,
      description: NonEmptyString = RoutedSkills.DefaultToolDescription
  ): McpTool[F] =
    McpTool[SuggestSkillArgs](
      name = name,
      description = description,
      annotations = Some(ToolAnnotations(readOnlyHint = Some(true), idempotentHint = Some(true), openWorldHint = Some(false)))
    ) { args =>
      suggest(args.intent, topKOverride = args.topK.map(k => k: Int)).map(RoutedSkills.toOutput)
    }

object RoutedSkills:
  val SkillQuestionId: QuestionId           = QuestionId.unsafe("suggest_skill")
  val DefaultToolName: ToolName             = "suggest_skill"
  val DefaultToolDescription: NonEmptyString = "Select the most relevant available skill for a user intent."
  val DefaultInstructions: String =
    "Choose the single skill whose metadata and description best match the caller's stated intent."

  final case class Config[M](
      threshold: Threshold[M, DecisionTask.SkillRouting],
      topK: Int = 5,
      maxCandidates: Int = 255,
      fallbackLimit: Int = 20,
      instructions: String = DefaultInstructions,
      modelId: Option[String] = None,
      reuseState: Boolean = true
  )

  def apply[F[_]: MonadThrow, M: DecisionBrand](
      skills: SkillOp ~> F,
      client: DecisionClient[F],
      config: Config[M]
  ): RoutedSkills[F, M] =
    new RoutedSkills[F, M](skills, client, config)

  /** Convenience constructor scoping `catalog` for a specific caller via `catalog.forCaller(allows)`. */
  def forCaller[F[_]: MonadThrow, M: DecisionBrand](
      catalog: SkillCatalog,
      allows: Uri => Boolean,
      client: DecisionClient[F],
      config: Config[M]
  ): RoutedSkills[F, M] =
    apply(catalog.forCaller[F](allows), client, config)

  /** Convenience builder for a ready-to-mount `suggest_skill` [[McpTool]]. */
  def tool[F[_]: MonadThrow, M: DecisionBrand](
      skills: SkillOp ~> F,
      client: DecisionClient[F],
      config: Config[M],
      name: ToolName = DefaultToolName,
      description: NonEmptyString = DefaultToolDescription
  ): McpTool[F] =
    apply(skills, client, config).asTool(name = name, description = description)

  private[decisions] def skillSummary(skill: Skill): Option[String] =
    val name = skill.frontmatter("name").flatMap(_.asString).filter(_.nonEmpty)
    val desc = skill.frontmatter("description").flatMap(_.asString).filter(_.nonEmpty)
    (name, desc) match
      case (Some(n), Some(d)) => Some(s"$n: $d")
      case (None, Some(d))    => Some(d)
      case (Some(n), None)    => Some(n)
      case (None, None)       => None

  def toOutput[M, T](result: RouteResult[M, T, Skill]): SuggestSkillOutput = result match
    case RouteResult.Matched(selected, _, alts) =>
      SuggestSkillOutput(
        status = "confident",
        selectedUri = Some(selected.value),
        confidence = Some(selected.confidence.raw),
        candidates = alts
      )
    case RouteResult.Ambiguous(uncertain, candidates) =>
      SuggestSkillOutput(
        status = "ambiguous",
        selectedUri = Some(uncertain.bestGuess),
        confidence = Some(uncertain.confidence.raw),
        candidates = candidates
      )
    case RouteResult.Fallback(reason, fallbackSkills) =>
      SuggestSkillOutput(
        status = "fallback",
        fallbackUris = fallbackSkills.map(_.uri: String),
        fallbackReason = Some(reason)
      )
