package ironmcp
package decisions

import cats.ApplicativeThrow
import cats.syntax.all.*
import io.circe.Json

/** Ordinal retention tier for read-only LLM-facing semantic compaction. */
enum RetentionTier(val rank: Int):
  case Drop        extends RetentionTier(0)
  case Reference   extends RetentionTier(1)
  case Keep        extends RetentionTier(2)
  case PinCritical extends RetentionTier(3)

object RetentionTier:
  given Ordering[RetentionTier] = Ordering.by[RetentionTier, Int](_.rank)

  val OrderedLevels: Vector[(String, RetentionTier)] = Vector(
    "drop: redundant noise safe to omit from context"                 -> RetentionTier.Drop,
    "reference: low-priority background context, optional under cap"  -> RetentionTier.Reference,
    "keep: relevant working context to retain within budget"          -> RetentionTier.Keep,
    "pin_critical: essential decision, constraint, or failure signal" -> RetentionTier.PinCritical
  )

/** Assessment of one input chunk during semantic compaction. */
final case class ChunkAssessment[M, A](
    index: Int,
    chunk: A,
    size: Int,
    score: Either[DecisionError, BrandedScore[M, RetentionTier]],
    gated: Option[Either[Uncertain[M, DecisionTask.ChunkCompaction, RetentionTier], Confident[M, DecisionTask.ChunkCompaction, RetentionTier]]],
    mandatory: Boolean,
    retained: Boolean
)

/** Result of compacting a sequence of read-only chunks into an LLM-facing projection.
  *
  * `kept` and `dropped` both preserve the original relative order of input chunks.
  * Every `PinCritical`, `Uncertain`, and `DecisionError` chunk is guaranteed to be
  * present in `kept` regardless of `budget`.
  */
final case class CompactionResult[M, A](
    kept: Vector[A],
    dropped: Vector[A],
    assessments: Vector[ChunkAssessment[M, A]],
    retainedSize: Int,
    budget: Int
)

/** Read-only LLM-facing semantic compaction operating strictly outside `EventLog` / `Evolve`.
  *
  * Durable event logs and pure `Evolve.apply` reducers are never modified or filtered
  * by this component: it scores already-projected chunks for prompt/context budgets
  * while conservatively retaining every `PinCritical`, `Uncertain`, and decider-error
  * chunk so critical history is never silently lost.
  */
object SemanticCompaction:

  val RetentionQuestionId: String = "retention_tier"

  /** Pure single-prefill [[ModelQuery]] rating a chunk's [[RetentionTier]]. */
  def query[M]: ModelQuery[M, BrandedScore[M, RetentionTier]] =
    ModelQuery.ordinal[M, RetentionTier](
      id = RetentionQuestionId,
      instructions = "Rate how important this context chunk is to retain in a compacted LLM projection.",
      levels = RetentionTier.OrderedLevels
    )

  /** Scores a single rendered chunk via `client`, returning `Left(DecisionError)` on any failure. */
  def scoreChunk[F[_]: ApplicativeThrow, M: DecisionBrand](
      client: DecisionClient[F],
      renderedChunk: String,
      modelId: Option[String] = None,
      reuseState: Boolean = true
  ): F[Either[DecisionError, BrandedScore[M, RetentionTier]]] =
    val model = modelId.getOrElse(DecisionBrand[M].defaultModelId)
    client
      .run[M, BrandedScore[M, RetentionTier]](
        modelId = model,
        state = Json.fromString(renderedChunk),
        query = query[M],
        reuseState = reuseState
      )
      .handleError(err =>
        Left(
          DecisionError.TransportError(
            detail = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName),
            retryable = true,
            cause = Some(err)
          )
        )
      )

  /** Pure conservative compaction selector over already-scored chunks.
    *
    * Retention rules:
    *   1. Mandatory (NEVER dropped, even when exceeding `budget`):
    *      - `Left(DecisionError)` (fail-safe on decider unavailability/malformed reply)
    *      - `Right(score)` where `score.gate(threshold)` is `Left(Uncertain)`
    *      - `Right(score)` where `score.gate(threshold)` is `Right(Confident(PinCritical))`
    *   2. Optional within remaining budget (`max(0, budget - mandatorySize)`):
    *      - Confident `Keep` chunks are selected first (highest confidence, then most recent index)
    *        while fitting within the remaining budget.
    *      - Confident `Reference` chunks are selected only after `Keep` chunks if budget remains.
    *   3. Confident `Drop` chunks are always omitted.
    */
  def select[M, A](
      scored: Seq[(A, Int, Either[DecisionError, BrandedScore[M, RetentionTier]])],
      threshold: Threshold[M, DecisionTask.ChunkCompaction],
      budget: Int
  ): CompactionResult[M, A] =
    val effectiveBudget = math.max(0, budget)
    val indexed = scored.toVector.zipWithIndex.map { case ((chunk, rawSize, res), idx) =>
      val size  = math.max(0, rawSize)
      val gated = res.toOption.map(_.gate(threshold))
      val mandatory = gated match
        case None                                              => true // DecisionError
        case Some(Left(_))                                     => true // Uncertain
        case Some(Right(Confident(RetentionTier.PinCritical, _, _))) => true
        case Some(Right(_))                                    => false
      (idx, chunk, size, res, gated, mandatory)
    }

    val mandatoryIds = indexed.collect { case (idx, _, _, _, _, true) => idx }.toSet
    val mandatorySize = indexed.foldLeft(0) { case (acc, (_, _, size, _, _, isMand)) =>
      if isMand then acc + size else acc
    }
    var remaining = math.max(0, effectiveBudget - mandatorySize)

    def pickTier(tier: RetentionTier): Set[Int] =
      val candidates = indexed.collect {
        case (idx, _, size, _, Some(Right(Confident(t, conf, _))), false) if t == tier =>
          (idx, size, conf.raw)
      }
      // Prefer highest confidence, then most recent chunk index.
      val ordered = candidates.sortBy { case (idx, _, conf) => (-conf, -idx) }
      val chosen  = Set.newBuilder[Int]
      ordered.foreach { case (idx, size, _) =>
        if size <= remaining then
          remaining -= size
          chosen += idx
      }
      chosen.result()

    val chosenKeep = pickTier(RetentionTier.Keep)
    val chosenRef  = pickTier(RetentionTier.Reference)
    val retainedIds = mandatoryIds ++ chosenKeep ++ chosenRef

    val assessments = indexed.map { case (idx, chunk, size, res, gated, isMand) =>
      ChunkAssessment(
        index = idx,
        chunk = chunk,
        size = size,
        score = res,
        gated = gated,
        mandatory = isMand,
        retained = retainedIds.contains(idx)
      )
    }
    val kept         = assessments.collect { case a if a.retained => a.chunk }
    val dropped      = assessments.collect { case a if !a.retained => a.chunk }
    val retainedSize = assessments.foldLeft(0)((acc, a) => if a.retained then acc + a.size else acc)

    CompactionResult(
      kept = kept,
      dropped = dropped,
      assessments = assessments,
      retainedSize = retainedSize,
      budget = effectiveBudget
    )

  /** Compacts a read-only sequence of chunks using `client` to score each rendered chunk. */
  def compact[F[_]: ApplicativeThrow, M: DecisionBrand, A](
      client: DecisionClient[F],
      chunks: Seq[A],
      render: A => String,
      budget: Int,
      threshold: Threshold[M, DecisionTask.ChunkCompaction],
      modelId: Option[String] = None,
      reuseState: Boolean = true
  ): F[CompactionResult[M, A]] =
    chunks.toVector
      .traverse { chunk =>
        val rendered = render(chunk)
        scoreChunk[F, M](client, rendered, modelId = modelId, reuseState = reuseState)
          .map(res => (chunk, rendered.length, res))
      }
      .map(scored => select(scored, threshold, budget))
