package ironmcp
package decisions

import cats.Applicative
import io.circe.Json
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

import scala.collection.immutable.ListMap

/** Question identifier constraint: 1..128 characters. */
type QuestionIdC = MinLength[1] & MaxLength[128]
type QuestionId  = String :| QuestionIdC

object QuestionId:
  val MaxLength: Int = 128

  def fromString(s: String): Either[String, QuestionId] =
    s.refineEither[QuestionIdC]

  def unsafe(s: String): QuestionId =
    fromString(s).fold(err => throw IllegalArgumentException(err), identity)

/** Wire-level question specification sent in a System-1 decision request. */
enum QuestionSpec:
  case Noul(
      instructions: String,
      trueCriteria: Option[String] = None,
      falseCriteria: Option[String] = None
  )
  case Choice(
      instructions: String,
      criteria: Vector[(String, Option[String])]
  )
  case Score(
      instructions: String,
      criteria: Vector[String]
  )

/** Validated single-prefill request to a System-1 decider (`POST /v1/systemone`). */
final case class DecisionRequest(
    model: String,
    state: Json,
    questions: ListMap[QuestionId, QuestionSpec],
    images: List[String] = Nil,
    reuseState: Boolean = true
)

/** Decoded answer to a single question in a [[DecisionReply]]. */
enum DecisionAnswer:
  case Noul(probability: Confidence)
  case Choice(
      choice: String,
      probabilities: Map[String, Confidence],
      confidence: Confidence
  )
  case Score(
      score: Double,
      probabilities: Map[Int, Confidence],
      legend: Vector[String],
      confidence: Confidence
  )

/** Optional token-usage accounting returned by the decider. */
final case class DecisionUsage(
    inputTokens: Long,
    outputTokens: Long,
    cachedInputTokens: Option[Long] = None
)

/** Decoded response from a System-1 decider (`POST /v1/systemone`). */
final case class DecisionReply(
    model: String,
    answers: Map[QuestionId, DecisionAnswer],
    usage: Option[DecisionUsage] = None,
    latencyMs: Option[Double] = None
)

/** Decoded response from `GET /health`. */
final case class DeciderHealth(
    status: String,
    model: Option[String] = None,
    vision: Option[Boolean] = None
)

/** Structured error ADT for System-1 decision construction, wire decoding, and transport. */
sealed abstract class DecisionError(val message: String, cause: Throwable = null)
    extends RuntimeException(message, cause)

object DecisionError:
  final case class InvalidQuery(reasons: List[String])
      extends DecisionError(s"Invalid decision query: ${reasons.mkString("; ")}")

  final case class Rejected(status: Int, body: String)
      extends DecisionError(s"Decision request rejected (HTTP $status): $body")

  final case class InvalidResponse(detail: String)
      extends DecisionError(s"Invalid decision response: $detail")

  final case class TransportError(
      detail: String,
      retryable: Boolean = true,
      cause: Option[Throwable] = None
  ) extends DecisionError(s"Decision transport error: $detail", cause.orNull)

/** Applicative single-prefill query builder branded by decider model `M`.
  *
  * Composing multiple queries with `mapN` / `tupled` / `ap` merges their
  * questions into one shared-prefill request and decodes the structured reply
  * back into `A`. Structural violations are collected deterministically and
  * reported by [[validate]].
  */
final case class ModelQuery[M, +A] private[decisions] (
    private[decisions] val entries: Vector[(String, QuestionSpec)],
    private[decisions] val builderErrors: List[String],
    private[decisions] val decode: Map[QuestionId, DecisionAnswer] => Either[DecisionError, A]
):
  def questionIds: Vector[String] = entries.map(_._1)
  def size: Int                   = entries.size

  def map[B](f: A => B): ModelQuery[M, B] =
    ModelQuery(entries, builderErrors, answers => decode(answers).map(f))

  def map2[B, C](other: ModelQuery[M, B])(f: (A, B) => C): ModelQuery[M, C] =
    ModelQuery(
      entries ++ other.entries,
      builderErrors ++ other.builderErrors,
      answers =>
        for
          a <- decode(answers)
          b <- other.decode(answers)
        yield f(a, b)
    )

  /** Namespaces every question ID in this query as `s"$ns.$id"`.
    *
    * Empty `ns` is a no-op identity; non-empty `ns` associates as
    * `q.prefix(b).prefix(a) === q.prefix(s"$a.$b")`. Any prefixed ID exceeding
    * [[QuestionId.MaxLength]] (`128` chars) is rejected by [[validate]].
    */
  def prefix(ns: String): ModelQuery[M, A] =
    if ns.isEmpty then this
    else
      val dotPrefix = s"$ns."
      val prefixedEntries = entries.map { case (rawId, spec) =>
        val nextId = if rawId.isEmpty then "" else s"$dotPrefix$rawId"
        (nextId, spec)
      }
      val prefixedDecode: Map[QuestionId, DecisionAnswer] => Either[DecisionError, A] = answers =>
        val stripped = answers.foldLeft(Map.empty[QuestionId, DecisionAnswer]) { case (acc, (qid, ans)) =>
          val raw = qid: String
          if raw.startsWith(dotPrefix) then
            val rest = raw.substring(dotPrefix.length)
            QuestionId.fromString(rest) match
              case Right(localId) => acc.updated(localId, ans)
              case Left(_)        => acc
          else acc
        }
        decode(stripped)
      ModelQuery(prefixedEntries, builderErrors, prefixedDecode)

  /** Namespaces every question ID in this query as `s"$ns$separator$id"`,
    * recording a validation error whenever any prefixed ID exceeds `maxLength`.
    */
  def prefixWith(ns: String, separator: String, maxLength: Int = QuestionId.MaxLength): ModelQuery[M, A] =
    if ns.isEmpty then this
    else
      val fullPrefix = s"$ns$separator"
      val lengthErrors = List.newBuilder[String]
      val prefixedEntries = entries.map { case (rawId, spec) =>
        val nextId = if rawId.isEmpty then "" else s"$fullPrefix$rawId"
        if nextId.length > maxLength then
          lengthErrors += s"Prefixed question id '$nextId' has length ${nextId.length}, exceeding maxLength ($maxLength)"
        (nextId, spec)
      }
      val prefixedDecode: Map[QuestionId, DecisionAnswer] => Either[DecisionError, A] = answers =>
        val stripped = answers.foldLeft(Map.empty[QuestionId, DecisionAnswer]) { case (acc, (qid, ans)) =>
          val raw = qid: String
          if raw.startsWith(fullPrefix) then
            val rest = raw.substring(fullPrefix.length)
            QuestionId.fromString(rest) match
              case Right(localId) => acc.updated(localId, ans)
              case Left(_)        => acc
          else acc
        }
        decode(stripped)
      ModelQuery(prefixedEntries, builderErrors ++ lengthErrors.result(), prefixedDecode)

  /** Totally validates this query against `brand`'s structural limits. */
  def validate(using brand: DecisionBrand[M]): Either[DecisionError.InvalidQuery, ListMap[QuestionId, QuestionSpec]] =
    val errors = List.newBuilder[String]
    errors ++= builderErrors

    if entries.isEmpty then errors += "Query must contain at least 1 question"
    if entries.size > brand.maxQuestions then
      errors += s"Query has ${entries.size} questions, exceeding maxQuestions (${brand.maxQuestions})"

    val seenIds = scala.collection.mutable.HashSet.empty[String]
    val valid   = Vector.newBuilder[(QuestionId, QuestionSpec)]

    entries.foreach { case (rawId, spec) =>
      val idValid = QuestionId.fromString(rawId) match
        case Left(err) =>
          errors += s"Invalid question id '$rawId': $err"
          None
        case Right(qid) =>
          if !seenIds.add(rawId) then
            errors += s"Duplicate question id '$rawId'"
            None
          else Some(qid)

      spec match
        case QuestionSpec.Noul(_, _, _) => ()
        case QuestionSpec.Choice(_, criteria) =>
          if criteria.size < 2 then
            errors += s"Choice question '$rawId' must have at least 2 options, got ${criteria.size}"
          if criteria.size > brand.maxChoices then
            errors += s"Choice question '$rawId' has ${criteria.size} options, exceeding maxChoices (${brand.maxChoices})"
          val seenKeys = scala.collection.mutable.HashSet.empty[String]
          criteria.foreach { case (k, _) =>
            if k.isEmpty then errors += s"Choice question '$rawId' contains an empty option key"
            else if !seenKeys.add(k) then errors += s"Choice question '$rawId' contains duplicate option key '$k'"
          }
        case QuestionSpec.Score(_, criteria) =>
          if criteria.size < 2 then
            errors += s"Score question '$rawId' must have at least 2 levels, got ${criteria.size}"
          if criteria.size > brand.maxScoreLevels then
            errors += s"Score question '$rawId' has ${criteria.size} levels, exceeding maxScoreLevels (${brand.maxScoreLevels})"
          criteria.zipWithIndex.foreach { case (lvl, idx) =>
            if lvl.isEmpty then errors += s"Score question '$rawId' contains an empty level label at index $idx"
          }

      idValid.foreach(qid => valid += (qid -> spec))
    }

    val allErrors = errors.result()
    if allErrors.nonEmpty then Left(DecisionError.InvalidQuery(allErrors))
    else Right(ListMap.from(valid.result()))

  /** Validates this query and wraps it into a [[DecisionRequest]]. */
  def toRequest(
      model: String,
      state: Json,
      images: List[String] = Nil,
      reuseState: Boolean = true
  )(using brand: DecisionBrand[M]): Either[DecisionError.InvalidQuery, DecisionRequest] =
    validate.map(qs => DecisionRequest(model = model, state = state, questions = qs, images = images, reuseState = reuseState))

  /** Decodes a [[DecisionReply]] into `A`, failing with [[DecisionError.InvalidResponse]] on missing or mismatched answers. */
  def decodeReply(reply: DecisionReply): Either[DecisionError, A] =
    decode(reply.answers)

object ModelQuery:
  private val BoundedIntAllocationCap: Long = 64L

  def pure[M, A](value: A): ModelQuery[M, A] =
    ModelQuery(Vector.empty, Nil, _ => Right(value))

  given applicative[M]: Applicative[[A] =>> ModelQuery[M, A]] with
    def pure[A](x: A): ModelQuery[M, A] = ModelQuery.pure(x)

    override def map[A, B](fa: ModelQuery[M, A])(f: A => B): ModelQuery[M, B] =
      fa.map(f)

    def ap[A, B](ff: ModelQuery[M, A => B])(fa: ModelQuery[M, A]): ModelQuery[M, B] =
      ModelQuery(
        ff.entries ++ fa.entries,
        ff.builderErrors ++ fa.builderErrors,
        answers =>
          for
            f <- ff.decode(answers)
            a <- fa.decode(answers)
          yield f(a)
      )

  private def lookupAnswer(
      id: String,
      answers: Map[QuestionId, DecisionAnswer]
  ): Either[DecisionError, DecisionAnswer] =
    QuestionId
      .fromString(id)
      .left
      .map(err => DecisionError.InvalidResponse(s"Invalid question id '$id': $err"))
      .flatMap { qid =>
        answers
          .get(qid)
          .toRight(DecisionError.InvalidResponse(s"Missing answer for question '$id'"))
      }

  /** Binary (noul) question returning a model-branded [[BrandedNoul]]. */
  def noul[M](
      id: String,
      instructions: String,
      trueCriteria: Option[String] = None,
      falseCriteria: Option[String] = None
  ): ModelQuery[M, BrandedNoul[M]] =
    val spec = QuestionSpec.Noul(instructions, trueCriteria, falseCriteria)
    ModelQuery(
      Vector(id -> spec),
      Nil,
      answers =>
        lookupAnswer(id, answers).flatMap {
          case DecisionAnswer.Noul(p) => Right(BrandedNoul[M](p))
          case other =>
            Left(DecisionError.InvalidResponse(s"Expected noul answer for question '$id', got ${other.getClass.getSimpleName}"))
        }
    )

  /** Multi-way choice question mapping wire option keys (with optional descriptions) to typed values `K`. */
  def choose[M, K](
      id: String,
      instructions: String,
      options: Seq[(String, K, Option[String])]
  ): ModelQuery[M, BrandedChoice[M, K]] =
    val vec        = options.toVector
    val spec       = QuestionSpec.Choice(instructions, vec.map { case (k, _, desc) => (k, desc) })
    val keyToValue = vec.map { case (k, v, _) => (k, v) }.toMap
    ModelQuery(
      Vector(id -> spec),
      Nil,
      answers =>
        lookupAnswer(id, answers).flatMap {
          case DecisionAnswer.Choice(choiceKey, probs, conf) =>
            keyToValue
              .get(choiceKey)
              .toRight(DecisionError.InvalidResponse(s"Unknown choice key '$choiceKey' for question '$id'"))
              .flatMap { winner =>
                val mappedProbs = probs.foldLeft[Either[DecisionError, Map[K, Confidence]]](Right(Map.empty)) {
                  case (Left(err), _) => Left(err)
                  case (Right(acc), (k, p)) =>
                    keyToValue
                      .get(k)
                      .toRight(DecisionError.InvalidResponse(s"Unknown choice probability key '$k' for question '$id'"))
                      .map(kv => acc.updated(kv, p))
                }
                mappedProbs.map(mp => BrandedChoice[M, K](winner, mp, ModelConfidence[M](conf)))
              }
          case other =>
            Left(DecisionError.InvalidResponse(s"Expected choice answer for question '$id', got ${other.getClass.getSimpleName}"))
        }
    )

  /** Multi-way choice question returning the raw wire option key (`String`). */
  def chooseRaw[M](
      id: String,
      instructions: String,
      options: Seq[(String, Option[String])]
  ): ModelQuery[M, BrandedChoice[M, String]] =
    choose[M, String](id, instructions, options.map { case (k, desc) => (k, k, desc) })

  /** Ordered ordinal/score question mapping index-ordered level labels to typed levels `K`. */
  def ordinal[M, K](
      id: String,
      instructions: String,
      levels: Seq[(String, K)]
  ): ModelQuery[M, BrandedScore[M, K]] =
    val vec    = levels.toVector
    val legend = vec.map(_._2)
    val spec   = QuestionSpec.Score(instructions, vec.map(_._1))
    ModelQuery(
      Vector(id -> spec),
      Nil,
      answers =>
        lookupAnswer(id, answers).flatMap {
          case DecisionAnswer.Score(score, probs, _, conf) =>
            if legend.isEmpty then
              Left(DecisionError.InvalidResponse(s"Score question '$id' has no configured levels"))
            else
              val badIdx = probs.keys.find(i => i < 0 || i >= legend.size)
              badIdx match
                case Some(i) =>
                  Left(DecisionError.InvalidResponse(s"Score probability index $i out of bounds [0, ${legend.size - 1}] for question '$id'"))
                case None =>
                  val modalIdx = BrandedScore.computeModalIndex(score, probs, legend.size)
                  Right(BrandedScore[M, K](score, modalIdx, legend(modalIdx), probs, legend, ModelConfidence[M](conf)))
          case other =>
            Left(DecisionError.InvalidResponse(s"Expected score answer for question '$id', got ${other.getClass.getSimpleName}"))
        }
    )

  /** Bounded integer score question over the inclusive range `[min, max]`. */
  def boundedInt[M](
      id: String,
      instructions: String,
      min: Int,
      max: Int,
      label: Int => String = _.toString
  ): ModelQuery[M, BrandedScore[M, Int]] =
    val count = max.toLong - min.toLong + 1L
    if min > max then
      ordinal[M, Int](id, instructions, Vector.empty)
    else if count > BoundedIntAllocationCap then
      ModelQuery(
        Vector(id -> QuestionSpec.Score(instructions, Vector.empty)),
        List(s"Score question '$id' boundedInt range [$min, $max] has $count levels, exceeding maximum allowed score levels"),
        _ => Left(DecisionError.InvalidResponse(s"Score question '$id' has invalid range [$min, $max]"))
      )
    else
      val levels = (min to max).map(i => (label(i), i))
      ordinal[M, Int](id, instructions, levels)
