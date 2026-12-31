package ironmcp
package decisions

import cats.data.NonEmptyList
import cats.syntax.all.*
import io.circe.{ACursor, Json, JsonObject}
import io.circe.parser.parse
import io.github.iltotore.iron.*
import ironmcp.server.HmacSha256

import java.nio.charset.StandardCharsets.UTF_8
import scala.collection.mutable

/** Typed error ADT returned by [[GeminiCodec]] and [[GeminiWireRequest]] validation. */
enum GeminiCodecError(val message: String) extends RuntimeException(message):
  case InvalidRequest(reason: String)
      extends GeminiCodecError(s"Invalid Gemini Decisions request: $reason")
  case InvalidResponse(reason: String)
      extends GeminiCodecError(s"Invalid Gemini Decisions response: $reason")

  /** Converts this codec error into the core [[DecisionError]] ADT for [[DecisionClient]]. */
  def toDecisionError: DecisionError = this match
    case InvalidRequest(reason)  => DecisionError.InvalidQuery(List(reason))
    case InvalidResponse(reason) => DecisionError.InvalidResponse(reason)

/** Bijective, deterministic, collision-free mapping between arbitrary [[QuestionId]]s and wire-safe
  * [[GeminiQuestionId]]s (`^[A-Za-z0-9_-]{1,64}$`).
  *
  *   - Identity fast-path: any [[QuestionId]] already satisfying [[GeminiQuestionId]] passes through unchanged.
  *   - Non-conforming IDs (such as `.`-prefixed IDs from `ModelQuery.prefix`, unicode, spaces, or IDs `> 64` chars)
  *     are sanitized and suffixed with a pure-Scala SHA-256 tag guaranteed not to collide with any other ID in the batch.
  *   - Zero `java.security` dependency: works identically on JVM and Scala Native.
  */
final case class GeminiWireIdCodec private (
    toWire: Map[QuestionId, GeminiQuestionId],
    fromWire: Map[GeminiQuestionId, QuestionId]
):
  def encode(id: QuestionId): Option[GeminiQuestionId] = toWire.get(id)
  def decode(wire: GeminiQuestionId): Option[QuestionId] = fromWire.get(wire)

  def decodeRaw(raw: String): Either[String, QuestionId] =
    GeminiQuestionId
      .either(raw)
      .leftMap(e => s"wire key '$raw' is not a valid GeminiQuestionId: $e")
      .flatMap(wid => fromWire.get(wid).toRight(s"unexpected wire question id '${wid.value}'"))

  def isIdentity: Boolean =
    toWire.forall { case (orig, wire) => (orig: String) == wire.value }

object GeminiWireIdCodec:
  private val MaxSanitizedPrefixLen = 48
  private val HashByteCount         = 6 // 12 lowercase hex chars
  private val HexDigits             = "0123456789abcdef"

  private def isWireChar(ch: Char): Boolean =
    (ch >= 'A' && ch <= 'Z') ||
      (ch >= 'a' && ch <= 'z') ||
      (ch >= '0' && ch <= '9') ||
      ch == '_' || ch == '-'

  private def shortHash(text: String): String =
    val digest = HmacSha256.sha256(text.getBytes(UTF_8))
    val sb     = new StringBuilder(HashByteCount * 2)
    var i      = 0
    while i < HashByteCount && i < digest.length do
      val b = digest(i) & 0xff
      val _ = sb.append(HexDigits.charAt(b >>> 4))
      val _ = sb.append(HexDigits.charAt(b & 0x0f))
      i += 1
    sb.toString

  private def sanitizePrefix(raw: String, maxLen: Int): String =
    val mapped = raw.map(ch => if isWireChar(ch) then ch else '_').take(maxLen)
    if mapped.isEmpty then "q" else mapped

  /** Builds a bijective [[GeminiWireIdCodec]] for a batch of distinct [[QuestionId]]s. */
  def build(ids: Seq[QuestionId]): Either[String, GeminiWireIdCodec] =
    val dups = ids
      .groupBy(id => id: String)
      .collect { case (raw, occ) if occ.size > 1 => raw }
      .toList
      .sorted
    if dups.nonEmpty then Left(s"duplicate question ids: ${dups.mkString(", ")}")
    else
      val toWireMap   = mutable.LinkedHashMap.empty[QuestionId, GeminiQuestionId]
      val fromWireMap = mutable.LinkedHashMap.empty[GeminiQuestionId, QuestionId]
      val usedWire    = mutable.HashSet.empty[String]
      val needsEncode = mutable.ListBuffer.empty[QuestionId]

      // Pass 1: reserve every already-valid GeminiQuestionId unchanged (identity fast-path).
      ids.foreach { qid =>
        GeminiQuestionId.fromQuestionId(qid) match
          case Right(valid) =>
            val _ = usedWire.add(valid.value)
            val _ = toWireMap.put(qid, valid)
            val _ = fromWireMap.put(valid, qid)
          case Left(_) =>
            val _ = needsEncode += qid
      }

      // Pass 2: deterministically encode every non-conforming QuestionId without colliding with Pass 1 or prior Pass 2 keys.
      needsEncode.foreach { qid =>
        val raw        = qid: String
        val basePrefix = sanitizePrefix(raw, MaxSanitizedPrefixLen)
        val baseHash   = shortHash(raw)
        var candidate  = s"${basePrefix}_$baseHash"
        var nonce      = 1
        while usedWire.contains(candidate) do
          val nonceHash = shortHash(s"$raw\u0000$nonce")
          val tag       = s"_n${nonce}_$nonceHash"
          val pfxCap    = math.max(1, 64 - tag.length)
          val pfx       = sanitizePrefix(raw, pfxCap)
          candidate = s"$pfx$tag"
          nonce += 1

        val wireId = GeminiQuestionId.assume(candidate)
        val _      = usedWire.add(wireId.value)
        val _      = toWireMap.put(qid, wireId)
        val _      = fromWireMap.put(wireId, qid)
      }

      Right(new GeminiWireIdCodec(toWireMap.toMap, fromWireMap.toMap))

/** Validated image input for Gemini Decisions wire payloads. */
enum GeminiWireImage:
  case DataUrl(mimeType: GeminiMimeType, base64Data: String :| NonBlankC)
  case Raw(data: String :| NonBlankC)

  def toJson: Json = this match
    case DataUrl(mime, data) =>
      Json.obj(
        "type"      -> Json.fromString("image"),
        "mime_type" -> Json.fromString(mime.value),
        "data"      -> Json.fromString(data: String)
      )
    case Raw(data) =>
      Json.obj(
        "type" -> Json.fromString("image"),
        "data" -> Json.fromString(data: String)
      )

/** Validated single question ready for Gemini Decisions wire serialization. */
enum GeminiWireQuestion:
  case Noul(instructions: String :| NonBlankC)
  case Choice(
      instructions: String :| NonBlankC,
      criteria: NonEmptyList[(GeminiChoiceKey, String)],
      criteriaCount: GeminiCriteriaCount
  )
  case Score(
      instructions: String :| NonBlankC,
      levels: NonEmptyList[String :| NonBlankC],
      criteriaCount: GeminiCriteriaCount
  )

  def toJson: Json = this match
    case Noul(instructions) =>
      Json.obj(
        "type"         -> Json.fromString("noul"),
        "instructions" -> Json.fromString(instructions: String)
      )
    case Choice(instructions, criteria, _) =>
      val criteriaObj = JsonObject.fromIterable(
        criteria.toList.map { case (key, desc) => key.value -> Json.fromString(desc) }
      )
      Json.obj(
        "type"         -> Json.fromString("choice"),
        "instructions" -> Json.fromString(instructions: String),
        "criteria"     -> Json.fromJsonObject(criteriaObj)
      )
    case Score(instructions, levels, _) =>
      Json.obj(
        "type"         -> Json.fromString("score"),
        "instructions" -> Json.fromString(instructions: String),
        "criteria"     -> Json.arr(levels.toList.map(l => Json.fromString(l: String))*)
      )

/** Pre-HTTP validated Gemini Decisions request enforcing every wire limit via Iron types
  * and carrying the bijective [[GeminiWireIdCodec]] needed to restore original [[QuestionId]]s.
  */
final case class GeminiWireRequest private (
    modelId: GeminiModelId,
    state: Json,
    images: List[GeminiWireImage],
    questions: NonEmptyList[(GeminiQuestionId, GeminiWireQuestion)],
    questionCount: GeminiQuestionCount,
    codec: GeminiWireIdCodec,
    originalQuestions: Map[QuestionId, QuestionSpec]
):
  def toJson: Json =
    val stateText = state.asString.getOrElse(state.noSpaces)
    val textInput = Json.obj(
      "type" -> Json.fromString("text"),
      "text" -> Json.fromString(stateText)
    )
    val inputJson = Json.arr((textInput :: images.map(_.toJson))*)
    val questionsJson = Json.fromJsonObject(
      JsonObject.fromIterable(questions.toList.map { case (wireId, q) =>
        wireId.value -> q.toJson
      })
    )
    Json.obj(
      "model"     -> Json.fromString(modelId.value),
      "input"     -> inputJson,
      "questions" -> questionsJson
    )

object GeminiWireRequest:
  private val DataUrlRegex = """^data:([^;,]+);base64,(.*)$""".r

  private def invalidReq(reason: String): GeminiCodecError =
    GeminiCodecError.InvalidRequest(reason)

  /** Validates a [[DecisionRequest]] against all Gemini Decisions wire constraints before HTTP dispatch. */
  def validate(request: DecisionRequest): Either[GeminiCodecError, GeminiWireRequest] =
    validate(request.model, request.state, request.questions.toVector, request.images)

  /** Validates raw request parts (including empty `questions` for 0-question rejection) before HTTP dispatch. */
  def validate(
      model: String,
      state: Json,
      questions: Seq[(QuestionId, QuestionSpec)],
      images: List[String] = Nil
  ): Either[GeminiCodecError, GeminiWireRequest] =
    val qList = questions.toList
    for
      validModel <- GeminiModelId
                      .either(model)
                      .leftMap(e => invalidReq(s"invalid model id '$model': $e"))
      qCount <- GeminiQuestionCount
                  .either(qList.size)
                  .leftMap(e => invalidReq(s"invalid question count ${qList.size}: $e"))
      codec <- GeminiWireIdCodec
                 .build(qList.map(_._1))
                 .leftMap(invalidReq)
      validImages <- images.zipWithIndex.traverse { case (img, idx) => validateImage(img, idx) }
      validQuestions <- qList.traverse { case (origId, spec) =>
                          codec
                            .encode(origId)
                            .toRight(invalidReq(s"failed to encode question id '${origId: String}'"))
                            .flatMap(wireId => validateQuestion(origId, spec).map(wireId -> _))
                        }
      nelQuestions <- NonEmptyList
                        .fromList(validQuestions)
                        .toRight(invalidReq("question list must be non-empty"))
    yield new GeminiWireRequest(
      modelId = validModel,
      state = state,
      images = validImages,
      questions = nelQuestions,
      questionCount = qCount,
      codec = codec,
      originalQuestions = qList.toMap
    )

  private def validateImage(raw: String, idx: Int): Either[GeminiCodecError, GeminiWireImage] =
    if raw.startsWith("data:") then
      raw match
        case DataUrlRegex(mime, data) =>
          for
            validMime <- GeminiMimeType
                           .either(mime)
                           .leftMap(e => invalidReq(s"image[$idx] invalid MIME type '$mime': $e"))
            validData <- data
                           .refineEither[NonBlankC]
                           .leftMap(_ => invalidReq(s"image[$idx] data URL has empty base64 payload"))
          yield GeminiWireImage.DataUrl(validMime, validData)
        case _ =>
          Left(invalidReq(s"image[$idx] malformed data URL (expected data:<mime>;base64,<data>)"))
    else
      raw
        .refineEither[NonBlankC]
        .leftMap(_ => invalidReq(s"image[$idx] must not be blank"))
        .map(GeminiWireImage.Raw(_))

  private def foldNoulInstructions(instructions: String, ifTrue: Option[String], ifFalse: Option[String]): String =
    val hints = List(
      ifTrue.map(_.trim).filter(_.nonEmpty).map(t => s"True when: $t"),
      ifFalse.map(_.trim).filter(_.nonEmpty).map(f => s"False when: $f")
    ).flatten
    if hints.isEmpty then instructions
    else s"$instructions (${hints.mkString("; ")})"

  private def validateQuestion(
      id: QuestionId,
      spec: QuestionSpec
  ): Either[GeminiCodecError, GeminiWireQuestion] =
    val rawId: String = id
    spec match
      case QuestionSpec.Noul(instructions, trueCriteria, falseCriteria) =>
        instructions
          .refineEither[NonBlankC]
          .leftMap(_ => invalidReq(s"question '$rawId': instructions must not be blank"))
          .flatMap { _ =>
            foldNoulInstructions(instructions, trueCriteria, falseCriteria)
              .refineEither[NonBlankC]
              .leftMap(_ => invalidReq(s"question '$rawId': instructions must not be blank"))
              .map(GeminiWireQuestion.Noul(_))
          }

      case QuestionSpec.Choice(instructions, criteria) =>
        for
          validInstr <- instructions
                          .refineEither[NonBlankC]
                          .leftMap(_ => invalidReq(s"question '$rawId': instructions must not be blank"))
          cCount <- GeminiCriteriaCount
                      .either(criteria.size)
                      .leftMap(e => invalidReq(s"question '$rawId': invalid choice criteria count ${criteria.size}: $e"))
          validCriteriaList <- criteria.toList.traverse { case (rawKey, descOpt) =>
                                 GeminiChoiceKey
                                   .either(rawKey)
                                   .leftMap(e => invalidReq(s"question '$rawId': invalid choice key '$rawKey': $e"))
                                   .map(k => k -> descOpt.filter(_.trim.nonEmpty).getOrElse(k.value))
                               }
          _ <- {
            val keys = validCriteriaList.map(_._1.value)
            val dups = keys.groupBy(identity).collect { case (k, occ) if occ.size > 1 => k }.toList.sorted
            if dups.nonEmpty then Left(invalidReq(s"question '$rawId': duplicate choice keys: ${dups.mkString(", ")}"))
            else Right(())
          }
          nelCriteria <- NonEmptyList
                           .fromList(validCriteriaList)
                           .toRight(invalidReq(s"question '$rawId': choice criteria must be non-empty"))
        yield GeminiWireQuestion.Choice(validInstr, nelCriteria, cCount)

      case QuestionSpec.Score(instructions, levels) =>
        for
          validInstr <- instructions
                          .refineEither[NonBlankC]
                          .leftMap(_ => invalidReq(s"question '$rawId': instructions must not be blank"))
          cCount <- GeminiCriteriaCount
                      .either(levels.size)
                      .leftMap(e => invalidReq(s"question '$rawId': invalid score criteria count ${levels.size}: $e"))
          validLevelsList <- levels.toList.traverse { rawLevel =>
                               rawLevel
                                 .refineEither[NonBlankC]
                                 .leftMap(_ => invalidReq(s"question '$rawId': score level must not be blank"))
                             }
          _ <- {
            val ls   = validLevelsList.map(l => l: String)
            val dups = ls.groupBy(identity).collect { case (l, occ) if occ.size > 1 => l }.toList.sorted
            if dups.nonEmpty then Left(invalidReq(s"question '$rawId': duplicate score levels: ${dups.mkString(", ")}"))
            else Right(())
          }
          nelLevels <- NonEmptyList
                         .fromList(validLevelsList)
                         .toRight(invalidReq(s"question '$rawId': score levels must be non-empty"))
        yield GeminiWireQuestion.Score(validInstr, nelLevels, cCount)

/** Pure, cross-platform Circe wire codec for the Google Gemini Decisions API (`POST /v1beta/decisions`).
  *
  * Never throws on malformed or hostile JSON: every validation or decode failure returns
  * `Left(GeminiCodecError)`.
  */
object GeminiCodec:

  /** Validates a [[DecisionRequest]] against all Gemini Decisions wire limits before HTTP dispatch. */
  def validateRequest(request: DecisionRequest): Either[GeminiCodecError, GeminiWireRequest] =
    GeminiWireRequest.validate(request)

  /** Validates and encodes a [[DecisionRequest]] into wire JSON (`POST /v1beta/decisions`). */
  def encodeValidatedRequest(request: DecisionRequest): Either[GeminiCodecError, (GeminiWireRequest, Json)] =
    validateRequest(request).map(wire => (wire, wire.toJson))

  /** Parses raw JSON text and decodes a [[DecisionReply]] using `wire`'s bijective [[GeminiWireIdCodec]]. */
  def decodeResponseString(wire: GeminiWireRequest, raw: String): Either[GeminiCodecError, DecisionReply] =
    parse(raw) match
      case Left(err)   => Left(GeminiCodecError.InvalidResponse(s"malformed JSON: ${err.message}"))
      case Right(json) => decodeResponse(wire, json)

  /** Parses raw JSON text and decodes a [[DecisionReply]] against `request`. */
  def decodeResponseString(request: DecisionRequest, raw: String): Either[GeminiCodecError, DecisionReply] =
    validateRequest(request).flatMap(wire => decodeResponseString(wire, raw))

  /** Decodes a Gemini Decisions JSON reply against `request`, restoring original [[QuestionId]]s. */
  def decodeResponse(request: DecisionRequest, json: Json): Either[GeminiCodecError, DecisionReply] =
    validateRequest(request).flatMap(wire => decodeResponse(wire, json))

  /** Decodes a Gemini Decisions JSON reply using `wire`'s bijective [[GeminiWireIdCodec]],
    * verifying every requested question is answered with the matching type and valid probability bounds `[0.0, 1.0]`.
    */
  def decodeResponse(wire: GeminiWireRequest, json: Json): Either[GeminiCodecError, DecisionReply] =
    json.asObject match
      case None =>
        Left(GeminiCodecError.InvalidResponse("response root must be a JSON object"))
      case Some(rootObj) =>
        for
          answersObj <- requireObject(rootObj, "answers")
          answers    <- decodeAnswers(wire, answersObj)
          usage      <- decodeUsage(rootObj)
        yield DecisionReply(
          model = wire.modelId.value,
          answers = answers,
          usage = usage,
          latencyMs = None
        )

  private def decodeAnswers(
      wire: GeminiWireRequest,
      answersObj: JsonObject
  ): Either[GeminiCodecError, Map[QuestionId, DecisionAnswer]] =
    // Verify every wire key returned in `answers` belongs to this request's bijective codec.
    val decodedByOrig = answersObj.toList.foldLeft[Either[GeminiCodecError, Map[QuestionId, DecisionAnswer]]](Right(Map.empty)) {
      case (Left(err), _) => Left(err)
      case (Right(acc), (rawKey, answerJson)) =>
        for
          origId <- wire.codec.decodeRaw(rawKey).leftMap(GeminiCodecError.InvalidResponse(_))
          spec <- wire.originalQuestions
                    .get(origId)
                    .toRight(GeminiCodecError.InvalidResponse(s"unexpected question id '${origId: String}'"))
          ans <- decodeSingleAnswer(rawKey, spec, answerJson)
        yield acc.updated(origId, ans)
    }

    // Fail closed if any requested question is missing from the response.
    decodedByOrig.flatMap { decoded =>
      wire.questions.toList.foldLeft[Either[GeminiCodecError, Map[QuestionId, DecisionAnswer]]](Right(decoded)) {
        case (Left(err), _) => Left(err)
        case (Right(acc), (wireId, _)) =>
          wire.codec.decode(wireId) match
            case Some(origId) if acc.contains(origId) => Right(acc)
            case Some(origId) =>
              Left(GeminiCodecError.InvalidResponse(s"missing answer for question '${origId: String}' (wire id '${wireId.value}')"))
            case None =>
              Left(GeminiCodecError.InvalidResponse(s"internal codec mismatch for wire id '${wireId.value}'"))
      }
    }

  private def decodeSingleAnswer(
      wireKey: String,
      spec: QuestionSpec,
      json: Json
  ): Either[GeminiCodecError, DecisionAnswer] =
    json.asObject match
      case None =>
        Left(GeminiCodecError.InvalidResponse(s"answer '$wireKey' must be a JSON object"))
      case Some(obj) =>
        val cursor = json.hcursor
        requireString(cursor.downField("type"), s"answers.$wireKey.type").flatMap { actualType =>
          spec match
            case QuestionSpec.Noul(_, _, _) =>
              if actualType != "noul" then
                Left(GeminiCodecError.InvalidResponse(s"answer '$wireKey' type mismatch: expected 'noul', got '$actualType'"))
              else
                for
                  prob <- requireProbability(obj, "noul", s"answers.$wireKey.noul")
                  _    <- optionalProbability(obj, "confidence", s"answers.$wireKey.confidence")
                yield DecisionAnswer.Noul(prob)

            case QuestionSpec.Choice(_, criteria) =>
              if actualType != "choice" then
                Left(GeminiCodecError.InvalidResponse(s"answer '$wireKey' type mismatch: expected 'choice', got '$actualType'"))
              else
                val allowedKeys = criteria.map(_._1).toSet
                for
                  choice <- requireString(cursor.downField("choice"), s"answers.$wireKey.choice")
                  _ <-
                    if allowedKeys.contains(choice) then Right(())
                    else Left(GeminiCodecError.InvalidResponse(s"unknown choice key '$choice' for answer '$wireKey'"))
                  probsObj <- requireObject(obj, "probabilities", s"answers.$wireKey.probabilities")
                  probs    <- decodeChoiceProbabilities(wireKey, allowedKeys, probsObj)
                  conf     <- requireProbability(obj, "confidence", s"answers.$wireKey.confidence")
                yield DecisionAnswer.Choice(choice, probs, conf)

            case QuestionSpec.Score(_, criteria) =>
              if actualType != "score" then
                Left(GeminiCodecError.InvalidResponse(s"answer '$wireKey' type mismatch: expected 'score', got '$actualType'"))
              else
                val levelCount = criteria.size
                for
                  score    <- requireFiniteDouble(obj, "score", s"answers.$wireKey.score")
                  probsObj <- requireObject(obj, "probabilities", s"answers.$wireKey.probabilities")
                  probs    <- decodeScoreProbabilities(wireKey, levelCount, probsObj)
                  legend   <- decodeScoreLegend(wireKey, criteria, obj)
                  conf     <- requireProbability(obj, "confidence", s"answers.$wireKey.confidence")
                yield DecisionAnswer.Score(score, probs, legend, conf)
        }

  private def decodeChoiceProbabilities(
      wireKey: String,
      allowedKeys: Set[String],
      probsObj: JsonObject
  ): Either[GeminiCodecError, Map[String, Confidence]] =
    probsObj.toList.foldLeft[Either[GeminiCodecError, Map[String, Confidence]]](Right(Map.empty)) {
      case (Left(err), _) => Left(err)
      case (Right(acc), (k, v)) =>
        if !allowedKeys.contains(k) then
          Left(GeminiCodecError.InvalidResponse(s"unknown probability key '$k' for choice answer '$wireKey'"))
        else
          extractProbability(v, s"answers.$wireKey.probabilities.$k").map(p => acc.updated(k, p))
    }

  private def decodeScoreProbabilities(
      wireKey: String,
      levelCount: Int,
      probsObj: JsonObject
  ): Either[GeminiCodecError, Map[Int, Confidence]] =
    probsObj.toList.foldLeft[Either[GeminiCodecError, Map[Int, Confidence]]](Right(Map.empty)) {
      case (Left(err), _) => Left(err)
      case (Right(acc), (k, v)) =>
        parseScoreIndex(k, levelCount, s"answers.$wireKey.probabilities.$k").flatMap { idx =>
          extractProbability(v, s"answers.$wireKey.probabilities.$k").map(p => acc.updated(idx, p))
        }
    }

  private def decodeScoreLegend(
      wireKey: String,
      fallback: Vector[String],
      obj: JsonObject
  ): Either[GeminiCodecError, Vector[String]] =
    obj("legend") match
      case None                => Right(fallback)
      case Some(j) if j.isNull => Right(fallback)
      case Some(j) =>
        j.asObject match
          case None =>
            Left(GeminiCodecError.InvalidResponse(s"field 'answers.$wireKey.legend' must be a JSON object"))
          case Some(legendObj) =>
            legendObj.toList.foldLeft[Either[GeminiCodecError, Vector[String]]](Right(fallback)) {
              case (Left(err), _) => Left(err)
              case (Right(acc), (k, v)) =>
                for
                  idx <- parseScoreIndex(k, fallback.size, s"answers.$wireKey.legend.$k")
                  lbl <- v.asString.toRight(
                           GeminiCodecError.InvalidResponse(s"field 'answers.$wireKey.legend.$k' must be a string")
                         )
                yield acc.updated(idx, lbl)
            }

  private def parseScoreIndex(key: String, levelCount: Int, path: String): Either[GeminiCodecError, Int] =
    if key.isEmpty || !key.forall(_.isDigit) then
      Left(GeminiCodecError.InvalidResponse(s"invalid score index key '$key' at '$path'"))
    else
      key.toIntOption match
        case Some(idx) if idx >= 0 && idx < levelCount && idx.toString == key => Right(idx)
        case _ =>
          Left(GeminiCodecError.InvalidResponse(s"score index '$key' out of range [0, ${levelCount - 1}] at '$path'"))

  private def decodeUsage(rootObj: JsonObject): Either[GeminiCodecError, Option[DecisionUsage]] =
    rootObj("usage") match
      case None                => Right(None)
      case Some(j) if j.isNull => Right(None)
      case Some(j) =>
        j.asObject match
          case None =>
            Left(GeminiCodecError.InvalidResponse("field 'usage' must be a JSON object"))
          case Some(uObj) =>
            for
              rawIn  <- optionalLong(uObj, "total_input_tokens", "usage.total_input_tokens")
              rawOut <- optionalLong(uObj, "total_output_tokens", "usage.total_output_tokens")
              inTok  <- GeminiTokenCount
                          .either(rawIn.getOrElse(0L))
                          .leftMap(e => GeminiCodecError.InvalidResponse(s"invalid 'usage.total_input_tokens': $e"))
              outTok <- GeminiTokenCount
                          .either(rawOut.getOrElse(0L))
                          .leftMap(e => GeminiCodecError.InvalidResponse(s"invalid 'usage.total_output_tokens': $e"))
            yield Some(DecisionUsage(inTok.value, outTok.value, None))

  private def requireString(cursor: ACursor, path: String): Either[GeminiCodecError, String] =
    cursor.focus match
      case None => Left(GeminiCodecError.InvalidResponse(s"missing required string field '$path'"))
      case Some(j) =>
        j.asString.toRight(GeminiCodecError.InvalidResponse(s"field '$path' must be a string"))

  private def requireObject(obj: JsonObject, key: String, path: String = ""): Either[GeminiCodecError, JsonObject] =
    val label = if path.isEmpty then key else path
    obj(key) match
      case None => Left(GeminiCodecError.InvalidResponse(s"missing required object field '$label'"))
      case Some(j) =>
        j.asObject.toRight(GeminiCodecError.InvalidResponse(s"field '$label' must be a JSON object"))

  private def optionalLong(obj: JsonObject, key: String, path: String): Either[GeminiCodecError, Option[Long]] =
    obj(key) match
      case None                => Right(None)
      case Some(j) if j.isNull => Right(None)
      case Some(j) =>
        j.asNumber.flatMap(_.toLong) match
          case Some(l) => Right(Some(l))
          case None    => Left(GeminiCodecError.InvalidResponse(s"field '$path' must be an integer"))

  private def requireFiniteDouble(obj: JsonObject, key: String, path: String): Either[GeminiCodecError, Double] =
    obj(key) match
      case None    => Left(GeminiCodecError.InvalidResponse(s"missing required number field '$path'"))
      case Some(j) => extractFiniteDouble(j, path)

  private def extractFiniteDouble(json: Json, path: String): Either[GeminiCodecError, Double] =
    json.asNumber match
      case None => Left(GeminiCodecError.InvalidResponse(s"field '$path' must be a finite number"))
      case Some(num) =>
        val d = num.toDouble
        if d.isFinite then Right(d)
        else Left(GeminiCodecError.InvalidResponse(s"field '$path' must be finite, got $d"))

  private def requireProbability(obj: JsonObject, key: String, path: String): Either[GeminiCodecError, Confidence] =
    obj(key) match
      case None    => Left(GeminiCodecError.InvalidResponse(s"missing required probability field '$path'"))
      case Some(j) => extractProbability(j, path)

  private def optionalProbability(
      obj: JsonObject,
      key: String,
      path: String
  ): Either[GeminiCodecError, Option[Confidence]] =
    obj(key) match
      case None                => Right(None)
      case Some(j) if j.isNull => Right(None)
      case Some(j)             => extractProbability(j, path).map(Some(_))

  private def extractProbability(json: Json, path: String): Either[GeminiCodecError, Confidence] =
    extractFiniteDouble(json, path).flatMap { d =>
      Confidence
        .clampWithinEpsilon(d)
        .leftMap(err => GeminiCodecError.InvalidResponse(s"invalid probability at '$path': $err"))
    }
