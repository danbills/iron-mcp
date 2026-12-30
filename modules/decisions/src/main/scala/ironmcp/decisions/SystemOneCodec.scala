package ironmcp
package decisions

import io.circe.{ACursor, Json, JsonObject}
import io.circe.parser.parse

/** Pure Circe wire codec for the Strands Decider System-1 protocol
  * (`POST /v1/systemone` and `GET /health`).
  *
  * Never throws on malformed or hostile JSON: every decode failure returns
  * `Left(DecisionError.InvalidResponse(...))`.
  */
object SystemOneCodec:

  /** Encodes a [[DecisionRequest]] into wire JSON.
    *
    * Always emits `"reuse_state"` (boolean, default `true`), supports either
    * string or arbitrary JSON `state`, and emits `"images"` when non-empty.
    */
  def encodeRequest(request: DecisionRequest): Json =
    val questionsObj = JsonObject.fromIterable(
      request.questions.iterator.map { case (qid, spec) =>
        (qid: String) -> encodeQuestionSpec(spec)
      }.toSeq
    )
    val fields = List.newBuilder[(String, Json)]
    fields += ("model"     -> Json.fromString(request.model))
    fields += ("state"     -> request.state)
    fields += ("questions" -> Json.fromJsonObject(questionsObj))
    if request.images.nonEmpty then
      fields += ("images" -> Json.fromValues(request.images.map(Json.fromString)))
    fields += ("reuse_state" -> Json.fromBoolean(request.reuseState))
    Json.fromJsonObject(JsonObject.fromIterable(fields.result()))

  def encodeQuestionSpec(spec: QuestionSpec): Json =
    spec match
      case QuestionSpec.Noul(instructions, trueCriteria, falseCriteria) =>
        val base = List.newBuilder[(String, Json)]
        base += ("type"         -> Json.fromString("noul"))
        base += ("instructions" -> Json.fromString(instructions))
        if trueCriteria.isDefined || falseCriteria.isDefined then
          val crit = List.newBuilder[(String, Json)]
          trueCriteria.foreach(t => crit += ("true" -> Json.fromString(t)))
          falseCriteria.foreach(f => crit += ("false" -> Json.fromString(f)))
          base += ("criteria" -> Json.fromJsonObject(JsonObject.fromIterable(crit.result())))
        Json.fromJsonObject(JsonObject.fromIterable(base.result()))

      case QuestionSpec.Choice(instructions, criteria) =>
        val critObj = JsonObject.fromIterable(
          criteria.map { case (k, desc) => k -> desc.fold(Json.Null)(Json.fromString) }
        )
        Json.obj(
          "type"         -> Json.fromString("choice"),
          "instructions" -> Json.fromString(instructions),
          "criteria"     -> Json.fromJsonObject(critObj)
        )

      case QuestionSpec.Score(instructions, criteria) =>
        Json.obj(
          "type"         -> Json.fromString("score"),
          "instructions" -> Json.fromString(instructions),
          "criteria"     -> Json.fromValues(criteria.map(Json.fromString))
        )

  /** Parses raw JSON text and decodes a [[DecisionReply]] against `request`. */
  def decodeResponseString(request: DecisionRequest, raw: String): Either[DecisionError, DecisionReply] =
    parse(raw) match
      case Left(err)   => Left(DecisionError.InvalidResponse(s"Malformed JSON response: ${err.message}"))
      case Right(json) => decodeResponse(request, json)

  /** Decodes a wire JSON response against `request`, validating every question's
    * answer type, clamping probabilities within `[-1e-6, 1 + 1e-6]` to `[0, 1]`,
    * and rejecting NaN/Inf/out-of-range/unknown-key/missing answers cleanly.
    */
  def decodeResponse(request: DecisionRequest, json: Json): Either[DecisionError, DecisionReply] =
    json.asObject match
      case None =>
        Left(DecisionError.InvalidResponse("Response root must be a JSON object"))
      case Some(rootObj) =>
        val cursor = json.hcursor
        for
          model   <- requireString(cursor.downField("model"), "model")
          ansObj  <- requireObject(rootObj, "answers")
          answers <- decodeAnswers(request, ansObj)
          usage   <- decodeOptionalUsage(rootObj)
          latency <- decodeOptionalLatency(rootObj)
        yield DecisionReply(model = model, answers = answers, usage = usage, latencyMs = latency)

  /** Parses raw JSON text from `GET /health`. */
  def decodeHealthString(raw: String): Either[DecisionError, DeciderHealth] =
    parse(raw) match
      case Left(err)   => Left(DecisionError.InvalidResponse(s"Malformed JSON health response: ${err.message}"))
      case Right(json) => decodeHealth(json)

  /** Decodes `GET /health` JSON: `{"status": str, "model"?: str, "vision"?: bool}`. */
  def decodeHealth(json: Json): Either[DecisionError, DeciderHealth] =
    json.asObject match
      case None =>
        Left(DecisionError.InvalidResponse("Health response root must be a JSON object"))
      case Some(rootObj) =>
        for
          status <- requireString(json.hcursor.downField("status"), "status")
          model  <- optionalString(rootObj, "model")
          vision <- optionalBoolean(rootObj, "vision")
        yield DeciderHealth(status = status, model = model, vision = vision)

  private def decodeAnswers(
      request: DecisionRequest,
      ansObj: JsonObject
  ): Either[DecisionError, Map[QuestionId, DecisionAnswer]] =
    request.questions.foldLeft[Either[DecisionError, Map[QuestionId, DecisionAnswer]]](Right(Map.empty)) {
      case (Left(err), _) => Left(err)
      case (Right(acc), (qid, spec)) =>
        val key = qid: String
        ansObj(key) match
          case None =>
            Left(DecisionError.InvalidResponse(s"Missing answer for question '$key'"))
          case Some(ansJson) =>
            decodeSingleAnswer(key, spec, ansJson).map(ans => acc.updated(qid, ans))
    }

  private def decodeSingleAnswer(
      qid: String,
      spec: QuestionSpec,
      json: Json
  ): Either[DecisionError, DecisionAnswer] =
    json.asObject match
      case None =>
        Left(DecisionError.InvalidResponse(s"Answer for '$qid' must be a JSON object"))
      case Some(obj) =>
        val c = json.hcursor
        requireString(c.downField("type"), s"answers.$qid.type").flatMap { actualType =>
          spec match
            case QuestionSpec.Noul(_, _, _) =>
              if actualType != "noul" then
                Left(DecisionError.InvalidResponse(s"Answer type mismatch for '$qid': expected 'noul', got '$actualType'"))
              else
                requireProbability(obj, "noul", s"answers.$qid.noul").map(DecisionAnswer.Noul(_))

            case QuestionSpec.Choice(_, criteria) =>
              if actualType != "choice" then
                Left(DecisionError.InvalidResponse(s"Answer type mismatch for '$qid': expected 'choice', got '$actualType'"))
              else
                val allowedKeys = criteria.map(_._1).toSet
                for
                  choice <- requireString(c.downField("choice"), s"answers.$qid.choice")
                  _ <-
                    if allowedKeys.contains(choice) then Right(())
                    else Left(DecisionError.InvalidResponse(s"Unknown choice key '$choice' for question '$qid'"))
                  probsObj <- requireObject(obj, "probabilities", s"answers.$qid.probabilities")
                  probs    <- decodeChoiceProbabilities(qid, allowedKeys, probsObj)
                  conf     <- requireProbability(obj, "confidence", s"answers.$qid.confidence")
                yield DecisionAnswer.Choice(choice, probs, conf)

            case QuestionSpec.Score(_, criteria) =>
              if actualType != "score" then
                Left(DecisionError.InvalidResponse(s"Answer type mismatch for '$qid': expected 'score', got '$actualType'"))
              else
                val levelCount = criteria.size
                for
                  score    <- requireFiniteDouble(obj, "score", s"answers.$qid.score")
                  probsObj <- requireObject(obj, "probabilities", s"answers.$qid.probabilities")
                  probs    <- decodeScoreProbabilities(qid, levelCount, probsObj)
                  legend   <- decodeScoreLegend(qid, criteria, obj)
                  conf     <- requireProbability(obj, "confidence", s"answers.$qid.confidence")
                yield DecisionAnswer.Score(score, probs, legend, conf)
        }

  private def decodeChoiceProbabilities(
      qid: String,
      allowedKeys: Set[String],
      probsObj: JsonObject
  ): Either[DecisionError, Map[String, Confidence]] =
    probsObj.toList.foldLeft[Either[DecisionError, Map[String, Confidence]]](Right(Map.empty)) {
      case (Left(err), _) => Left(err)
      case (Right(acc), (k, v)) =>
        if !allowedKeys.contains(k) then
          Left(DecisionError.InvalidResponse(s"Unknown probability key '$k' for choice question '$qid'"))
        else
          extractProbability(v, s"answers.$qid.probabilities.$k").map(p => acc.updated(k, p))
    }

  private def decodeScoreProbabilities(
      qid: String,
      levelCount: Int,
      probsObj: JsonObject
  ): Either[DecisionError, Map[Int, Confidence]] =
    probsObj.toList.foldLeft[Either[DecisionError, Map[Int, Confidence]]](Right(Map.empty)) {
      case (Left(err), _) => Left(err)
      case (Right(acc), (k, v)) =>
        parseScoreIndex(k, levelCount, s"answers.$qid.probabilities.$k").flatMap { idx =>
          extractProbability(v, s"answers.$qid.probabilities.$k").map(p => acc.updated(idx, p))
        }
    }

  private def decodeScoreLegend(
      qid: String,
      fallback: Vector[String],
      obj: JsonObject
  ): Either[DecisionError, Vector[String]] =
    obj("legend") match
      case None                  => Right(fallback)
      case Some(j) if j.isNull   => Right(fallback)
      case Some(j) =>
        j.asObject match
          case None =>
            Left(DecisionError.InvalidResponse(s"Field 'answers.$qid.legend' must be a JSON object"))
          case Some(legendObj) =>
            legendObj.toList.foldLeft[Either[DecisionError, Vector[String]]](Right(fallback)) {
              case (Left(err), _) => Left(err)
              case (Right(acc), (k, v)) =>
                for
                  idx <- parseScoreIndex(k, fallback.size, s"answers.$qid.legend.$k")
                  lbl <- v.asString.toRight(
                    DecisionError.InvalidResponse(s"Field 'answers.$qid.legend.$k' must be a string")
                  )
                yield acc.updated(idx, lbl)
            }

  private def parseScoreIndex(key: String, levelCount: Int, path: String): Either[DecisionError, Int] =
    if key.isEmpty || !key.forall(_.isDigit) then
      Left(DecisionError.InvalidResponse(s"Invalid score index key '$key' at '$path'"))
    else
      key.toIntOption match
        case Some(idx) if idx >= 0 && idx < levelCount && idx.toString == key => Right(idx)
        case _ =>
          Left(DecisionError.InvalidResponse(s"Score index '$key' out of range [0, ${levelCount - 1}] at '$path'"))

  private def decodeOptionalUsage(rootObj: JsonObject): Either[DecisionError, Option[DecisionUsage]] =
    rootObj("usage") match
      case None                => Right(None)
      case Some(j) if j.isNull => Right(None)
      case Some(j) =>
        j.asObject match
          case None => Left(DecisionError.InvalidResponse("Field 'usage' must be a JSON object"))
          case Some(uObj) =>
            for
              inTokens  <- requireLong(uObj, "input_tokens", "usage.input_tokens")
              outTokens <- requireLong(uObj, "output_tokens", "usage.output_tokens")
              cached    <- optionalLong(uObj, "cached_input_tokens", "usage.cached_input_tokens")
            yield Some(DecisionUsage(inTokens, outTokens, cached))

  private def decodeOptionalLatency(rootObj: JsonObject): Either[DecisionError, Option[Double]] =
    rootObj("latency_ms") match
      case None                => Right(None)
      case Some(j) if j.isNull => Right(None)
      case Some(j)             => extractFiniteDouble(j, "latency_ms").map(Some(_))

  private def requireString(cursor: ACursor, path: String): Either[DecisionError, String] =
    cursor.focus match
      case None => Left(DecisionError.InvalidResponse(s"Missing required string field '$path'"))
      case Some(j) =>
        j.asString.toRight(DecisionError.InvalidResponse(s"Field '$path' must be a string"))

  private def optionalString(obj: JsonObject, key: String): Either[DecisionError, Option[String]] =
    obj(key) match
      case None                => Right(None)
      case Some(j) if j.isNull => Right(None)
      case Some(j) =>
        j.asString match
          case Some(s) => Right(Some(s))
          case None    => Left(DecisionError.InvalidResponse(s"Field '$key' must be a string"))

  private def optionalBoolean(obj: JsonObject, key: String): Either[DecisionError, Option[Boolean]] =
    obj(key) match
      case None                => Right(None)
      case Some(j) if j.isNull => Right(None)
      case Some(j) =>
        j.asBoolean match
          case Some(b) => Right(Some(b))
          case None    => Left(DecisionError.InvalidResponse(s"Field '$key' must be a boolean"))

  private def requireObject(obj: JsonObject, key: String, path: String = ""): Either[DecisionError, JsonObject] =
    val label = if path.isEmpty then key else path
    obj(key) match
      case None => Left(DecisionError.InvalidResponse(s"Missing required object field '$label'"))
      case Some(j) =>
        j.asObject.toRight(DecisionError.InvalidResponse(s"Field '$label' must be a JSON object"))

  private def requireLong(obj: JsonObject, key: String, path: String): Either[DecisionError, Long] =
    obj(key) match
      case None => Left(DecisionError.InvalidResponse(s"Missing required integer field '$path'"))
      case Some(j) =>
        j.asNumber.flatMap(_.toLong).toRight(DecisionError.InvalidResponse(s"Field '$path' must be an integer"))

  private def optionalLong(obj: JsonObject, key: String, path: String): Either[DecisionError, Option[Long]] =
    obj(key) match
      case None                => Right(None)
      case Some(j) if j.isNull => Right(None)
      case Some(j) =>
        j.asNumber.flatMap(_.toLong) match
          case Some(l) => Right(Some(l))
          case None    => Left(DecisionError.InvalidResponse(s"Field '$path' must be an integer"))

  private def requireFiniteDouble(obj: JsonObject, key: String, path: String): Either[DecisionError, Double] =
    obj(key) match
      case None    => Left(DecisionError.InvalidResponse(s"Missing required number field '$path'"))
      case Some(j) => extractFiniteDouble(j, path)

  private def extractFiniteDouble(json: Json, path: String): Either[DecisionError, Double] =
    json.asNumber match
      case None => Left(DecisionError.InvalidResponse(s"Field '$path' must be a finite number"))
      case Some(num) =>
        val d = num.toDouble
        if d.isNaN || d.isInfinite then Left(DecisionError.InvalidResponse(s"Field '$path' must be finite, got $d"))
        else Right(d)

  private def requireProbability(obj: JsonObject, key: String, path: String): Either[DecisionError, Confidence] =
    obj(key) match
      case None    => Left(DecisionError.InvalidResponse(s"Missing required probability field '$path'"))
      case Some(j) => extractProbability(j, path)

  private def extractProbability(json: Json, path: String): Either[DecisionError, Confidence] =
    extractFiniteDouble(json, path).flatMap { d =>
      Confidence
        .clampWithinEpsilon(d)
        .left
        .map(err => DecisionError.InvalidResponse(s"Invalid probability at '$path': $err"))
    }
