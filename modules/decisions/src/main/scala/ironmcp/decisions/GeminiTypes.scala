package ironmcp
package decisions

import io.circe.{Decoder, Encoder}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import ironmcp.server.HmacSha256

import java.nio.charset.StandardCharsets.UTF_8

/** Non-blank string constraint avoiding Iron's `Blank` (which triggers Scala 3.10's deprecated `charWrapper`). */
type NonBlankC = Match["(?s).*\\S.*"] DescribedAs "non-blank string"

/** Wire-safe Gemini Decisions question identifier (`[A-Za-z0-9_-]`, 1..64 chars; rejects `.` and whitespace at compile time). */
type GeminiQuestionIdC =
  Match["^[A-Za-z0-9_-]{1,64}$"] DescribedAs "Gemini Decisions question id ([A-Za-z0-9_-], 1..64 chars)"
type GeminiQuestionId = GeminiQuestionId.T

object GeminiQuestionId extends RefinedType[String, GeminiQuestionIdC]:
  def fromQuestionId(id: QuestionId): Either[String, GeminiQuestionId] =
    either(id: String)

  given Encoder[GeminiQuestionId] = Encoder.encodeString.contramap(_.value)
  given Decoder[GeminiQuestionId] = Decoder.decodeString.emap(either)

  extension (id: GeminiQuestionId)
    def toQuestionId: QuestionId = id.value.assume[QuestionIdC]

/** Validated Gemini Decisions model identifier (`[A-Za-z0-9._:/-]`, 1..128 chars). */
type GeminiModelIdC = Match["^[A-Za-z0-9._:/-]{1,128}$"] DescribedAs "Gemini Decisions model id"
type GeminiModelId  = GeminiModelId.T

object GeminiModelId extends RefinedType[String, GeminiModelIdC]:
  given Encoder[GeminiModelId] = Encoder.encodeString.contramap(_.value)
  given Decoder[GeminiModelId] = Decoder.decodeString.emap(either)

/** Validated Gemini Decisions question count per request (`1..1000`). */
type GeminiQuestionCountC = Interval.Closed[1, 1000] DescribedAs "Gemini Decisions question count (1..1000)"
type GeminiQuestionCount  = GeminiQuestionCount.T

object GeminiQuestionCount extends RefinedType[Int, GeminiQuestionCountC]

/** Validated Gemini Decisions choice or score criteria count (`2..255`). */
type GeminiCriteriaCountC = Interval.Closed[2, 255] DescribedAs "Gemini Decisions choice/score criteria count (2..255)"
type GeminiCriteriaCount  = GeminiCriteriaCount.T

object GeminiCriteriaCount extends RefinedType[Int, GeminiCriteriaCountC]

/** Validated non-blank choice option key for Gemini Decisions (`1..128` chars, no leading whitespace or newlines). */
type GeminiChoiceKeyC = Match["^\\S.{0,127}$"] DescribedAs "non-blank Gemini choice key (1..128 chars)"
type GeminiChoiceKey  = GeminiChoiceKey.T

object GeminiChoiceKey extends RefinedType[String, GeminiChoiceKeyC]

/** Validated MIME type for Gemini Decisions multimodal image inputs. */
type GeminiMimeTypeC = Match["^[A-Za-z0-9.+_-]+/[A-Za-z0-9.+_-]+$"] DescribedAs "MIME type"
type GeminiMimeType  = GeminiMimeType.T

object GeminiMimeType extends RefinedType[String, GeminiMimeTypeC]

/** Non-negative token count reported in Gemini Decisions usage blocks. */
type GeminiTokenCountC = GreaterEqual[0L] DescribedAs "non-negative token count"
type GeminiTokenCount  = GeminiTokenCount.T

object GeminiTokenCount extends RefinedType[Long, GeminiTokenCountC]

/** A non-blank Gemini API key whose `toString` is always redacted to prevent secret leaks.
  *
  * Deliberately defines a Circe `Decoder` only (no `Encoder`) so keys cannot be accidentally
  * serialized into structured logs or payloads.
  */
final class GeminiApiKey private (val refined: String :| NonBlankC):
  def reveal: String = refined

  /** Replaces every occurrence of this secret in `text` with `"<redacted>"`. */
  def redact(text: String): String =
    val raw = reveal
    if raw.nonEmpty && text.contains(raw) then text.replace(raw, "<redacted>")
    else text

  override def toString: String = "GeminiApiKey(<redacted>)"

  override def equals(other: Any): Boolean = other match
    case that: GeminiApiKey =>
      HmacSha256.constantTimeEquals(this.reveal.getBytes(UTF_8), that.reveal.getBytes(UTF_8))
    case _ => false

  override def hashCode(): Int = reveal.hashCode

object GeminiApiKey:
  def apply(value: String :| NonBlankC): GeminiApiKey =
    new GeminiApiKey(value)

  def either(raw: String): Either[String, GeminiApiKey] =
    if raw == null then Left("Gemini API key must not be null")
    else raw.trim.refineEither[NonBlankC].map(new GeminiApiKey(_))

  def option(raw: String): Option[GeminiApiKey] =
    either(raw).toOption

  def fromEnv(env: Map[String, String] = sys.env, name: String = "GEMINI_API_KEY"): Either[String, GeminiApiKey] =
    env.get(name) match
      case None      => Left(s"Missing environment variable $name")
      case Some(raw) => either(raw).left.map(err => s"Invalid $name: $err")

  given Decoder[GeminiApiKey] =
    Decoder.decodeString.emap(either)

/** Validated HTTP(S) base URL for the Gemini Decisions API (no leading, trailing, or embedded whitespace). */
type GeminiBaseUrlC = Match["^https?://\\S+$"] DescribedAs "HTTP(S) base URL with no whitespace"
opaque type GeminiBaseUrl = String :| GeminiBaseUrlC

object GeminiBaseUrl:
  val Default: GeminiBaseUrl =
    apply("https://generativelanguage.googleapis.com/v1beta/decisions")

  def apply(value: String :| GeminiBaseUrlC): GeminiBaseUrl = value

  def either(raw: String): Either[String, GeminiBaseUrl] =
    if raw == null then Left("Gemini base URL must not be null")
    else raw.refineEither[GeminiBaseUrlC]

  def option(raw: String): Option[GeminiBaseUrl] =
    either(raw).toOption

  given Encoder[GeminiBaseUrl] = Encoder.encodeString.contramap(_.value)
  given Decoder[GeminiBaseUrl] = Decoder.decodeString.emap(either)

  extension (url: GeminiBaseUrl)
    def value: String = url
