package ironmcp.skills

import io.circe.{Codec, Decoder, Encoder, Json, JsonObject}
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEncoder}
import io.circe.syntax.*
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.*
import scala.deriving.Mirror

private[skills] val skillsCodecConfig: Configuration = Configuration.default.withDefaults

private[skills] inline def skillsCodec[A](using Mirror.ProductOf[A]): Codec.AsObject[A] =
  Codec.AsObject.from(
    ConfiguredDecoder.derived[A](using skillsCodecConfig),
    ConfiguredEncoder.derived[A](using skillsCodecConfig).mapJsonObject(_.filter(!_._2.isNull))
  )

final case class SkillResource(uri: Uri, digest: String, size: Long)

object SkillResource:
  given Codec.AsObject[SkillResource] = skillsCodec[SkillResource]

enum SkillResources:
  case Static(files: List[SkillResource])
  case Dynamic

object SkillResources:
  given Decoder[SkillResources] = Decoder.instance { cursor =>
    if cursor.value.asString.contains("dynamic") then Right(Dynamic)
    else cursor.as[List[SkillResource]].map(Static(_))
  }

  given Encoder[SkillResources] = Encoder.instance {
    case Static(files) => files.asJson
    case Dynamic => Json.fromString("dynamic")
  }

/** Skill manifest. Frontmatter retains extension and author-defined keys. */
final case class Skill(uri: Uri, frontmatter: JsonObject, resources: SkillResources, _meta: Option[MetaObject] = None)

object Skill:
  given Codec.AsObject[Skill] = skillsCodec[Skill]

final case class ListSkillsResult(
    skills: List[Skill],
    ttlMs: CacheTtlMs,
    cacheScope: CacheScope,
    nextCursor: Option[Cursor] = None,
    resultType: ResultType = ResultType.Complete
)

object ListSkillsResult:
  given Codec.AsObject[ListSkillsResult] = skillsCodec[ListSkillsResult]

final case class GetSkillResult(
    skill: Skill,
    ttlMs: CacheTtlMs,
    cacheScope: CacheScope,
    resultType: ResultType = ResultType.Complete
)

object GetSkillResult:
  given Codec.AsObject[GetSkillResult] = skillsCodec[GetSkillResult]

enum SkillOp[A]:
  case ListPage(cursor: Option[Cursor]) extends SkillOp[Either[JsonRpcError, ListSkillsResult]]
  case Get(uri: Uri) extends SkillOp[Option[Skill]]
  case ReadFile(uri: Uri) extends SkillOp[Option[ResourceContents]]
