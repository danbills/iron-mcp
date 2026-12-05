package ironmcp.skills

import io.circe.{Codec, Decoder, Encoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.*

final case class SkillResource(uri: Uri, digest: String, size: Long) derives Codec.AsObject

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
    derives Codec.AsObject

final case class ListSkillsResult(
    skills: List[Skill],
    ttlMs: CacheTtlMs,
    cacheScope: CacheScope,
    nextCursor: Option[Cursor] = None,
    resultType: ResultType = ResultType.Complete
) derives Codec.AsObject

final case class GetSkillResult(
    skill: Skill,
    ttlMs: CacheTtlMs,
    cacheScope: CacheScope,
    resultType: ResultType = ResultType.Complete
) derives Codec.AsObject

enum SkillOp[A]:
  case ListPage(cursor: Option[Cursor]) extends SkillOp[Either[JsonRpcError, ListSkillsResult]]
  case Get(uri: Uri) extends SkillOp[Option[Skill]]
  case ReadFile(uri: Uri) extends SkillOp[Option[ResourceContents]]
