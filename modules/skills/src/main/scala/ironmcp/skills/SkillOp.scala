package ironmcp.skills

import io.circe.{Decoder, Encoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.*

/** Extension capability settings published under `io.modelcontextprotocol/skills`. */
final case class SkillsCapabilities(
    directoryRead: Option[Boolean] = None
) derives WireCodec

final case class SkillResource(uri: Uri, digest: String, size: Long) derives WireCodec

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
final case class Skill(
    uri: Uri,
    frontmatter: JsonObject,
    resources: SkillResources,
    _meta: Option[MetaObject] = None
) derives WireCodec

final case class ListSkillsParams(
    _meta: RequestMeta,
    cursor: Option[Cursor] = None
) derives WireCodec

final case class ListSkillsResult(
    skills: List[Skill],
    ttlMs: CacheTtlMs,
    cacheScope: CacheScope,
    nextCursor: Option[Cursor] = None,
    resultType: ResultType = ResultType.Complete,
    _meta: Option[ResultMeta] = None
) derives WireCodec

final case class GetSkillParams(
    uri: Uri,
    _meta: RequestMeta
) derives WireCodec

final case class GetSkillResult(
    skill: Skill,
    ttlMs: CacheTtlMs,
    cacheScope: CacheScope,
    resultType: ResultType = ResultType.Complete,
    _meta: Option[ResultMeta] = None
) derives WireCodec

final case class ReadResourceDirectoryParams(
    uri: Uri,
    _meta: RequestMeta,
    cursor: Option[Cursor] = None
) derives WireCodec

final case class ReadResourceDirectoryResult(
    resources: List[Resource],
    ttlMs: CacheTtlMs,
    cacheScope: CacheScope,
    nextCursor: Option[Cursor] = None,
    resultType: ResultType = ResultType.Complete,
    _meta: Option[ResultMeta] = None
) derives WireCodec

enum SkillOp[A]:
  case ListPage(cursor: Option[Cursor]) extends SkillOp[Either[JsonRpcError, ListSkillsResult]]
  case Get(uri: Uri) extends SkillOp[Option[Skill]]
  case ReadFile(uri: Uri) extends SkillOp[Option[ResourceContents]]
  case ReadDirectory(uri: Uri, cursor: Option[Cursor]) extends SkillOp[Either[JsonRpcError, ReadResourceDirectoryResult]]
