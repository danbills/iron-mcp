package ironmcp.skills

import io.circe.{Json, JsonObject}
import ironmcp.client.McpClient
import ironmcp.protocol.*

final class SkillsClient[F[_]](client: McpClient[F]):
  def list(cursor: Option[Cursor] = None): F[ListSkillsResult] =
    client.request(McpSkills.listMethod, JsonObject.fromIterable(cursor.map(value => "cursor" -> Json.fromString(value)).toList))

  def get(uri: Uri): F[GetSkillResult] =
    client.request(McpSkills.getMethod, JsonObject("uri" -> Json.fromString(uri)))

  def readResourceDirectory(uri: Uri, cursor: Option[Cursor] = None): F[ReadResourceDirectoryResult] =
    val params = JsonObject.fromIterable(
      ("uri" -> Json.fromString(uri)) :: cursor.map(value => "cursor" -> Json.fromString(value)).toList
    )
    client.request(McpSkills.directoryReadMethod, params)

object SkillsClient:
  def supported(discovery: DiscoverResult): Boolean =
    discovery.capabilities.extensions.exists(_.contains(McpSkills.extensionId))

  def directoryReadSupported(discovery: DiscoverResult): Boolean =
    discovery.capabilities.extensions
      .flatMap(_.get(McpSkills.extensionId))
      .flatMap(obj => Json.fromJsonObject(obj).as[SkillsCapabilities].toOption)
      .exists(_.directoryRead.contains(true))
