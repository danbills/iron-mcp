package ironmcp.skills

import io.circe.{Json, JsonObject}
import ironmcp.client.McpClient
import ironmcp.protocol.*

final class SkillsClient[F[_]](client: McpClient[F]):
  def list(cursor: Option[Cursor] = None): F[ListSkillsResult] =
    client.request(McpSkills.listMethod, JsonObject.fromIterable(cursor.map(value => "cursor" -> Json.fromString(value)).toList))

  def get(uri: Uri): F[GetSkillResult] =
    client.request(McpSkills.getMethod, JsonObject("uri" -> Json.fromString(uri)))

object SkillsClient:
  def supported(discovery: DiscoverResult): Boolean =
    discovery.capabilities.extensions.exists(_.contains(McpSkills.extensionId))
