package ironmcp.skills

import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.*
import ironmcp.protocol.*

/** On-demand provider for a dynamic skill (`resources: "dynamic"`).
  *
  * Unlike static skills loaded by [[SkillCatalog.load]], a dynamic skill's
  * content is generated on demand so stable digests cannot be published.
  * Construct instances with [[DynamicSkill.apply]] or [[DynamicSkill.simple]]
  * so publication paths and required frontmatter fields are validated up front.
  */
final class DynamicSkill[F[_]] private (
    val skill: Skill,
    val rootUri: Uri,
    readFileFn: (Uri, String) => F[Option[ResourceContents]],
    readDirectoryFn: (Uri, String) => F[Option[List[Resource]]]
):
  /** Resolves `SKILL.md` or a supporting file within this skill.
    * `relativePath` is already validated against path traversal.
    */
  def readFile(uri: Uri, relativePath: String): F[Option[ResourceContents]] =
    readFileFn(uri, relativePath)

  /** Lists the direct children of a directory within this skill.
    * `relativeDir` is `""` for the skill root (`skill://<path>`) or a validated
    * relative subdirectory path (e.g. `"templates"`). Return `None` when the
    * URI does not exist or is not a directory.
    */
  def readDirectory(uri: Uri, relativeDir: String): F[Option[List[Resource]]] =
    readDirectoryFn(uri, relativeDir)

object DynamicSkill:
  /** Creates a dynamic skill (`resources: "dynamic"`) at `skill://<path>/SKILL.md`.
    *
    * Validates `path`, `frontmatter("name")` (must equal the final segment of
    * `path` and match Agent Skills naming rules), and `frontmatter("description")`.
    */
  def apply[F[_]](
      path: String,
      frontmatter: JsonObject,
      readFile: (Uri, String) => F[Option[ResourceContents]],
      readDirectory: (Uri, String) => F[Option[List[Resource]]],
      meta: Option[MetaObject] = None
  ): DynamicSkill[F] =
    SkillCatalog.validateSkillMetadata(path, frontmatter)
    val root: Uri  = s"skill://$path".assume
    val entry: Uri = s"skill://$path/SKILL.md".assume
    new DynamicSkill(
      skill = Skill(entry, frontmatter, SkillResources.Dynamic, meta),
      rootUri = root,
      readFileFn = readFile,
      readDirectoryFn = readDirectory
    )

  /** Convenience constructor deriving `frontmatter.name` from the final segment
    * of `path` and populating `frontmatter.description`.
    */
  def simple[F[_]](
      path: String,
      description: String,
      readFile: (Uri, String) => F[Option[ResourceContents]],
      readDirectory: (Uri, String) => F[Option[List[Resource]]],
      extraFrontmatter: JsonObject = JsonObject.empty,
      meta: Option[MetaObject] = None
  ): DynamicSkill[F] =
    require(SkillCatalog.validPath(path), s"Invalid skill path: $path")
    val name = path.split("/").last
    val frontmatter = extraFrontmatter
      .add("name", Json.fromString(name))
      .add("description", Json.fromString(description))
    apply(path, frontmatter, readFile, readDirectory, meta)
