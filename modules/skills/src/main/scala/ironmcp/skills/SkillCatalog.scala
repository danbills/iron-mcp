package ironmcp.skills

import cats.{Applicative, ~>}
import cats.effect.Sync
import io.circe.JsonObject
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.HmacSha256

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path}
import java.util.Base64
import scala.jdk.CollectionConverters.*
import scala.util.Using

final class SkillCatalog private (
    entries: List[SkillCatalog.StaticSkill],
    files: Map[Uri, ResourceContents]
):
  def interpreter[F[_]](using Applicative[F]): SkillOp ~> F =
    scoped(_ => true, Nil)

  /** A manifest is visible only if every file in it is accessible. */
  def forCaller[F[_]](allows: Uri => Boolean)(using Applicative[F]): SkillOp ~> F =
    scoped(allows, Nil)

  /** Combines this static catalog with one or more dynamic skills (`resources: "dynamic"`). */
  def interpreterWith[F[_]](dynamic: DynamicSkill[F]*)(using Applicative[F]): SkillOp ~> F =
    scoped(_ => true, dynamic.toList)

  /** Caller-scoped interpreter combining this static catalog with dynamic skills.
    *
    * A static skill manifest is visible only if every file in it is allowed.
    * A dynamic skill manifest is visible when its `SKILL.md` URI is allowed;
    * individual dynamic file reads and directory entries are also filtered by `allows`.
    */
  def forCallerWith[F[_]](allows: Uri => Boolean, dynamic: DynamicSkill[F]*)(using Applicative[F]): SkillOp ~> F =
    scoped(allows, dynamic.toList)

  private def cursorOf(uri: Uri): Cursor =
    Base64.getUrlEncoder.withoutPadding().encodeToString(uri.getBytes(UTF_8)).assume

  private def paginateDirectory(
      children: Vector[Resource],
      cursor: Option[Cursor]
  ): Either[JsonRpcError, ReadResourceDirectoryResult] =
    val offset = cursor.fold(Option(0))(value =>
      children.indexWhere(resource => cursorOf(resource.uri) == value) match
        case -1    => None
        case index => Some(index + 1)
    )
    offset.toRight(JsonRpcError(ErrorCode.InvalidParams, "Invalid directory cursor")).map { start =>
      val page = children.slice(start, start + 50).toList
      val next = Option.when(start + page.size < children.size)(page.lastOption.map(r => cursorOf(r.uri))).flatten
      ReadResourceDirectoryResult(page, McpSkills.ttl, CacheScope.`private`, next)
    }

  private def scoped[F[_]](allows: Uri => Boolean, dynamic: List[DynamicSkill[F]])(using F: Applicative[F]): SkillOp ~> F =
    val allUris = entries.map(_.skill.uri) ++ dynamic.map(_.skill.uri)
    require(allUris.distinct.size == allUris.size, "Duplicate skill URI")

    val visibleStatic = entries.filter { entry =>
      entry.skill.resources match
        case SkillResources.Static(res) => res.forall(file => allows(file.uri))
        case SkillResources.Dynamic     => allows(entry.skill.uri)
    }
    val visibleDynamic = dynamic.filter(d => allows(d.skill.uri))
    val visible        = (visibleStatic.map(_.skill) ++ visibleDynamic.map(_.skill)).sortBy(_.uri: String).toVector
    val byUri          = visible.map(skill => skill.uri -> skill).toMap

    val visibleStaticDirs: Map[Uri, Vector[Resource]] =
      val merged = visibleStatic.flatMap(_.directories.toList).groupMap(_._1)(_._2)
      merged.view.mapValues { lists =>
        lists.flatten.distinctBy(_.uri).toVector.sortBy(_.uri: String)
      }.toMap

    val dynamicByDepth = visibleDynamic.sortBy(d => -(d.rootUri: String).length)

    new (SkillOp ~> F):
      def apply[A](operation: SkillOp[A]): F[A] = operation match
        case SkillOp.Get(uri) => F.pure(byUri.get(uri))
        case SkillOp.ReadFile(uri) =>
          if !SkillCatalog.validSkillUri(uri) || !allows(uri) then F.pure(None)
          else
            files.get(uri) match
              case some @ Some(_) => F.pure(some)
              case None =>
                dynamicByDepth.find(d => (uri: String).startsWith(s"${d.rootUri}/")) match
                  case Some(d) =>
                    val relativePath = (uri: String).stripPrefix(s"${d.rootUri}/")
                    d.readFile(uri, relativePath)
                  case None => F.pure(None)
        case SkillOp.ListPage(cursor) =>
          val offset = cursor.fold(Option(0))(value =>
            visible.indexWhere(skill => cursorOf(skill.uri) == value) match
              case -1    => None
              case index => Some(index + 1)
          )
          F.pure(offset.toRight(JsonRpcError(ErrorCode.InvalidParams, "Invalid skills cursor")).map { start =>
            val page = visible.slice(start, start + 50).toList
            val next = Option.when(start + page.size < visible.size)(page.lastOption.map(s => cursorOf(s.uri))).flatten
            ListSkillsResult(page, McpSkills.ttl, CacheScope.`private`, next)
          })
        case SkillOp.ReadDirectory(uri, cursor) =>
          if !SkillCatalog.validSkillUri(uri) then
            F.pure(Left(JsonRpcError(ErrorCode.InvalidParams, "Invalid directory URI")))
          else
            dynamicByDepth.find(d => uri == d.rootUri || (uri: String).startsWith(s"${d.rootUri}/")) match
              case Some(d) =>
                val relativeDir =
                  if uri == d.rootUri then ""
                  else (uri: String).stripPrefix(s"${d.rootUri}/")
                val dirAllowed = relativeDir.isEmpty || allows(s"$uri/".assume)
                if !dirAllowed then
                  F.pure(Left(JsonRpcError(ErrorCode.InvalidParams, "Unknown directory or not a directory")))
                else
                  F.map(d.readDirectory(uri, relativeDir)) {
                    case None =>
                      Left(JsonRpcError(ErrorCode.InvalidParams, "Unknown directory or not a directory"))
                    case Some(children) =>
                      val prefix = s"$uri/"
                      val safeChildren = children
                        .filter { child =>
                          val childUri: String = child.uri
                          val isDirectChild =
                            SkillCatalog.validSkillUri(childUri) &&
                              childUri.startsWith(prefix) &&
                              !childUri.stripPrefix(prefix).contains("/")
                          val isDir = child.mimeType.contains(McpSkills.directoryMimeType)
                          val permitted =
                            if isDir then allows(s"$childUri/".assume)
                            else allows(child.uri)
                          isDirectChild && permitted
                        }
                        .distinctBy(_.uri)
                        .sortBy(_.uri: String)
                        .toVector
                      paginateDirectory(safeChildren, cursor)
                  }
              case None =>
                visibleStaticDirs.get(uri) match
                  case Some(children) => F.pure(paginateDirectory(children, cursor))
                  case None           => F.pure(Left(JsonRpcError(ErrorCode.InvalidParams, "Unknown directory or not a directory")))

object SkillCatalog:
  private[skills] final case class StaticSkill(
      skill: Skill,
      directories: Map[Uri, List[Resource]]
  )

  /** An empty static catalog, useful as a base for dynamic-only servers. */
  val empty: SkillCatalog = new SkillCatalog(Nil, Map.empty)

  /** Interpreter serving only dynamic skills (`resources: "dynamic"`). */
  def dynamic[F[_]](skills: DynamicSkill[F]*)(using Applicative[F]): SkillOp ~> F =
    empty.interpreterWith(skills*)

  /** Caller-scoped interpreter serving only dynamic skills (`resources: "dynamic"`). */
  def dynamicForCaller[F[_]](allows: Uri => Boolean, skills: DynamicSkill[F]*)(using Applicative[F]): SkillOp ~> F =
    empty.forCallerWith(allows, skills*)

  /** Register a publication path and its local directory. Nested skills can be
    * registered independently under their own publication paths.
    */
  def load[F[_]](directories: (String, Path)*)(using F: Sync[F]): F[SkillCatalog] = F.blocking {
    val loaded    = directories.toList.map(loadOne)
    val manifests = loaded.map(_._1).sortBy(_.skill.uri: String)
    require(manifests.map(_.skill.uri).distinct.size == manifests.size, "Duplicate skill URI")
    val resources = loaded.flatMap(_._2).groupMap(_._1)(_._2)
    require(resources.values.forall(contents => contents.distinct.size == 1), "Conflicting skill file URI")
    val fileMap = resources.flatMap { (uri, contents) => contents.headOption.map(uri -> _) }
    new SkillCatalog(manifests, fileMap)
  }

  private val segment  = "[A-Za-z0-9._~-]+"
  private val maxBytes = 16 * 1024 * 1024

  private[skills] def validPath(path: String): Boolean =
    path.nonEmpty && path.split("/", -1).forall(part => part.matches(segment) && part != "." && part != "..")

  private[skills] def validSkillUri(uri: String): Boolean =
    uri.startsWith("skill://") && validPath(uri.stripPrefix("skill://"))

  private[skills] def validateSkillMetadata(path: String, frontmatter: JsonObject): Unit =
    require(validPath(path), s"Invalid skill path: $path")
    val name = path.split("/").last
    require(
      name.length <= 64 && name.matches("[a-z0-9]+(-[a-z0-9]+)*") && frontmatter("name").flatMap(_.asString).contains(name),
      s"Invalid skill name: $path"
    )
    require(
      frontmatter("description").flatMap(_.asString).exists(value => value.trim.nonEmpty && value.length <= 1024),
      s"Invalid skill description: $path"
    )

  private def parentAndName(rootUri: String, relative: String): (Uri, NonEmptyString) =
    val slash = relative.lastIndexOf('/')
    if slash < 0 then (rootUri.assume, relative.assume)
    else (s"$rootUri/${relative.substring(0, slash)}".assume, relative.substring(slash + 1).assume)

  private def loadOne(directory: (String, Path)): (StaticSkill, List[(Uri, ResourceContents)]) =
    val (path, root) = directory
    require(validPath(path) && Files.isDirectory(root, LinkOption.NOFOLLOW_LINKS), s"Invalid skill directory: $path")
    val (dirPaths, filePaths) = Using.resource(Files.walk(root)) { stream =>
      val all   = stream.iterator().asScala.toList
      val dirs  = all.filter(p => p != root && Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS)).take(513).sortBy(_.toString)
      val files = all.filterNot(Files.isDirectory(_, LinkOption.NOFOLLOW_LINKS)).take(513).sortBy(_.toString)
      (dirs, files)
    }
    require(dirPaths.size <= 512, s"Too many skill directories: $path")
    require(filePaths.size <= 512, s"Too many skill files: $path")
    val relDirs = dirPaths.map { dir =>
      val relative = root.relativize(dir).iterator().asScala.mkString("/")
      require(validPath(relative), s"Invalid skill directory entry: $relative")
      relative
    }
    var remaining = maxBytes
    val files = filePaths.map { file =>
      val relative = root.relativize(file).iterator().asScala.mkString("/")
      require(validPath(relative) && Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS), s"Invalid skill file: $relative")
      val bytes = Using.resource(Files.newInputStream(file, LinkOption.NOFOLLOW_LINKS)) { input =>
        val output = new ByteArrayOutputStream
        val chunk  = new Array[Byte](8192)
        var count  = input.read(chunk)
        while count != -1 do
          require(output.size() + count <= remaining, s"Skill exceeds 16 MiB: $path")
          output.write(chunk, 0, count)
          count = input.read(chunk)
        output.toByteArray
      }
      remaining -= bytes.length
      (relative, bytes)
    }
    val markdown = files.find(_._1 == "SKILL.md").getOrElse(throw IllegalArgumentException(s"Missing SKILL.md: $path"))._2
    val body     = UTF_8.newDecoder().decode(ByteBuffer.wrap(markdown)).toString
    val lines    = body.linesIterator.toList
    val yaml     = lines.drop(1).takeWhile(_ != "---")
    require(lines.headOption.contains("---") && lines.drop(1 + yaml.size).headOption.contains("---"), s"Missing frontmatter: $path")
    val frontmatter = io.circe.yaml.scalayaml.parser.parse(yaml.mkString("\n")).flatMap(_.as[JsonObject])
      .fold(error => throw IllegalArgumentException(s"Invalid frontmatter: $path", error), identity)
    validateSkillMetadata(path, frontmatter)

    val rootUri = s"skill://$path"
    val skillDescription: Option[NonEmptyString] =
      frontmatter("description").flatMap(_.asString).flatMap(_.refineOption[Not[Empty]])

    val mapped = files.map { (relative, bytes) =>
      val uri: Uri = s"$rootUri/$relative".assume
      val digest   = HmacSha256.sha256(bytes).iterator.map(byte => f"${byte & 0xff}%02x").mkString
      val (contents, mimeType) =
        if relative.endsWith(".md") then
          val mime: MimeType = "text/markdown"
          (ResourceContents.Text(uri, UTF_8.newDecoder().decode(ByteBuffer.wrap(bytes)).toString, Some(mime)), Some(mime))
        else
          val mime: MimeType = "application/octet-stream"
          (ResourceContents.Blob(uri, Base64.getEncoder.encodeToString(bytes).assume, Some(mime)), Some(mime))
      val (parentUri, childName) = parentAndName(rootUri, relative)
      val desc                   = if relative == "SKILL.md" then skillDescription else None
      val resource = Resource(
        uri = uri,
        name = childName,
        description = desc,
        mimeType = mimeType,
        size = Some(bytes.length.toLong.assume)
      )
      (SkillResource(uri, s"sha256:$digest", bytes.length.toLong), uri -> contents, parentUri -> resource)
    }

    val emptyDirs: Map[Uri, List[Resource]] =
      val rootEntry: Uri = rootUri.assume
      val subEntries: List[Uri] = relDirs.map(rel => (s"$rootUri/$rel": String).assume)
      (rootEntry :: subEntries).map(_ -> Nil).toMap

    val subdirEntries: List[(Uri, Resource)] = relDirs.map { relDir =>
      val dirUri: Uri            = s"$rootUri/$relDir".assume
      val (parentUri, childName) = parentAndName(rootUri, relDir)
      parentUri -> McpSkills.directoryResource(dirUri, childName)
    }

    val groupedChildren: Map[Uri, List[Resource]] =
      (mapped.map(_._3) ++ subdirEntries).groupMap(_._1)(_._2)

    val dirMap: Map[Uri, List[Resource]] =
      emptyDirs.map { (dirUri, _) =>
        dirUri -> groupedChildren.getOrElse(dirUri, Nil).distinctBy(_.uri).sortBy(_.uri: String)
      }

    val skill = Skill(s"$rootUri/SKILL.md".assume, frontmatter, SkillResources.Static(mapped.map(_._1)))
    (StaticSkill(skill, dirMap), mapped.map(_._2))
