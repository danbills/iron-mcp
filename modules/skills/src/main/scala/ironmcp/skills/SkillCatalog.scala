package ironmcp.skills

import cats.{Applicative, ~>}
import cats.effect.Sync
import io.github.iltotore.iron.*
import ironmcp.protocol.*
import ironmcp.server.HmacSha256

import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path}
import java.util.Base64
import scala.jdk.CollectionConverters.*
import scala.util.Using

final class SkillCatalog private (skills: List[Skill], files: Map[Uri, ResourceContents]):
  def interpreter[F[_]](using Applicative[F]): SkillOp ~> F =
    scoped(_ => true)

  private def cursorOf(uri: Uri): Cursor =
    Base64.getUrlEncoder.withoutPadding().encodeToString(uri.getBytes(UTF_8)).assume

  /** A manifest is visible only if every file in it is accessible. */
  def forCaller[F[_]](allows: Uri => Boolean)(using Applicative[F]): SkillOp ~> F =
    scoped(allows)

  private def scoped[F[_]](allows: Uri => Boolean)(using F: Applicative[F]): SkillOp ~> F =
    val visible = skills.filter { skill =>
      skill.resources match
        case SkillResources.Static(files) => files.forall(file => allows(file.uri))
        case SkillResources.Dynamic => false
    }.toVector
    val byUri = visible.map(skill => skill.uri -> skill).toMap
    new (SkillOp ~> F):
      def apply[A](operation: SkillOp[A]): F[A] = operation match
        case SkillOp.Get(uri) => F.pure(byUri.get(uri))
        case SkillOp.ReadFile(uri) => F.pure(files.get(uri).filter(_ => allows(uri)))
        case SkillOp.ListPage(cursor) =>
          val offset = cursor.fold(Option(0))(value =>
            visible.indexWhere(skill => cursorOf(skill.uri) == value) match
              case -1 => None
              case index => Some(index + 1)
          )
          F.pure(offset.toRight(JsonRpcError(ErrorCode.InvalidParams, "Invalid skills cursor")).map { start =>
            val page = visible.slice(start, start + 50).toList
            val next = Option.when(start + page.size < visible.size)(cursorOf(page.last.uri))
            ListSkillsResult(page, McpSkills.ttl, CacheScope.`private`, next)
          })

object SkillCatalog:
  /** Register a publication path and its local directory. Nested skills can be
    * registered independently under their own publication paths.
    */
  def load[F[_]](directories: (String, Path)*)(using F: Sync[F]): F[SkillCatalog] = F.blocking {
    val entries = directories.toList.map(loadOne)
    val manifests = entries.map(_._1).sortBy(_.uri: String)
    require(manifests.map(_.uri).distinct.size == manifests.size, "Duplicate skill URI")
    val resources = entries.flatMap(_._2).groupMap(_._1)(_._2)
    require(resources.values.forall(contents => contents.distinct.size == 1), "Conflicting skill file URI")
    new SkillCatalog(manifests, resources.view.mapValues(_.head).toMap)
  }

  private val segment = "[A-Za-z0-9._~-]+"
  private val maxBytes = 16 * 1024 * 1024

  private def validPath(path: String): Boolean =
    path.split("/", -1).forall(part => part.matches(segment) && part != "." && part != "..")

  private def loadOne(directory: (String, Path)): (Skill, List[(Uri, ResourceContents)]) =
    val (path, root) = directory
    require(validPath(path) && Files.isDirectory(root, LinkOption.NOFOLLOW_LINKS), s"Invalid skill directory: $path")
    val paths = Using.resource(Files.walk(root)) { stream =>
      stream.iterator().asScala.filterNot(Files.isDirectory(_, LinkOption.NOFOLLOW_LINKS)).take(513).toList.sortBy(_.toString)
    }
    require(paths.size <= 512, s"Too many skill files: $path")
    var remaining = maxBytes
    val files = paths.map { file =>
      val relative = root.relativize(file).iterator().asScala.mkString("/")
      require(validPath(relative) && Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS), s"Invalid skill file: $relative")
      val bytes = Using.resource(Files.newInputStream(file, LinkOption.NOFOLLOW_LINKS)) { input =>
        val output = new ByteArrayOutputStream
        val chunk = new Array[Byte](8192)
        var count = input.read(chunk)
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
    val body = UTF_8.newDecoder().decode(ByteBuffer.wrap(markdown)).toString
    val lines = body.linesIterator.toList
    val yaml = lines.drop(1).takeWhile(_ != "---")
    require(lines.headOption.contains("---") && lines.drop(1 + yaml.size).headOption.contains("---"), s"Missing frontmatter: $path")
    val frontmatter = io.circe.yaml.scalayaml.parser.parse(yaml.mkString("\n")).flatMap(_.as[io.circe.JsonObject])
      .fold(error => throw IllegalArgumentException(s"Invalid frontmatter: $path", error), identity)
    val name = path.split("/").last
    require(name.length <= 64 && name.matches("[a-z0-9]+(-[a-z0-9]+)*") && frontmatter("name").flatMap(_.asString).contains(name),
      s"Invalid skill name: $path")
    require(frontmatter("description").flatMap(_.asString).exists(value => value.trim.nonEmpty && value.length <= 1024),
      s"Invalid skill description: $path")
    val mapped = files.map { (relative, bytes) =>
      val uri: Uri = s"skill://$path/$relative".assume
      val digest = HmacSha256.sha256(bytes).iterator.map(byte => f"${byte & 0xff}%02x").mkString
      val contents = if relative.endsWith(".md") then
        ResourceContents.Text(uri, UTF_8.newDecoder().decode(ByteBuffer.wrap(bytes)).toString, Some("text/markdown"))
      else ResourceContents.Blob(uri, Base64.getEncoder.encodeToString(bytes).assume, Some("application/octet-stream"))
      (SkillResource(uri, s"sha256:$digest", bytes.length.toLong), uri -> contents)
    }
    (Skill(s"skill://$path/SKILL.md".assume, frontmatter, SkillResources.Static(mapped.map(_._1))), mapped.map(_._2))
