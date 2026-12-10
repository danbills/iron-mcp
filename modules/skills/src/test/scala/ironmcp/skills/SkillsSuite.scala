package ironmcp.skills

import cats.effect.{IO, Resource}
import fs2.Stream
import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.client.{ClientTransport, McpClient, McpClientError}
import ironmcp.protocol.*
import ironmcp.server.{McpServer, ResourceProvider}
import ironmcp.transport.{Stdio, Wire}
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

final class SkillsSuite extends CatsEffectSuite:
  private val entry: Uri = "skill://sample/SKILL.md"
  private val asset: Uri = "skill://sample/asset.bin"
  private val markdown = "---\nname: sample\ndescription: Example skill\ncustom: {flags: [true, 4], unset: null}\n---\nRead asset.bin.\n"

  private def catalog: Resource[IO, SkillCatalog] = fixture(List("sample"))

  private def fixture(paths: List[String]): Resource[IO, SkillCatalog] =
    Resource.make(IO.blocking(Files.createTempDirectory("iron-mcp-skills")))(root => IO.blocking {
      val _ = Files.deleteIfExists(root.resolve("SKILL.md"))
      val _ = Files.deleteIfExists(root.resolve("asset.bin"))
      Files.delete(root)
    }).evalMap { root =>
      IO.blocking {
        val _ = Files.write(root.resolve("SKILL.md"), markdown.getBytes(UTF_8))
        Files.write(root.resolve("asset.bin"), Array[Byte](0, 1, -1))
      }.flatMap(_ => SkillCatalog.load[IO](paths.map(_ -> root)*))
    }

  private def client(server: McpServer[IO]): IO[McpClient[IO]] =
    McpClient[IO](new ClientTransport[IO]:
      def request(message: JsonRpcMessage.Request): IO[JsonRpcMessage] =
        Stream.emit(Wire.encode(message)).covary[IO].through(Stdio.pipe(server)).compile.lastOrError
          .flatMap(line => IO.fromEither(Wire.decode(line).left.map(McpClientError.Rpc(_))))

      def notify(message: JsonRpcMessage.Notification): IO[Unit] =
        Stream.emit(Wire.encode(message)).covary[IO].through(Stdio.pipe(server)).compile.drain
    )

  test("publish, discover, list, look up, and read a static skill over the wire") {
    catalog.use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      for
        plain <- client(base)
        before <- plain.discover
        c <- client(McpSkills.server(base, snapshot.interpreter[IO]))
        discovery <- c.discover
        skills = SkillsClient(c)
        page <- skills.list()
        found <- skills.get(entry)
        binary <- c.readResource(asset)
        instructions <- c.readResource(entry)
      yield
        assert(!SkillsClient.supported(before))
        assert(SkillsClient.supported(discovery))
        assert(discovery.capabilities.resources.nonEmpty)
        assertEquals(page.skills, List(found.skill))
        assertEquals(found.skill.frontmatter("custom"), Some(Json.obj("flags" -> Json.arr(Json.True, Json.fromInt(4)), "unset" -> Json.Null)))
        found.skill.resources match
          case SkillResources.Static(files) =>
            assertEquals(files.find(_.uri == asset), Some(SkillResource(asset,
              "sha256:26a66b061e8f48f39927c312f25293959729eee95978e2892d49d3512a5cc092", 3L)))
          case SkillResources.Dynamic => fail("Expected a static manifest")
        assertEquals(instructions.asInstanceOf[ReadResourceResult].contents,
          List(ResourceContents.Text(entry, markdown, Some("text/markdown"))))
        assertEquals(binary.asInstanceOf[ReadResourceResult].contents,
          List(ResourceContents.Blob(asset, "AAH/", Some("application/octet-stream"))))
    }
  }

  test("a caller missing access to a supporting file cannot discover its manifest or read that file") {
    catalog.use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      for
        c <- client(McpSkills.server(base, snapshot.forCaller[IO](_ == entry)))
        skills = SkillsClient(c)
        page <- skills.list()
        missing <- skills.get(entry).attempt
        file <- c.readResource(asset).attempt
      yield
        assertEquals(page.skills, Nil)
        assertEquals(page.cacheScope, CacheScope.`private`)
        List(missing, file).foreach {
          case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.InvalidParams)
          case other => fail(s"Expected invalid params, got $other")
        }
    }
  }

  test("pagination keeps whole manifests and direct lookup works beyond the first page") {
    fixture((0 to 50).map(i => f"team-$i%02d/sample").toList).use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      for
        c <- client(McpSkills.server(base, snapshot.interpreter[IO]))
        skills = SkillsClient(c)
        first <- skills.list()
        last <- skills.get("skill://team-50/sample/SKILL.md")
        second <- skills.list(first.nextCursor)
      yield
        assertEquals(first.skills.size, 50)
        assertEquals(second.skills, List(last.skill))
        assertEquals(second.nextCursor, None)
    }
  }

  test("client manifest codec accepts dynamic skills"):
    val wire = Json.obj(
      "uri" -> Json.fromString(entry),
      "frontmatter" -> Json.obj("name" -> Json.fromString("sample")),
      "resources" -> Json.fromString("dynamic")
    )
    assertEquals(wire.as[Skill].map(_.resources), Right(SkillResources.Dynamic))

  test("invalid pagination cursor is rejected"):
    catalog.use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      client(McpSkills.server(base, snapshot.interpreter[IO])).flatMap { c =>
        SkillsClient(c).list(Some("invalid")).attempt.map {
          case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.InvalidParams)
          case other => fail(s"Expected invalid params, got $other")
        }
      }
    }

  test("ordinary resources coexist with skill RPCs"):
    catalog.use { snapshot =>
      val ordinary = new ResourceProvider[IO]:
        def list(params: ListResourcesParams): IO[ListResourcesResult] =
          IO.pure(ListResourcesResult(Nil, 0L, CacheScope.`private`))
        def read(params: ReadResourceParams): IO[ReadResourceResult | InputRequiredResult] =
          IO.pure(ReadResourceResult(List(ResourceContents.Text(params.uri, "ordinary")), 0L, CacheScope.`private`))
      val base = McpServer[IO](Implementation("skills-test", "1"), resources = Some(ordinary))
      for
        c <- client(McpSkills.server(base, snapshot.interpreter[IO]))
        file <- c.readResource("fixture://ordinary")
        manifest <- SkillsClient(c).get(entry)
      yield
        assertEquals(file.asInstanceOf[ReadResourceResult].contents, List(ResourceContents.Text("fixture://ordinary", "ordinary")))
        assertEquals(manifest.skill.uri, entry)
    }

  test("skills dispatch rejects unsupported protocol versions"):
    catalog.use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      val server = McpSkills.server(base, snapshot.interpreter[IO])
      val request = """{"jsonrpc":"2.0","id":1,"method":"skills/list","params":{"_meta":{"io.modelcontextprotocol/protocolVersion":"1900-01-01","io.modelcontextprotocol/clientCapabilities":{}}}}"""
      Stream.emit(request).covary[IO].through(Stdio.pipe(server)).compile.lastOrError.map { reply =>
        Wire.decode(reply) match
          case Right(JsonRpcMessage.Failure(_, error)) => assertEquals(error.code.code, -32022)
          case other => fail(s"Expected unsupported version, got $other")
      }
    }

  test("skill codecs omit None fields, honor Scala defaults, and preserve explicit nulls in frontmatter"):
    val fm = JsonObject(
      "name"        -> "sample".asJson,
      "description" -> "Example".asJson,
      "topNull"     -> Json.Null,
      "nested"      -> Json.obj("unset" -> Json.Null, "ok" -> true.asJson)
    )
    val skill = Skill(entry, fm, SkillResources.Dynamic)
    val skillJson = skill.asJson
    assert(skillJson.hcursor.downField("_meta").failed, s"expected _meta omitted, got $skillJson")
    assertEquals(skillJson.hcursor.downField("frontmatter").downField("topNull").focus, Some(Json.Null))
    assertEquals(skillJson.hcursor.downField("frontmatter").downField("nested").downField("unset").focus, Some(Json.Null))
    assertEquals(skillJson.as[Skill], Right(skill))

    val listRes = ListSkillsResult(List(skill), 0L, CacheScope.`private`)
    val listJson = listRes.asJson
    assert(listJson.hcursor.downField("nextCursor").failed, s"expected nextCursor omitted, got $listJson")
    assertEquals(listJson.hcursor.downField("skills").downArray.downField("frontmatter").downField("topNull").focus, Some(Json.Null))
    assertEquals(listJson.as[ListSkillsResult], Right(listRes))

    val getRes = GetSkillResult(skill, 0L, CacheScope.`private`)
    val getJson = getRes.asJson
    assertEquals(getJson.hcursor.downField("skill").downField("frontmatter").downField("topNull").focus, Some(Json.Null))
    assertEquals(getJson.as[GetSkillResult], Right(getRes))

    val omittedList = parse(
      """{"skills":[{"uri":"skill://sample/SKILL.md","frontmatter":{"name":"sample","topNull":null},"resources":"dynamic"}],"ttlMs":0,"cacheScope":"private"}"""
    ).flatMap(_.as[ListSkillsResult])
    assertEquals(omittedList.map(r => (r.resultType, r.nextCursor)), Right((ResultType.Complete, None)))
    assertEquals(omittedList.map(_.skills.head.frontmatter("topNull")), Right(Some(Json.Null)))

    val omittedGet = parse(
      """{"skill":{"uri":"skill://sample/SKILL.md","frontmatter":{"name":"sample","topNull":null},"resources":"dynamic"},"ttlMs":0,"cacheScope":"private"}"""
    ).flatMap(_.as[GetSkillResult])
    assertEquals(omittedGet.map(_.resultType), Right(ResultType.Complete))
    assertEquals(omittedGet.map(_.skill.frontmatter("topNull")), Right(Some(Json.Null)))
