package ironmcp.skills

import cats.effect.{IO, Ref, Resource as CeResource}
import fs2.Stream
import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.client.{ClientTransport, McpClient, McpClientError}
import ironmcp.protocol.*
import ironmcp.server.{McpException, McpServer, ResourceProvider}
import ironmcp.transport.{Stdio, Wire}
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using

final class SkillsSuite extends CatsEffectSuite:
  private val entry: Uri = "skill://sample/SKILL.md"
  private val asset: Uri = "skill://sample/asset.bin"
  private val markdown = "---\nname: sample\ndescription: Example skill\ncustom: {flags: [true, 4], unset: null}\n---\nRead asset.bin.\n"

  private def deleteRecursive(root: Path): Unit =
    if Files.exists(root) then
      val paths = Using.resource(Files.walk(root))(_.iterator().asScala.toList.reverse)
      paths.foreach { p =>
        val _ = Files.deleteIfExists(p)
      }

  private def catalog: CeResource[IO, SkillCatalog] = fixture(List("sample"))

  private def fixture(paths: List[String]): CeResource[IO, SkillCatalog] =
    CeResource.make(IO.blocking(Files.createTempDirectory("iron-mcp-skills")))(root => IO.blocking(deleteRecursive(root))).evalMap { root =>
      IO.blocking {
        val _ = Files.write(root.resolve("SKILL.md"), markdown.getBytes(UTF_8))
        val _ = Files.write(root.resolve("asset.bin"), Array[Byte](0, 1, -1))
      }.flatMap(_ => SkillCatalog.load[IO](paths.map(_ -> root)*))
    }

  private def treeFixture(path: String, files: Map[String, Array[Byte]], emptyDirs: List[String] = Nil): CeResource[IO, SkillCatalog] =
    CeResource.make(IO.blocking(Files.createTempDirectory("iron-mcp-skills-tree")))(root => IO.blocking(deleteRecursive(root))).evalMap { root =>
      IO.blocking {
        files.foreach { (rel, bytes) =>
          val target = root.resolve(rel)
          val _      = Files.createDirectories(target.getParent)
          val _      = Files.write(target, bytes)
        }
        emptyDirs.foreach { rel =>
          val _ = Files.createDirectories(root.resolve(rel))
        }
      }.flatMap(_ => SkillCatalog.load[IO](path -> root))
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
        assert(!SkillsClient.directoryReadSupported(before))
        assert(SkillsClient.supported(discovery))
        assert(SkillsClient.directoryReadSupported(discovery))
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

  test("directoryRead can be disabled on server capabilities and rejects resources/directory/read with MethodNotFound") {
    catalog.use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      for
        c <- client(McpSkills.server(base, snapshot.interpreter[IO], directoryRead = false))
        discovery <- c.discover
        err <- SkillsClient(c).readResourceDirectory("skill://sample").attempt
      yield
        assert(SkillsClient.supported(discovery))
        assert(!SkillsClient.directoryReadSupported(discovery))
        assertEquals(discovery.capabilities.extensions.flatMap(_.get(McpSkills.extensionId)), Some(JsonObject.empty))
        err match
          case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.MethodNotFound)
          case other                           => fail(s"Expected MethodNotFound, got $other")
    }
  }

  test("resources/directory/read lists direct children, subdirectories, empty directories, and honors cacheScope") {
    val pdfMd = "---\nname: pdf-processing\ndescription: Extract, fill, and assemble PDF documents\n---\nUse templates/.\n"
    val invoiceMd = "# Invoice\n"
    val poMd = "# Purchase order\n"
    val euMd = "# EU template\n"
    val tree = treeFixture(
      "pdf-processing",
      Map(
        "SKILL.md"                      -> pdfMd.getBytes(UTF_8),
        "templates/invoice.md"          -> invoiceMd.getBytes(UTF_8),
        "templates/purchase-order.md"   -> poMd.getBytes(UTF_8),
        "templates/regional/eu.md"      -> euMd.getBytes(UTF_8),
        "scripts/extract.bin"           -> Array[Byte](1, 2, 3, 4)
      ),
      emptyDirs = List("empty")
    )
    tree.use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      for
        c <- client(McpSkills.server(base, snapshot.interpreter[IO], scope = CacheScope.`public`))
        skills = SkillsClient(c)
        rootDir <- skills.readResourceDirectory("skill://pdf-processing")
        templatesDir <- skills.readResourceDirectory("skill://pdf-processing/templates")
        regionalDir <- skills.readResourceDirectory("skill://pdf-processing/templates/regional")
        emptyDir <- skills.readResourceDirectory("skill://pdf-processing/empty")
        scriptsDir <- skills.readResourceDirectory("skill://pdf-processing/scripts")
      yield
        assertEquals(rootDir.resultType, ResultType.Complete)
        assertEquals(rootDir.cacheScope, CacheScope.`public`)
        assertEquals(rootDir.nextCursor, None)
        assertEquals(
          rootDir.resources.map(r => (r.uri: String, r.name: String, r.mimeType.map(m => m: String))),
          List(
            ("skill://pdf-processing/SKILL.md", "SKILL.md", Some("text/markdown")),
            ("skill://pdf-processing/empty", "empty", Some("inode/directory")),
            ("skill://pdf-processing/scripts", "scripts", Some("inode/directory")),
            ("skill://pdf-processing/templates", "templates", Some("inode/directory"))
          )
        )
        assertEquals(
          rootDir.resources.find(_.uri == ("skill://pdf-processing/SKILL.md": Uri)).flatMap(_.description),
          Some("Extract, fill, and assemble PDF documents": NonEmptyString)
        )
        assertEquals(
          templatesDir.resources.map(r => (r.uri: String, r.name: String, r.mimeType.map(m => m: String))),
          List(
            ("skill://pdf-processing/templates/invoice.md", "invoice.md", Some("text/markdown")),
            ("skill://pdf-processing/templates/purchase-order.md", "purchase-order.md", Some("text/markdown")),
            ("skill://pdf-processing/templates/regional", "regional", Some("inode/directory"))
          )
        )
        assertEquals(
          regionalDir.resources.map(r => (r.uri: String, r.name: String, r.size.map(s => s: Long))),
          List(("skill://pdf-processing/templates/regional/eu.md", "eu.md", Some(euMd.getBytes(UTF_8).length.toLong)))
        )
        assertEquals(emptyDir.resources, Nil)
        assertEquals(emptyDir.resultType, ResultType.Complete)
        assertEquals(
          scriptsDir.resources.map(r => (r.uri: String, r.mimeType.map(m => m: String), r.size.map(s => s: Long))),
          List(("skill://pdf-processing/scripts/extract.bin", Some("application/octet-stream"), Some(4L)))
        )
    }
  }

  test("resources/directory/read paginates large directories and rejects invalid cursors") {
    val manyFiles: Map[String, Array[Byte]] =
      Map("SKILL.md" -> markdown.getBytes(UTF_8)) ++
        (1 to 52).map(i => f"items/file-$i%02d.md" -> s"# File $i\n".getBytes(UTF_8)).toMap
    treeFixture("sample", manyFiles).use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      for
        c <- client(McpSkills.server(base, snapshot.interpreter[IO]))
        skills = SkillsClient(c)
        first <- skills.readResourceDirectory("skill://sample/items")
        second <- skills.readResourceDirectory("skill://sample/items", first.nextCursor)
        badCursor <- skills.readResourceDirectory("skill://sample/items", Some("invalid-cursor")).attempt
      yield
        assertEquals(first.resources.size, 50)
        assert(first.nextCursor.nonEmpty)
        assertEquals(second.resources.size, 2)
        assertEquals(second.nextCursor, None)
        assertEquals((first.resources ++ second.resources).map(_.name: String), (1 to 52).map(i => f"file-$i%02d.md").toList)
        badCursor match
          case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.InvalidParams)
          case other                           => fail(s"Expected InvalidParams, got $other")
    }
  }

  test("resources/directory/read rejects non-directories, unknown URIs, trailing slashes, and path traversal") {
    val invocations = Ref.unsafe[IO, Int](0)
    val dynamic = DynamicSkill.simple[IO](
      path = "live",
      description = "Dynamic skill for traversal check",
      readFile = (_, _) => invocations.update(_ + 1).as(None),
      readDirectory = (_, _) => invocations.update(_ + 1).as(None)
    )
    catalog.use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      val badUris: List[Uri] = List(
        entry,
        asset,
        "skill://sample/missing",
        "skill://unknown",
        "skill://sample/",
        "skill://live/",
        "skill://sample/..",
        "skill://sample/../other",
        "skill://live/../sample",
        "skill://live/..",
        "skill://sample/./templates",
        "skill://live/%2e%2e/sample",
        "skill://live/%2E%2E",
        "skill://live/sub%2f..",
        "skill://live\\..\\sample",
        "skill://live?foo=bar",
        "skill://live#frag",
        "file:///etc/passwd",
        "not-a-uri"
      )
      for
        c <- client(McpSkills.server(base, snapshot.interpreterWith[IO](dynamic)))
        skills = SkillsClient(c)
        results <- badUris.foldLeft(IO.pure(List.empty[(Uri, Either[Throwable, ReadResourceDirectoryResult])])) { (accIO, uri) =>
          accIO.flatMap(acc => skills.readResourceDirectory(uri).attempt.map(r => acc :+ (uri -> r)))
        }
        count <- invocations.get
      yield
        results.foreach { (uri, res) =>
          res match
            case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.InvalidParams, s"Wrong error for $uri")
            case other                           => fail(s"Expected InvalidParams for $uri, got $other")
        }
        assertEquals(count, 0, "Dynamic provider must never be called for invalid or traversal URIs")
    }
  }

  test("a caller missing access to a supporting file cannot discover its manifest, read its file, or list its directory") {
    catalog.use { snapshot =>
      val base = McpServer[IO](Implementation("skills-test", "1"))
      for
        c <- client(McpSkills.server(base, snapshot.forCaller[IO](_ == entry)))
        skills = SkillsClient(c)
        page <- skills.list()
        missing <- skills.get(entry).attempt
        file <- c.readResource(asset).attempt
        dir <- skills.readResourceDirectory("skill://sample").attempt
      yield
        assertEquals(page.skills, Nil)
        assertEquals(page.cacheScope, CacheScope.`private`)
        List(missing, file, dir).foreach {
          case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.InvalidParams)
          case other                           => fail(s"Expected invalid params, got $other")
        }
    }
  }

  test("dynamic skills are listed, looked up, read on demand, and directory-listed alongside static skills") {
    catalog.use { snapshot =>
      for
        counter <- Ref.of[IO, Int](0)
        daily = DynamicSkill.simple[IO](
          path = "reports/daily",
          description = "Assemble today's operational report from live data",
          extraFrontmatter = JsonObject("owner" -> "ops".asJson, "optional" -> Json.Null),
          readFile = (uri, rel) =>
            rel match
              case "SKILL.md" =>
                counter.updateAndGet(_ + 1).map { n =>
                  Some(ResourceContents.Text(
                    uri,
                    s"---\nname: daily\ndescription: Assemble today's operational report from live data\n---\nRun #$n\n",
                    Some("text/markdown")
                  ))
                }
              case "sections/summary.md" =>
                IO.pure(Some(ResourceContents.Text(uri, "# Live Summary\n", Some("text/markdown"))))
              case _ => IO.pure(None),
          readDirectory = (_, rel) =>
            rel match
              case "" =>
                IO.pure(Some(List(
                  Resource("skill://reports/daily/SKILL.md", "SKILL.md", mimeType = Some("text/markdown")),
                  McpSkills.directoryResource("skill://reports/daily/sections", "sections"),
                  // Out-of-tree and nested entries must be filtered out by SkillCatalog:
                  Resource("skill://sample/SKILL.md", "SKILL.md", mimeType = Some("text/markdown")),
                  Resource("skill://reports/daily/sections/summary.md", "summary.md", mimeType = Some("text/markdown"))
                )))
              case "sections" =>
                IO.pure(Some(List(
                  Resource("skill://reports/daily/sections/summary.md", "summary.md", mimeType = Some("text/markdown"))
                )))
              case "empty" =>
                IO.pure(Some(Nil))
              case _ => IO.pure(None)
        )
        base = McpServer[IO](Implementation("skills-test", "1"))
        c <- client(McpSkills.server(base, snapshot.interpreterWith[IO](daily)))
        skills = SkillsClient(c)
        listed <- skills.list()
        fetched <- skills.get("skill://reports/daily/SKILL.md")
        read1 <- c.readResource("skill://reports/daily/SKILL.md")
        read2 <- c.readResource("skill://reports/daily/SKILL.md")
        summary <- c.readResource("skill://reports/daily/sections/summary.md")
        missingFile <- c.readResource("skill://reports/daily/nope.md").attempt
        rootDir <- skills.readResourceDirectory("skill://reports/daily")
        sectionsDir <- skills.readResourceDirectory("skill://reports/daily/sections")
        emptyDir <- skills.readResourceDirectory("skill://reports/daily/empty")
        missingDir <- skills.readResourceDirectory("skill://reports/daily/missing").attempt
      yield
        assertEquals(listed.skills.map(_.uri: String), List("skill://reports/daily/SKILL.md", "skill://sample/SKILL.md"))
        assertEquals(fetched.skill.resources, SkillResources.Dynamic)
        assertEquals(fetched.skill.frontmatter("owner"), Some("ops".asJson))
        assertEquals(fetched.skill.frontmatter("optional"), Some(Json.Null))
        assert(read1.asInstanceOf[ReadResourceResult].contents.head.asInstanceOf[ResourceContents.Text].text.contains("Run #1"))
        assert(read2.asInstanceOf[ReadResourceResult].contents.head.asInstanceOf[ResourceContents.Text].text.contains("Run #2"))
        assertEquals(
          summary.asInstanceOf[ReadResourceResult].contents,
          List(ResourceContents.Text("skill://reports/daily/sections/summary.md", "# Live Summary\n", Some("text/markdown")))
        )
        assertEquals(
          rootDir.resources.map(r => (r.uri: String, r.mimeType.map(m => m: String))),
          List(
            ("skill://reports/daily/SKILL.md", Some("text/markdown")),
            ("skill://reports/daily/sections", Some("inode/directory"))
          )
        )
        assertEquals(sectionsDir.resources.map(_.uri: String), List("skill://reports/daily/sections/summary.md"))
        assertEquals(emptyDir.resources, Nil)
        List(missingFile, missingDir).foreach {
          case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.InvalidParams)
          case other                           => fail(s"Expected InvalidParams, got $other")
        }
    }
  }

  test("dynamic skills honor caller scoping across list, get, readResource, and readResourceDirectory") {
    val daily = DynamicSkill.simple[IO](
      path = "reports/daily",
      description = "Live daily report",
      readFile = (uri, rel) =>
        rel match
          case "SKILL.md" | "public/ok.md" | "secret/private.md" =>
            IO.pure(Some(ResourceContents.Text(uri, s"body:$rel", Some("text/markdown"))))
          case _ => IO.pure(None),
      readDirectory = (_, rel) =>
        rel match
          case "" =>
            IO.pure(Some(List(
              Resource("skill://reports/daily/SKILL.md", "SKILL.md", mimeType = Some("text/markdown")),
              McpSkills.directoryResource("skill://reports/daily/public", "public"),
              McpSkills.directoryResource("skill://reports/daily/secret", "secret")
            )))
          case "public" =>
            IO.pure(Some(List(Resource("skill://reports/daily/public/ok.md", "ok.md", mimeType = Some("text/markdown")))))
          case "secret" =>
            IO.pure(Some(List(Resource("skill://reports/daily/secret/private.md", "private.md", mimeType = Some("text/markdown")))))
          case _ => IO.pure(None)
    )
    val base = McpServer[IO](Implementation("skills-test", "1"))
    val partialPolicy: Uri => Boolean = uri =>
      (uri: String).startsWith("skill://reports/daily/") && !(uri: String).startsWith("skill://reports/daily/secret/")
    for
      deniedClient <- client(McpSkills.server(base, SkillCatalog.dynamicForCaller[IO](_ => false, daily)))
      partialClient <- client(McpSkills.server(base, SkillCatalog.dynamicForCaller[IO](partialPolicy, daily)))
      deniedList <- SkillsClient(deniedClient).list()
      deniedGet <- SkillsClient(deniedClient).get("skill://reports/daily/SKILL.md").attempt
      deniedDir <- SkillsClient(deniedClient).readResourceDirectory("skill://reports/daily").attempt
      partialList <- SkillsClient(partialClient).list()
      partialRoot <- SkillsClient(partialClient).readResourceDirectory("skill://reports/daily")
      partialPub <- SkillsClient(partialClient).readResourceDirectory("skill://reports/daily/public")
      partialSecretDir <- SkillsClient(partialClient).readResourceDirectory("skill://reports/daily/secret").attempt
      partialPubFile <- partialClient.readResource("skill://reports/daily/public/ok.md")
      partialSecretFile <- partialClient.readResource("skill://reports/daily/secret/private.md").attempt
    yield
      assertEquals(deniedList.skills, Nil)
      assertEquals(partialList.skills.map(_.uri: String), List("skill://reports/daily/SKILL.md"))
      assertEquals(
        partialRoot.resources.map(_.uri: String),
        List("skill://reports/daily/SKILL.md", "skill://reports/daily/public")
      )
      assertEquals(partialPub.resources.map(_.uri: String), List("skill://reports/daily/public/ok.md"))
      assertEquals(
        partialPubFile.asInstanceOf[ReadResourceResult].contents,
        List(ResourceContents.Text("skill://reports/daily/public/ok.md", "body:public/ok.md", Some("text/markdown")))
      )
      List(deniedGet, deniedDir, partialSecretDir, partialSecretFile).foreach {
        case Left(McpClientError.Rpc(error)) => assertEquals(error.code, ErrorCode.InvalidParams)
        case other                           => fail(s"Expected InvalidParams, got $other")
      }
  }

  test("DynamicSkill rejects invalid path, name, description, and duplicate URIs"):
    val noopRead: (Uri, String) => IO[Option[ResourceContents]] = (_, _) => IO.pure(None)
    val noopDir: (Uri, String) => IO[Option[List[Resource]]]    = (_, _) => IO.pure(None)
    val validFm = JsonObject("name" -> "daily".asJson, "description" -> "Valid".asJson)

    intercept[IllegalArgumentException](DynamicSkill[IO]("reports/../daily", validFm, noopRead, noopDir))
    intercept[IllegalArgumentException](DynamicSkill[IO]("reports/other", validFm, noopRead, noopDir))
    intercept[IllegalArgumentException](DynamicSkill[IO]("reports/daily", JsonObject("name" -> "daily".asJson, "description" -> "   ".asJson), noopRead, noopDir))

    val d1 = DynamicSkill[IO]("reports/daily", validFm, noopRead, noopDir)
    val d2 = DynamicSkill[IO]("reports/daily", validFm, noopRead, noopDir)
    intercept[IllegalArgumentException](SkillCatalog.dynamic[IO](d1, d2))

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
          case other                           => fail(s"Expected invalid params, got $other")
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

  test("skills dispatch rejects unsupported protocol versions on skills/list and resources/directory/read"):
    catalog.use { snapshot =>
      val base   = McpServer[IO](Implementation("skills-test", "1"))
      val server = McpSkills.server(base, snapshot.interpreter[IO])
      val requests = List(
        """{"jsonrpc":"2.0","id":1,"method":"skills/list","params":{"_meta":{"io.modelcontextprotocol/protocolVersion":"1900-01-01","io.modelcontextprotocol/clientCapabilities":{}}}}""",
        """{"jsonrpc":"2.0","id":2,"method":"resources/directory/read","params":{"uri":"skill://sample","_meta":{"io.modelcontextprotocol/protocolVersion":"1900-01-01","io.modelcontextprotocol/clientCapabilities":{}}}}"""
      )
      requests.foldLeft(IO.unit) { (acc, req) =>
        acc *> Stream.emit(req).covary[IO].through(Stdio.pipe(server)).compile.lastOrError.map { reply =>
          Wire.decode(reply) match
            case Right(JsonRpcMessage.Failure(_, error)) => assertEquals(error.code.code, -32022)
            case other                                   => fail(s"Expected unsupported version, got $other")
        }
      }
    }

  test("WireCodec omits None fields, honors Scala defaults, preserves intentional nulls, and round-trips all ext-skills v0.1.0 wire types"):
    val fm = JsonObject(
      "name"        -> "sample".asJson,
      "description" -> "Example".asJson,
      "topNull"     -> Json.Null,
      "nested"      -> Json.obj("unset" -> Json.Null, "ok" -> true.asJson)
    )
    val meta: MetaObject = Map(("io.modelcontextprotocol.skills/note": MetaKey) -> Json.Null)
    val skill = Skill(entry, fm, SkillResources.Dynamic, Some(meta))
    val skillJson = skill.asJson
    assertEquals(skillJson.hcursor.downField("frontmatter").downField("topNull").focus, Some(Json.Null))
    assertEquals(skillJson.hcursor.downField("frontmatter").downField("nested").downField("unset").focus, Some(Json.Null))
    assertEquals(skillJson.hcursor.downField("_meta").downField("io.modelcontextprotocol.skills/note").focus, Some(Json.Null))
    assertEquals(skillJson.as[Skill], Right(skill))

    val skillNoMeta = Skill(entry, fm, SkillResources.Dynamic)
    assert(skillNoMeta.asJson.hcursor.downField("_meta").failed, "expected _meta omitted when None")
    assertEquals(skillNoMeta.asJson.as[Skill], Right(skillNoMeta))

    val listRes = ListSkillsResult(List(skill), 300000L, CacheScope.`public`)
    val listJson = listRes.asJson
    assert(listJson.hcursor.downField("nextCursor").failed, s"expected nextCursor omitted, got $listJson")
    assert(listJson.hcursor.downField("_meta").failed, s"expected _meta omitted, got $listJson")
    assertEquals(listJson.hcursor.downField("resultType").as[String], Right("complete"))
    assertEquals(listJson.as[ListSkillsResult], Right(listRes))

    val getRes = GetSkillResult(skill, 300000L, CacheScope.`public`)
    val getJson = getRes.asJson
    assert(getJson.hcursor.downField("_meta").failed, s"expected _meta omitted, got $getJson")
    assertEquals(getJson.hcursor.downField("resultType").as[String], Right("complete"))
    assertEquals(getJson.as[GetSkillResult], Right(getRes))

    val dirRes = ReadResourceDirectoryResult(
      resources = List(
        Resource("skill://pdf-processing/templates/invoice.md", "invoice.md", mimeType = Some("text/markdown")),
        McpSkills.directoryResource("skill://pdf-processing/templates/regional", "regional")
      ),
      ttlMs = 300000L,
      cacheScope = CacheScope.`public`
    )
    val dirJson = dirRes.asJson
    assert(dirJson.hcursor.downField("nextCursor").failed, s"expected nextCursor omitted, got $dirJson")
    assert(dirJson.hcursor.downField("_meta").failed, s"expected _meta omitted, got $dirJson")
    assertEquals(dirJson.hcursor.downField("resultType").as[String], Right("complete"))
    assertEquals(dirJson.as[ReadResourceDirectoryResult], Right(dirRes))

    val reqMeta = RequestMeta(LatestProtocolVersion, ClientCapabilities())
    val dirParams = ReadResourceDirectoryParams("skill://pdf-processing/templates", reqMeta)
    val dirParamsJson = dirParams.asJson
    assert(dirParamsJson.hcursor.downField("cursor").failed, s"expected cursor omitted, got $dirParamsJson")
    assertEquals(dirParamsJson.as[ReadResourceDirectoryParams], Right(dirParams))

    val dirParamsPaged = ReadResourceDirectoryParams("skill://pdf-processing/templates", reqMeta, Some("c1"))
    assertEquals(dirParamsPaged.asJson.as[ReadResourceDirectoryParams], Right(dirParamsPaged))

    val caps = SkillsCapabilities(directoryRead = Some(true))
    assertEquals(caps.asJson, Json.obj("directoryRead" -> Json.True))
    assertEquals(caps.asJson.as[SkillsCapabilities], Right(caps))
    assertEquals(SkillsCapabilities().asJson, Json.obj())

    // Decode upstream ext-skills v0.1.0 spec examples (including omitted resultType backward compatibility)
    val specDirResult = parse(
      """{
        |  "resultType": "complete",
        |  "resources": [
        |    {"uri": "skill://pdf-processing/templates/invoice.md", "name": "invoice.md", "mimeType": "text/markdown"},
        |    {"uri": "skill://pdf-processing/templates/regional", "name": "regional", "mimeType": "inode/directory"}
        |  ],
        |  "ttlMs": 300000,
        |  "cacheScope": "public"
        |}""".stripMargin
    ).flatMap(_.as[ReadResourceDirectoryResult])
    assertEquals(specDirResult, Right(dirRes))

    val omittedDirResult = parse(
      """{"resources":[],"ttlMs":0,"cacheScope":"private"}"""
    ).flatMap(_.as[ReadResourceDirectoryResult])
    assertEquals(omittedDirResult.map(r => (r.resultType, r.nextCursor, r.resources)), Right((ResultType.Complete, None, Nil)))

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

  test("missing skill:// reads return resourceNotFound (isResourceNotFound = true) and ResourceProvider.all falls through") {
    catalog.use { snapshot =>
      val base   = McpServer[IO](Implementation("skills-test", "1"))
      val server = McpSkills.server(base, snapshot.interpreter[IO])
      val skillsResources = server.resources.getOrElse(fail("Expected skills ResourceProvider"))
      val fallback = new ResourceProvider[IO]:
        def list(params: ListResourcesParams): IO[ListResourcesResult] =
          IO.pure(ListResourcesResult(Nil, 0L, CacheScope.`private`))
        def read(params: ReadResourceParams): IO[ReadResourceResult | InputRequiredResult] =
          IO.pure(ReadResourceResult(List(ResourceContents.Text(params.uri, "fallback")), 0L, CacheScope.`private`))
      val combined = ResourceProvider.all(skillsResources, fallback)
      val meta     = RequestMeta(LatestProtocolVersion, ClientCapabilities())
      val missing  = ReadResourceParams("skill://sample/does-not-exist.md", meta)
      val invalid  = ReadResourceParams("skill://sample/../escape.md", meta)
      for
        c           <- client(server)
        wireMissing <- c.readResource("skill://sample/does-not-exist.md").attempt
        wireInvalid <- c.readResource("skill://sample/../escape.md").attempt
        directMiss  <- skillsResources.read(missing).attempt
        directBad   <- skillsResources.read(invalid).attempt
        fellThrough <- combined.read(missing)
        badBlocked  <- combined.read(invalid).attempt
      yield
        wireMissing match
          case Left(McpClientError.Rpc(error)) =>
            assertEquals(error.code, ErrorCode.InvalidParams)
            assert(error.isResourceNotFound, s"Expected isResourceNotFound=true, got $error")
            assertEquals(error.data.flatMap(_.hcursor.get[String]("uri").toOption), Some("skill://sample/does-not-exist.md"))
          case other => fail(s"Expected Rpc resourceNotFound error, got $other")
        wireInvalid match
          case Left(McpClientError.Rpc(error)) =>
            assertEquals(error.code, ErrorCode.InvalidParams)
            assert(!error.isResourceNotFound, s"Expected isResourceNotFound=false for invalid URI, got $error")
          case other => fail(s"Expected Rpc invalid URI error, got $other")
        directMiss match
          case Left(McpException(error)) =>
            assertEquals(error.code, ErrorCode.ResourceNotFound)
            assert(error.isResourceNotFound, s"Expected isResourceNotFound=true, got $error")
          case other => fail(s"Expected McpException.resourceNotFound, got $other")
        directBad match
          case Left(McpException(error)) =>
            assertEquals(error.code, ErrorCode.InvalidParams)
            assert(!error.isResourceNotFound, s"Expected isResourceNotFound=false for invalid URI, got $error")
          case other => fail(s"Expected McpException(InvalidParams), got $other")
        assertEquals(
          fellThrough.asInstanceOf[ReadResourceResult].contents,
          List(ResourceContents.Text("skill://sample/does-not-exist.md", "fallback"))
        )
        badBlocked match
          case Left(McpException(error)) =>
            assertEquals(error.code, ErrorCode.InvalidParams)
            assert(!error.isResourceNotFound)
          case other => fail(s"Expected invalid URI not to fall through, got $other")
    }
  }
