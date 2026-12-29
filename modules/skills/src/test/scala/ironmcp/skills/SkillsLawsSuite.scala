package ironmcp.skills

import cats.{Id, ~>}
import cats.effect.IO
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.laws.{Coverage, GenUtil, LawSuite, Laws, TestRuntime}
import ironmcp.protocol.*
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Locale

class SkillsLawsSuite extends LawSuite:

  // --- 1. Path-traversal safety ---

  private val validSegChar: Gen[Char] =
    Gen.oneOf(('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ Seq('_', '-', '~', '.'))

  private val genValidSegment: Gen[String] =
    Gen
      .choose(1, 10)
      .flatMap(n => Gen.listOfN(n, validSegChar).map(_.mkString))
      .suchThat(s => s != "." && s != "..")

  private val genValidPath: Gen[String] =
    Gen.choose(1, 4).flatMap(n => Gen.listOfN(n, genValidSegment).map(_.mkString("/")))

  private val genBadPath: Gen[(String, String)] =
    val dotDot = Gen.oneOf(
      "..",
      ".",
      "a/../b",
      "../a",
      "a/..",
      "a/./b",
      "./a",
      "a/."
    ).map("dot-dot" -> _)

    val emptySeg = Gen.oneOf(
      "",
      "/",
      "/a",
      "a/",
      "a//b",
      "a/b/"
    ).map("empty-segment" -> _)

    val backslashOrNul = Gen.oneOf(
      "a\\b",
      "..\\a",
      "a\u0000b",
      "a/b\u0000"
    ).map("backslash-or-nul" -> _)

    val queryOrFrag = Gen.oneOf(
      "a?x=1",
      "a#frag",
      "a/b?foo",
      "a/b#bar"
    ).map("query-or-frag" -> _)

    val pctEncoded = Gen.oneOf(
      "%2e%2e",
      "%2E%2E/secret",
      "a/%2e%2e/b",
      "a%2fb",
      "a%2Fb",
      "a%5cb",
      "a%5Cb",
      "a/%2e/b"
    ).map("pct-encoded" -> _)

    Gen.oneOf(dotDot, emptySeg, backslashOrNul, queryOrFrag, pctEncoded)

  private def pathTraversalProp(
      checkPath: String => Boolean,
      checkSkillUri: String => Boolean,
      checkSafeUri: String => Boolean,
      checkSafeDirUri: String => Boolean
  ): Prop =
    val genCase: Gen[(String, String, String, Boolean)] = Gen.frequency(
      2 -> genValidPath.flatMap(p => Gen.oneOf("skill", "https", "file").map(sch => ("valid", p, s"$sch://$p", true))),
      5 -> genBadPath.flatMap { case (kind, p) =>
        Gen.oneOf("skill", "https", "file").map(sch => (kind, p, s"$sch://$p", false))
      }
    )

    forAll(genCase) { case (kind, rawPath, uri, expectValid) =>
      val pathOk  = checkPath(rawPath) == expectValid
      val skillOk = checkSkillUri(s"skill://$rawPath") == expectValid
      val safeOk  = checkSafeUri(uri) == expectValid
      val dirOk   = checkSafeDirUri(uri) == expectValid
      val dirImplies = !checkSafeDirUri(uri) || (checkSafeUri(uri) && !uri.endsWith("/"))
      val trailingDirRejected = !checkSafeDirUri(s"$uri/")
      Laws.tag(kind)(
        Prop(pathOk && skillOk && safeOk && dirOk && dirImplies && trailingDirRejected) :|
          s"kind=$kind path='$rawPath' uri='$uri': path=${checkPath(rawPath)} skill=${checkSkillUri(s"skill://$rawPath")} safe=${checkSafeUri(uri)} dir=${checkSafeDirUri(uri)}"
      )
    }

  propertyWithCoverage(
    "validPath, validSkillUri, isSafeUri, and isSafeDirectoryUri reject traversal, NUL, delimiters, and pct-encoded escapes",
    Coverage.atLeast("valid", 0.1),
    Coverage.atLeast("dot-dot", 0.05),
    Coverage.atLeast("empty-segment", 0.05),
    Coverage.atLeast("backslash-or-nul", 0.05),
    Coverage.atLeast("query-or-frag", 0.05),
    Coverage.atLeast("pct-encoded", 0.05)
  ) {
    pathTraversalProp(
      SkillCatalog.validPath,
      SkillCatalog.validSkillUri,
      McpSkills.isSafeUri,
      McpSkills.isSafeDirectoryUri
    )
  }

  // --- 2. Static catalog scoping & DynamicSkill ReadDirectory containment ---

  private def deleteRecursively(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try
        val paths = scala.collection.mutable.ArrayBuffer.empty[Path]
        val it    = stream.iterator()
        while it.hasNext do paths += it.next()
        paths.reverseIterator.foreach { p =>
          val _ = Files.deleteIfExists(p)
        }
      finally stream.close()

  private def writeSkillDir(base: Path, name: String, extraFiles: List[String]): Path =
    val dir = base.resolve(name)
    val _   = Files.createDirectories(dir)
    val md  = s"---\nname: $name\ndescription: Skill $name\n---\n# $name\n"
    val _   = Files.write(dir.resolve("SKILL.md"), md.getBytes(UTF_8))
    extraFiles.foreach { f =>
      val _ = Files.write(dir.resolve(f), s"content-$f".getBytes(UTF_8))
    }
    dir

  propertyWithCoverage(
    "Static SkillCatalog visibility holds iff EVERY file in the skill manifest satisfies allows",
    Coverage.atLeast("all-files-allowed", 0.15),
    Coverage.atLeast("partial-file-denied", 0.3)
  ) {
    val skillNames = List("alpha", "beta", "gamma")
    val genFlags: Gen[List[(String, Boolean, Boolean)]] =
      Gen.sequence[List[(String, Boolean, Boolean)], (String, Boolean, Boolean)](
        skillNames.map(n => Gen.zip(Gen.const(n), Gen.oneOf(true, false), Gen.oneOf(true, false)))
      )

    forAll(genFlags) { config =>
      val tmp = Files.createTempDirectory("ironmcp-skills-law-")
      try
        val dirs = config.map { case (name, _, _) => name -> writeSkillDir(tmp, name, List("extra.md")) }
        val catalog = TestRuntime.run(SkillCatalog.load[IO](dirs*))

        val allowedUris: Set[String] = config.flatMap { case (name, allowMd, allowExtra) =>
          (if allowMd then List(s"skill://$name/SKILL.md") else Nil) ++
            (if allowExtra then List(s"skill://$name/extra.md") else Nil)
        }.toSet

        val interp = catalog.forCaller[Id](uri => allowedUris.contains(uri: String))

        val expectedVisible = config.collect { case (name, true, true) => s"skill://$name/SKILL.md" }.sorted
        val listed          = interp(SkillOp.ListPage(None)).fold(_ => Nil, _.skills.map(_.uri: String))
        val getChecks = config.forall { case (name, allowMd, allowExtra) =>
          val u: Uri = s"skill://$name/SKILL.md".assume
          val got    = interp(SkillOp.Get(u))
          got.isDefined == (allowMd && allowExtra)
        }
        val readChecks = config.forall { case (name, allowMd, allowExtra) =>
          val mdOk    = interp(SkillOp.ReadFile(s"skill://$name/SKILL.md".assume)).isDefined == allowMd
          val extraOk = interp(SkillOp.ReadFile(s"skill://$name/extra.md".assume)).isDefined == allowExtra
          mdOk && extraOk
        }

        val hasFull    = config.exists { case (_, a, b) => a && b }
        val hasPartial = config.exists { case (_, a, b) => a != b }
        Prop.classify(hasFull, "all-files-allowed")(
          Prop.classify(hasPartial, "partial-file-denied")(
            Prop(listed == expectedVisible && getChecks && readChecks) :|
              s"listed=$listed expected=$expectedVisible getChecks=$getChecks readChecks=$readChecks"
          )
        )
      finally deleteRecursively(tmp)
    }
  }

  private def dynamicContainmentProp(
      readDir: (List[Resource], Uri => Boolean) => List[String]
  ): Prop =
    val root = "skill://demo"
    val genChild: Gen[(String, Resource)] = Gen.oneOf(
      Gen.oneOf("a.md", "b.md", "c.md", "d.md").map(f => "direct" -> Resource(s"$root/$f".assume, f.assume)),
      Gen.oneOf("sub", "templates").map(d => "direct-dir" -> McpSkills.directoryResource(s"$root/$d".assume, d.assume)),
      Gen.const("grandchild" -> Resource(s"$root/sub/nested.md".assume, "nested.md".assume)),
      Gen.const("sibling-escape" -> Resource("skill://other/secret.md".assume, "secret.md".assume)),
      Gen.const("traversal" -> Resource(s"$root/../escape.md".assume, "escape.md".assume)),
      Gen.const("wrong-scheme" -> Resource("https://evil.example/x".assume, "x".assume))
    )

    forAll(
      Gen.choose(1, 14).flatMap(n => Gen.listOfN(n, genChild)),
      Gen.oneOf(true, false),
      Gen.oneOf(true, false)
    ) { (rawPairs, allowA, allowSub) =>
      val rawChildren = rawPairs.map(_._2)
      val allows: Uri => Boolean = { uri =>
        val s: String = uri
        if s == s"$root/SKILL.md" then true
        else if s == s"$root/a.md" then allowA
        else if s == s"$root/sub/" then allowSub
        else true
      }

      val actual = readDir(rawChildren, allows)

      val expected = rawChildren
        .filter { child =>
          val u: String = child.uri
          val isDirect  = SkillCatalog.validSkillUri(u) && u.startsWith(s"$root/") && !u.stripPrefix(s"$root/").contains("/")
          val isDir     = child.mimeType.contains(McpSkills.directoryMimeType)
          val permitted = if isDir then allows(s"$u/".assume) else allows(child.uri)
          isDirect && permitted
        }
        .map(_.uri: String)
        .distinct
        .sorted

      val hadEscape = rawPairs.exists { case (k, _) => k == "grandchild" || k == "sibling-escape" || k == "traversal" || k == "wrong-scheme" }
      val hadDirect = rawPairs.exists { case (k, _) => k == "direct" || k == "direct-dir" }

      Prop.classify(hadEscape, "had-escaped-child")(
        Prop.classify(hadDirect, "had-direct-child")(
          Prop(actual == expected) :| s"actual=$actual != expected=$expected"
        )
      )
    }

  propertyWithCoverage(
    "DynamicSkill ReadDirectory filters out non-direct, invalid, escaped, and disallowed children, deduplicating and sorting",
    Coverage.atLeast("had-escaped-child", 0.5),
    Coverage.atLeast("had-direct-child", 0.5)
  ) {
    dynamicContainmentProp { (rawChildren, allows) =>
      val dyn = DynamicSkill.simple[Id](
        path = "demo",
        description = "Dynamic containment test skill",
        readFile = (_, _) => None,
        readDirectory = (_, _) => Some(rawChildren)
      )
      val interp = SkillCatalog.dynamicForCaller[Id](allows, dyn)
      interp(SkillOp.ReadDirectory("skill://demo", None)).fold(_ => Nil, _.resources.map(_.uri: String))
    }
  }

  // --- 3. Pagination completeness & invalid-cursor rejection ---

  private def walkAllSkills(interp: SkillOp ~> Id): Either[JsonRpcError, List[String]] =
    def loop(cursor: Option[Cursor], acc: List[String], guard: Int): Either[JsonRpcError, List[String]] =
      if guard <= 0 then Left(JsonRpcError(ErrorCode.InternalError, "pagination did not terminate"))
      else
        interp(SkillOp.ListPage(cursor)).flatMap { page =>
          val uris = page.skills.map(_.uri: String)
          page.nextCursor match
            case None       => Right(acc ++ uris)
            case Some(next) => loop(Some(next), acc ++ uris, guard - 1)
        }
    loop(None, Nil, 20)

  private def walkAllDirectory(interp: SkillOp ~> Id, dirUri: Uri): Either[JsonRpcError, List[String]] =
    def loop(cursor: Option[Cursor], acc: List[String], guard: Int): Either[JsonRpcError, List[String]] =
      if guard <= 0 then Left(JsonRpcError(ErrorCode.InternalError, "pagination did not terminate"))
      else
        interp(SkillOp.ReadDirectory(dirUri, cursor)).flatMap { page =>
          val uris = page.resources.map(_.uri: String)
          page.nextCursor match
            case None       => Right(acc ++ uris)
            case Some(next) => loop(Some(next), acc ++ uris, guard - 1)
        }
    loop(None, Nil, 20)

  private val genPaginationCount: Gen[Int] =
    GenUtil.tiered(
      boundary = Gen.oneOf(0, 1, 49, 50, 51, 100, 101),
      nearMiss = Gen.oneOf(2, 48, 52, 99, 115),
      arbitrary = Gen.choose(0, 125)
    )

  propertyWithCoverage(
    "SkillOp.ListPage pagination visits every visible skill exactly once in sorted order and rejects invalid cursors",
    Coverage.atLeast("empty-or-boundary", 0.08),
    Coverage.atLeast("single-page", 0.15),
    Coverage.atLeast("multi-page", 0.25)
  ) {
    forAll(genPaginationCount, Gen.alphaNumStr.suchThat(_.nonEmpty)) { (count, badCursorRaw) =>
      val skills = (0 until count).toList.map { i =>
        val name = f"skill-$i%03d"
        DynamicSkill.simple[Id](
          path = name,
          description = s"Skill $i",
          readFile = (_, _) => None,
          readDirectory = (_, _) => Some(Nil)
        )
      }
      val interp   = SkillCatalog.dynamic[Id](skills*)
      val expected = skills.map(_.skill.uri: String).sorted
      val walked   = walkAllSkills(interp)

      val badCursor: Cursor = s"definitely-invalid-cursor-$badCursorRaw".assume
      val badRes            = interp(SkillOp.ListPage(Some(badCursor)))
      val badRejected = badRes match
        case Left(err) => err.code == ErrorCode.InvalidParams
        case Right(_)  => false

      val bucket =
        if count == 0 || count == 50 || count == 100 then "empty-or-boundary"
        else if count < 50 then "single-page"
        else "multi-page"

      Laws.tag(bucket)(
        Prop(walked == Right(expected) && badRejected) :|
          s"count=$count walked=${walked.map(_.size)} expected=${expected.size} badRes=$badRes"
      )
    }
  }

  propertyWithCoverage(
    "SkillOp.ReadDirectory pagination visits every direct child exactly once in sorted order and rejects invalid cursors",
    Coverage.atLeast("single-page", 0.2),
    Coverage.atLeast("multi-page", 0.3)
  ) {
    forAll(genPaginationCount, Gen.alphaNumStr.suchThat(_.nonEmpty)) { (count, badCursorRaw) =>
      val children = (0 until count).toList.map { i =>
        val file = f"file-$i%03d.md"
        Resource(s"skill://pag/$file".assume, file.assume)
      }
      val dyn = DynamicSkill.simple[Id](
        path = "pag",
        description = "Dir pagination skill",
        readFile = (_, _) => None,
        readDirectory = (_, _) => Some(children.reverse) // intentionally unsorted
      )
      val interp   = SkillCatalog.dynamic[Id](dyn)
      val walked   = walkAllDirectory(interp, "skill://pag")
      val expected = children.map(_.uri: String).sorted

      val badCursor: Cursor = s"bad-dir-cursor-$badCursorRaw".assume
      val badRes            = interp(SkillOp.ReadDirectory("skill://pag", Some(badCursor)))
      val badRejected = badRes match
        case Left(err) => err.code == ErrorCode.InvalidParams
        case Right(_)  => false

      Prop.classify(count <= 50, "single-page", "multi-page")(
        Prop(walked == Right(expected) && badRejected) :|
          s"dir count=$count walked=${walked.map(_.size)} badRes=$badRes"
      )
    }
  }

  // --- Negative controls (broken mutants) ---

  assertLawRejects(
    "negative control: path validator forgetting percent-encoded escape check fails path-traversal law",
    pathTraversalProp(
      checkPath = p => p.nonEmpty && !p.contains("..") && !p.contains("\\") && !p.contains("\u0000") && !p.contains("?") && !p.contains("#") && !p.startsWith("/") && !p.endsWith("/") && !p.contains("//") && p != ".",
      checkSkillUri = u => u.startsWith("skill://"),
      checkSafeUri = u => u.contains("://") && !u.toLowerCase(Locale.ROOT).contains(".."),
      checkSafeDirUri = u => !u.endsWith("/") && u.contains("://")
    )
  )

  assertLawRejects(
    "negative control: ReadDirectory skipping direct-child containment check fails containment law",
    dynamicContainmentProp { (rawChildren, allows) =>
      rawChildren.filter(c => allows(c.uri)).map(_.uri: String).distinct.sorted
    }
  )
