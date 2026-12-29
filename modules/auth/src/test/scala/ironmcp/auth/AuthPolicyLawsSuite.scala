package ironmcp
package auth

import cats.effect.{IO, Ref}
import io.circe.{Decoder, Json}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.laws.*
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

class AuthPolicyLawsSuite extends LawSuite:

  final case class NoArgs(@annotation.unused dummy: Option[String] = None) derives Decoder, JsonSchemaOf

  private val meta = RequestMeta(LatestProtocolVersion, ClientCapabilities.none)

  private val scopePool: List[String] =
    List("mcp:read", "mcp:write", "mcp:export", "mcp:admin", "events:orders", "events:alerts")

  private val genScope: Gen[String] =
    Gen.frequency(
      7 -> Gen.oneOf(scopePool),
      3 -> Gen.alphaLowerStr.suchThat(_.nonEmpty).map(s => s"s:${s.take(8)}")
    )

  private val genScopes: Gen[Set[String]] =
    Gen.frequency(
      2 -> Gen.const(Set.empty[String]),
      8 -> Gen.choose(1, 4).flatMap(n => Gen.listOfN(n, genScope).map(_.toSet))
    )

  private val genAccess: Gen[Access] =
    Gen.frequency(
      2 -> Gen.const(Access.Public),
      2 -> Gen.const(Access.SignedIn),
      6 -> genScopes.map(Access.Scopes(_))
    )

  private val genOptionAccess: Gen[Option[Access]] =
    Gen.frequency(
      2 -> Gen.const(None),
      8 -> genAccess.map(Some(_))
    )

  private given Shrink[Access] = Shrink.withLazyList[Access] {
    case Access.Public         => LazyList.empty
    case Access.Scopes(scopes) =>
      if scopes.isEmpty then LazyList(Access.Public)
      else LazyList(Access.Public, Access.SignedIn) #::: scopes.to(LazyList).map(s => Access.Scopes(scopes - s))
  }

  private val genClaims: Gen[TokenClaims] =
    for
      scopes <- genScopes
      sub    <- Gen.oneOf(Some("alice"), Some("bob"), Some("svc"), None)
      jkt    <- Gen.oneOf(None, Some("thumb-1"))
      raw     = jkt.fold(Json.obj())(j => Json.obj("cnf" -> Json.obj("jkt" -> j.asJson)))
    yield TokenClaims(
      iss = "https://idp.example",
      sub = sub,
      aud = List("https://mcp.example/mcp"),
      exp = 10000L,
      scope = Option.when(scopes.nonEmpty)(scopes.toList.sorted.mkString(" ")),
      rawJson = raw
    )

  private val genCaller: Gen[Option[TokenClaims]] =
    Gen.frequency(3 -> Gen.const(None), 7 -> genClaims.map(Some(_)))

  private val toolNames: List[String] =
    List("read_summary", "export_data", "delete_row", "run_query", "health", "unlock_read", "unlock_export", "unlock_all")

  private val genToolName: Gen[String] = Gen.oneOf(toolNames)

  private val uriPrefixes: List[String] =
    List("ui://", "ui://app/", "ui://app/admin/", "file:///ok/", "file:///ok/sub/", "file:///secret/", "data://")

  private val genUri: Gen[String] =
    for
      prefix <- Gen.oneOf(uriPrefixes :+ "other://")
      suffix <- Gen.oneOf("", "index.html", "a", "sub/x", "deep/item.json")
    yield s"$prefix$suffix"

  private val promptNames: List[String] = List("summarize", "audit", "draft", "translate")
  private val eventNames: List[String]  = List("orders.placed", "alerts.fired", "users.joined", "audit.log")
  private val otherMethods: List[String] =
    AuthPolicy.ListingMethods.toList ++ List("tasks/get", "tasks/list", "subscriptions/listen", "ping", "skills/get", "custom/op")

  private val genTarget: Gen[Target] =
    Gen.oneOf(
      genToolName.map(Target.Tool(_)),
      genUri.map(Target.Resource(_)),
      Gen.oneOf(promptNames).map(Target.Prompt(_)),
      Gen.zip(Gen.oneOf(eventNames), Gen.oneOf(false, true)).map((n, w) => Target.Event(n, w)),
      Gen.oneOf(Target.NamedMethods.toList ++ otherMethods).map(Target.Method(_))
    )

  private val genPolicy: Gen[AuthPolicy] =
    for
      toolEntries     <- Gen.listOf(Gen.zip(genToolName, genAccess)).map(_.take(6))
      resourceEntries <- Gen.listOf(Gen.zip(Gen.oneOf(uriPrefixes), genAccess)).map(_.take(6))
      promptEntries   <- Gen.listOf(Gen.zip(Gen.oneOf(promptNames), genAccess)).map(_.take(4))
      eventEntries    <- Gen.listOf(Gen.zip(Gen.oneOf(eventNames), genAccess)).map(_.take(4))
      methodEntries   <- Gen.listOf(Gen.zip(Gen.oneOf(otherMethods ++ Target.NamedMethods.toList), genAccess)).map(_.take(4))
      defaultMethod   <- genAccess
      openListing     <- Gen.oneOf(false, true)
    yield
      val base = AuthPolicy(methods = defaultMethod)
      val withTools = toolEntries.foldLeft(base) { case (p, (n, a)) => p.tool(n, a) }
      val withRes   = resourceEntries.foldLeft(withTools) { case (p, (u, a)) => p.resource(u, a) }
      val withPr    = promptEntries.foldLeft(withRes) { case (p, (n, a)) => p.prompt(n, a) }
      val withEv    = eventEntries.foldLeft(withPr) { case (p, (n, a)) => p.event(n, a) }
      val withM     = methodEntries.foldLeft(withEv) { case (p, (m, a)) => p.method(m, a) }
      if openListing then withM.publicListing else withM

  private def makeTool(name: String): McpTool[IO] =
    val refined = name.refineEither[ToolNameC].fold(e => throw new IllegalArgumentException(e), identity)
    McpTool[NoArgs](refined, "test tool".assume[Not[Empty]])(_ => IO.pure("ok"))

  // ---------------------------------------------------------------------------
  // Algebraic Laws on Access & Option[Access]
  // ---------------------------------------------------------------------------

  checkLaws(
    AlgebraicLaws.boundedMeetSemilattice(
      "Option[Access].restrict",
      genOptionAccess,
      top = Some(Access.Public),
      bottom = None
    )(Access.restrict)
  )

  checkLaws(
    AlgebraicLaws.commutativeMonoid("Access.and", genAccess, empty = Access.Public)(_.and(_)) ++
      AlgebraicLaws.idempotent("Access.and-idempotent", genAccess)(a => a.and(a))
  )

  checkLaws(
    AlgebraicLaws.roundTrip("Access JSON", genAccess)(_.asJson, _.as[Access])
  )

  propertyWithCoverage(
    "Access.allows is a homomorphism from (Access, and) to (Boolean, &&)",
    Coverage.hit("both-true"),
    Coverage.hit("one-false"),
    Coverage.hit("both-false")
  ) {
    forAll(genAccess, genAccess, genCaller) { (a, b, caller) =>
      val lhs = a.and(b).allows(caller)
      val la  = a.allows(caller)
      val lb  = b.allows(caller)
      val rhs = la && lb
      Prop.classify(la && lb, "both-true")(
        Prop.classify(la != lb, "one-false")(
          Prop.classify(!la && !lb, "both-false")(
            Prop(lhs == rhs) :| s"($a and $b).allows($caller) = $lhs != $rhs"
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Fail-Closed Absorption, Named-Method Non-Fallback, Webhook Non-Publicity
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "AuthPolicy fail-closed absorption: None access denies every caller; empty AuthPolicy denies named targets",
    Coverage.hit("unlisted-denied"),
    Coverage.hit("listed-allowed"),
    Coverage.hit("listed-denied")
  ) {
    forAll(genPolicy, genTarget, genCaller) { (policy, target, caller) =>
      val acc     = policy.access(target)
      val allowed = policy.allows(target, caller)
      val emptyOk = target match
        case Target.Method(m) if !Target.NamedMethods.contains(m) =>
          AuthPolicy().access(target) == Some(Access.SignedIn)
        case _ =>
          AuthPolicy().access(target).isEmpty && !AuthPolicy().allows(target, caller)
      val absorptionOk = acc.isDefined || !allowed
      Prop.classify(acc.isEmpty, "unlisted-denied")(
        Prop.classify(acc.isDefined && allowed, "listed-allowed")(
          Prop.classify(acc.isDefined && !allowed, "listed-denied")(
            Prop(absorptionOk && emptyOk) :| s"acc=$acc allowed=$allowed emptyOk=$emptyOk target=$target"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "AuthPolicy named-method non-fallback: NamedMethods never resolve even after .method(m, Public)",
    Coverage.hit("named-method-denied"),
    Coverage.hit("blank-name-maps-to-method")
  ) {
    forAll(genPolicy, Gen.oneOf(Target.NamedMethods.toList), genAccess, genCaller, Gen.oneOf(None, Some(""))) {
      (policy, m, overrideAccess, caller, missingName) =>
        val widened = policy.method(m, overrideAccess).method(m, Access.Public).publicListing
        val target  = Target.of(m, missingName)
        val noAccess = widened.access(Target.Method(m)).isEmpty && widened.access(target).isEmpty
        val denied   = !widened.allows(Target.Method(m), caller) && !widened.allows(target, caller)
        Prop.classify(noAccess && denied, "named-method-denied")(
          Prop.classify(target == Target.Method(m), "blank-name-maps-to-method")(
            Prop(noAccess && denied && target == Target.Method(m)) :| s"m=$m target=$target"
          )
        )
    }
  }

  propertyWithCoverage(
    "AuthPolicy webhook non-publicity: webhookMutation = true never resolves to Some(Access.Public)",
    Coverage.hit("upgraded-from-public"),
    Coverage.hit("non-public-preserved"),
    Coverage.hit("unlisted-event")
  ) {
    forAll(genPolicy, Gen.oneOf(eventNames), genCaller) { (policy, ev, caller) =>
      val plain   = policy.access(Target.Event(ev, webhookMutation = false))
      val webhook = policy.access(Target.Event(ev, webhookMutation = true))
      val neverPublic = webhook != Some(Access.Public)
      val expected = plain match
        case Some(Access.Public) => Some(Access.SignedIn)
        case other               => other
      val anonymousDenied = !policy.allows(Target.Event(ev, webhookMutation = true), None)
      val callerConsistency =
        if caller.isEmpty then !policy.allows(Target.Event(ev, webhookMutation = true), caller)
        else true
      Prop.classify(plain.contains(Access.Public), "upgraded-from-public")(
        Prop.classify(plain.exists(_ != Access.Public), "non-public-preserved")(
          Prop.classify(plain.isEmpty, "unlisted-event")(
            Prop(neverPublic && webhook == expected && anonymousDenied && callerConsistency) :|
              s"ev=$ev plain=$plain webhook=$webhook"
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Scope & Identity Monotonicity
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "Access and AuthPolicy are monotone in identity (None <= Some) and granted scopes (s1 subset s2)",
    Coverage.hit("identity-gained"),
    Coverage.hit("scope-gained"),
    Coverage.hit("both-allowed"),
    Coverage.hit("both-denied")
  ) {
    forAll(genPolicy, genTarget, genScopes, genScopes) { (policy, target, baseScopes, extraScopes) =>
      val s1 = baseScopes
      val s2 = baseScopes ++ extraScopes
      val c1 = TokenClaims("https://idp.example", Some("u"), List("https://mcp.example/mcp"), exp = 10000L, scope = Option.when(s1.nonEmpty)(s1.mkString(" ")))
      val c2 = TokenClaims("https://idp.example", Some("u"), List("https://mcp.example/mcp"), exp = 10000L, scope = Option.when(s2.nonEmpty)(s2.mkString(" ")))
      val anonOk = policy.allows(target, None)
      val c1Ok   = policy.allows(target, Some(c1))
      val c2Ok   = policy.allows(target, Some(c2))
      val idMono    = !anonOk || c1Ok
      val scopeMono = !c1Ok || c2Ok
      Prop.classify(!anonOk && c1Ok, "identity-gained")(
        Prop.classify(!c1Ok && c2Ok, "scope-gained")(
          Prop.classify(c1Ok && c2Ok, "both-allowed")(
            Prop.classify(!c1Ok && !c2Ok, "both-denied")(
              Prop(idMono && scopeMono) :| s"anon=$anonOk c1=$c1Ok c2=$c2Ok target=$target"
            )
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Resource Longest-Prefix & Last-Wins Override Law ([GAP #1])
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "AuthPolicy resource lookup: longest matching prefix wins regardless of order, and duplicate prefixes are last-wins",
    Coverage.hit("longer-prefix-wins"),
    Coverage.hit("duplicate-last-wins"),
    Coverage.hit("stale-scope-dropped")
  ) {
    val genPrefixPair: Gen[(String, String, String)] =
      Gen.oneOf(
        ("ui://", "ui://app/", "ui://app/index.html"),
        ("ui://app/", "ui://app/admin/", "ui://app/admin/panel.html"),
        ("file:///", "file:///ok/", "file:///ok/a.txt"),
        ("file:///ok/", "file:///ok/sub/", "file:///ok/sub/doc.md"),
        ("data://", "data://tenant/", "data://tenant/123")
      )
    forAll(genPrefixPair, genAccess, genAccess, genAccess) { case ((shortP, longP, uri), a1, a2, a3) =>
      val order1 = AuthPolicy().resource(shortP, a1).resource(longP, a2)
      val order2 = AuthPolicy().resource(longP, a2).resource(shortP, a1)
      val longestOk =
        order1.access(Target.Resource(uri)).contains(a2) &&
          order2.access(Target.Resource(uri)).contains(a2)

      val viaMethod = AuthPolicy().resource(shortP, a1).resource(shortP, a3)
      val viaCtor   = AuthPolicy(resources = List(shortP -> a1, shortP -> a3))
      val lastWinsOk =
        viaMethod.access(Target.Resource(uri)).contains(a3) &&
          viaCtor.access(Target.Resource(uri)).contains(a3)

      val staleCheck = AuthPolicy().resource(shortP, Access.Scopes(Set("stale:only"))).resource(shortP, Access.Public)
      val noStaleScope = !staleCheck.scopes.contains("stale:only")

      Prop.classify(a1 != a2, "longer-prefix-wins")(
        Prop.classify(a1 != a3, "duplicate-last-wins")(
          Prop.classify(noStaleScope, "stale-scope-dropped")(
            Prop(longestOk && lastWinsOk && noStaleScope) :|
              s"shortP=$shortP longP=$longP a1=$a1 a2=$a2 a3=$a3"
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Access Tool-Meta Round-Trip & undeclared Soundness
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "Access.of round-trips withAccess and AuthPolicy.undeclared matches tools denied to every caller",
    Coverage.hit("has-undeclared"),
    Coverage.hit("all-declared")
  ) {
    val genAnnotated: Gen[(McpTool[IO], Option[Access])] =
      for
        name <- genToolName
        acc  <- genOptionAccess
        base  = makeTool(name)
        tool  = acc.fold(base)(base.withAccess)
      yield (tool, acc)

    forAll(Gen.nonEmptyListOf(genAnnotated).map(_.distinctBy(_._1.definition.name: String).take(6)), genCaller) { (pairs, caller) =>
      val metaRoundTrip = pairs.forall { (t, expected) => Access.of(t.definition) == expected }
      val tools         = pairs.map(_._1)
      val policy        = AuthPolicy.fromTools(tools*)
      val undeclaredSet = policy.undeclared(tools*).toSet
      val expectedUndeclared = pairs.collect { case (t, None) => t.definition.name: String }.toSet
      val soundness = tools.forall { t =>
        val name       = t.definition.name: String
        val isUndecl   = undeclaredSet.contains(name)
        val neverAllow = policy.access(Target.Tool(name)).isEmpty && !policy.allows(Target.Tool(name), caller)
        isUndecl == neverAllow
      }
      Prop.classify(undeclaredSet.nonEmpty, "has-undeclared")(
        Prop.classify(undeclaredSet.isEmpty, "all-declared")(
          Prop(metaRoundTrip && undeclaredSet == expectedUndeclared && soundness)
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // ScopedTools / ScopedResources / ScopedPrompts Consistency & Private Cache
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "ScopedTools/ScopedResources/ScopedPrompts enforce list-vs-call consistency, never invoke underlying when denied, and force private cacheScope",
    Coverage.hit("tool-allowed"),
    Coverage.hit("tool-denied"),
    Coverage.hit("resource-allowed"),
    Coverage.hit("resource-denied"),
    Coverage.hit("prompt-allowed"),
    Coverage.hit("prompt-denied")
  ) {
    forAll(genPolicy, genCaller, genToolName, genUri, Gen.oneOf(promptNames)) { (policy, caller, callToolName, readUri, getPromptName) =>
      val outcome = TestRuntime.run(
        for
          toolCalls <- Ref.of[IO, Int](0)
          resReads  <- Ref.of[IO, Int](0)
          prGets    <- Ref.of[IO, Int](0)
          underlyingTools = new ToolProvider[IO]:
            def list(params: ListToolsParams): IO[ListToolsResult] =
              IO.pure(ListToolsResult(toolNames.map(n => makeTool(n).definition), 60000L, CacheScope.`public`))
            def call(params: CallToolParams): IO[CallToolResult | InputRequiredResult] =
              toolCalls.update(_ + 1).as(CallToolResult(List(ContentBlock.Text("ok")), isError = Some(false)))
            override def callEmitting(params: CallToolParams, emit: Emit[IO]): IO[CallToolResult | InputRequiredResult] =
              call(params)
          underlyingResources = new ResourceProvider[IO]:
            private val uris = List("ui://a", "ui://app/b", "file:///ok/x", "file:///secret/y", "other://z")
            def list(params: ListResourcesParams): IO[ListResourcesResult] =
              IO.pure(ListResourcesResult(uris.map(u => Resource(u.assume[Not[Empty]], "r".assume[Not[Empty]])), 60000L, CacheScope.`public`))
            def read(params: ReadResourceParams): IO[ReadResourceResult | InputRequiredResult] =
              resReads.update(_ + 1).as(ReadResourceResult(List(ResourceContents.Text(params.uri, "body")), 60000L, CacheScope.`public`))
            override def templates(params: ListResourcesParams): IO[ListResourceTemplatesResult] =
              IO.pure(ListResourceTemplatesResult(List(ResourceTemplate("file:///ok/{x}", "tpl")), 60000L, CacheScope.`public`))
          underlyingPrompts = new PromptProvider[IO]:
            def list(params: ListPromptsParams): IO[ListPromptsResult] =
              IO.pure(ListPromptsResult(promptNames.map(n => Prompt(n.assume[Not[Empty]])), 60000L, CacheScope.`public`))
            def get(params: GetPromptParams): IO[GetPromptResult | InputRequiredResult] =
              prGets.update(_ + 1).as(GetPromptResult(messages = List(PromptMessage(Role.user, ContentBlock.Text("hi")))))

          st = ScopedTools[IO](underlyingTools, policy, caller)
          sr = new ScopedResources[IO](underlyingResources, policy, caller)
          sp = new ScopedPrompts[IO](underlyingPrompts, policy, caller)

          tl     <- st.list(ListToolsParams(meta))
          tcRes  <- st.call(CallToolParams(callToolName.assume[ToolNameC], meta))
          tcEm   <- st.callEmitting(CallToolParams(callToolName.assume[ToolNameC], meta), Emit.none[IO])
          tcCnt  <- toolCalls.get

          rl     <- sr.list(ListResourcesParams(meta))
          rt     <- sr.templates(ListResourcesParams(meta))
          rrRes  <- sr.read(ReadResourceParams(readUri.assume[Not[Empty]], meta)).attempt
          rrCnt  <- resReads.get

          pl     <- sp.list(ListPromptsParams(meta))
          pgRes  <- sp.get(GetPromptParams(getPromptName.assume[Not[Empty]], meta)).attempt
          pgCnt  <- prGets.get
        yield
          val tAllowed = policy.allows(Target.Tool(callToolName), caller)
          val rAllowed = policy.allows(Target.Resource(readUri), caller)
          val pAllowed = policy.allows(Target.Prompt(getPromptName), caller)

          val toolsListOk =
            tl.cacheScope == CacheScope.`private` &&
              tl.tools.map(_.name: String).toSet == toolNames.filter(n => policy.allows(Target.Tool(n), caller)).toSet
          val toolCallOk =
            if tAllowed then
              tcCnt == 2 &&
                tcRes.asInstanceOf[CallToolResult].isError.contains(false) &&
                tcEm.asInstanceOf[CallToolResult].isError.contains(false)
            else
              tcCnt == 0 &&
                tcRes.asInstanceOf[CallToolResult].isError.contains(true) &&
                tcEm.asInstanceOf[CallToolResult].isError.contains(true)

          val resUris = List("ui://a", "ui://app/b", "file:///ok/x", "file:///secret/y", "other://z")
          val resListOk =
            rl.cacheScope == CacheScope.`private` &&
              rt.cacheScope == CacheScope.`private` &&
              rl.resources.map(_.uri: String).toSet == resUris.filter(u => policy.allows(Target.Resource(u), caller)).toSet
          val resReadOk =
            if rAllowed then rrCnt == 1 && rrRes.isRight
            else
              rrCnt == 0 && rrRes.left.exists {
                case e: McpException => e.error.code == ErrorCode.ResourceNotFound
                case _               => false
              }

          val prListOk =
            pl.cacheScope == CacheScope.`private` &&
              pl.prompts.map(_.name: String).toSet == promptNames.filter(n => policy.allows(Target.Prompt(n), caller)).toSet
          val prGetOk =
            if pAllowed then pgCnt == 1 && pgRes.isRight
            else
              pgCnt == 0 && pgRes.left.exists {
                case e: McpException => e.error.code == ErrorCode.InvalidParams && e.error.message == "Unknown prompt"
                case _               => false
              }

          (toolsListOk && toolCallOk && resListOk && resReadOk && prListOk && prGetOk, tAllowed, rAllowed, pAllowed)
      )
      val (ok, tAllowed, rAllowed, pAllowed) = outcome
      Prop.classify(tAllowed, "tool-allowed", "tool-denied")(
        Prop.classify(rAllowed, "resource-allowed", "resource-denied")(
          Prop.classify(pAllowed, "prompt-allowed", "prompt-denied")(
            Prop(ok)
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // SessionTools.session Exact Disjoint Sorted Partition Law
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "SessionTools.session produces an exact disjoint sorted partition of non-unlocker policy tools",
    Coverage.hit("has-unlocked"),
    Coverage.hit("has-locked"),
    Coverage.hit("has-unlocker-match")
  ) {
    forAll(genPolicy, genCaller) { (policy, caller) =>
      val s         = SessionTools.session(caller, policy)
      val nonUnlock = policy.tools.keySet.filterNot(_.startsWith(SessionTools.UnlockPrefix))
      val unlockedS = s.unlocked.toSet
      val lockedN   = s.locked.map(_.name)
      val lockedS   = lockedN.toSet

      val sortedDistinct =
        s.unlocked == s.unlocked.distinct.sorted &&
          lockedN == lockedN.distinct.sorted
      val disjointPartition =
        (unlockedS intersect lockedS).isEmpty &&
          (unlockedS union lockedS) == nonUnlock
      val membershipExact =
        nonUnlock.forall(n => unlockedS.contains(n) == policy.allows(Target.Tool(n), caller))
      val lockedDetailsOk = s.locked.forall { lt =>
        val expectedNeeds = policy.tools.get(lt.name).map(_.required.toList.sorted).getOrElse(Nil)
        val unlockerValid = lt.unlockWith.forall { u =>
          u.startsWith(SessionTools.UnlockPrefix) &&
            lt.needs.nonEmpty &&
            policy.tools.get(u).exists(a => lt.needs.toSet.subsetOf(a.required))
        }
        lt.needs == expectedNeeds && unlockerValid
      }
      val metaFieldsOk =
        s.signedIn == caller.isDefined &&
          s.scopes == caller.fold(Nil)(_.scopes.toList.sorted) &&
          s.keyBound == caller.exists(_.boundKeyThumbprint.isDefined)

      Prop.classify(s.unlocked.nonEmpty, "has-unlocked")(
        Prop.classify(s.locked.nonEmpty, "has-locked")(
          Prop.classify(s.locked.exists(_.unlockWith.isDefined), "has-unlocker-match")(
            Prop(sortedDistinct && disjointPartition && membershipExact && lockedDetailsOk && metaFieldsOk)
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // Negative Controls (Broken Mutants Must Be Rejected)
  // ---------------------------------------------------------------------------

  assertLawRejects(
    "mutant: first-wins maxByOption resource lookup (GAP #1 regression) is rejected",
    forAll(Gen.oneOf(uriPrefixes), genAccess, genAccess) { (prefix, a1, a2) =>
      val raw = List(prefix -> a1, prefix -> a2)
      // Old buggy implementation: maxByOption keeps the FIRST entry on equal length
      val buggy = raw.filter((p, _) => (prefix + "x").startsWith(p)).maxByOption(_._1.length).map(_._2)
      Prop(buggy.contains(a2))
    }
  )

  assertLawRejects(
    "mutant: failing-open Access.allows on anonymous caller is rejected",
    forAll(genAccess, genCaller) { (access, caller) =>
      def buggyAllows(a: Access, c: Option[TokenClaims]): Boolean = a match
        case Access.Public         => true
        case Access.Scopes(scopes) => if scopes.isEmpty then true else c.exists(_.hasScopes(scopes))
      val expected = access.allows(caller)
      Prop(buggyAllows(access, caller) == expected)
    }
  )
