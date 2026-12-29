package ironmcp
package events

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import io.circe.{Decoder, Encoder, Json, JsonObject, Printer}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.eventlog.Evolve
import ironmcp.laws.*
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.McpServer
import org.scalacheck.{Gen, Prop, Shrink}
import org.scalacheck.Prop.forAll

import java.util.Base64
import scala.collection.immutable.ListMap
import scala.util.Random

class EventsLawsSuite extends LawSuite:

  import GenUtil.given

  // ---------------------------------------------------------------------------
  // Shared Generators
  // ---------------------------------------------------------------------------

  private val genShortKey: Gen[String] =
    Gen.oneOf(
      Gen.oneOf("a", "b", "c", "z", "id", "env", "region", "nested", "k0", "k1", "k2"),
      Gen.choose(1, 6).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))
    )

  private def genJson(depth: Int): Gen[Json] =
    val leaf: Gen[Json] = Gen.oneOf(
      Gen.const(Json.Null),
      Gen.oneOf(Json.True, Json.False),
      Gen.choose(-1000L, 1000L).map(Json.fromLong),
      Gen.oneOf("", "hello", "a:b", "x\u0000y", "us-east").map(Json.fromString)
    )
    if depth <= 0 then leaf
    else
      Gen.frequency(
        4 -> leaf,
        2 -> Gen.choose(0, 4).flatMap(n => Gen.listOfN(n, genJson(depth - 1)).map(Json.fromValues)),
        3 -> genJsonObject(depth - 1).map(Json.fromJsonObject)
      )

  private def genJsonObject(depth: Int): Gen[JsonObject] =
    Gen.choose(0, 5).flatMap { n =>
      Gen.listOfN(n, Gen.zip(genShortKey, genJson(depth))).map(JsonObject.fromIterable)
    }

  private val genNonEmptyAlphaNum: Gen[String] =
    Gen.choose(1, 12).flatMap(n => Gen.listOfN(n, Gen.alphaNumChar).map(_.mkString))

  private val genPrincipal: Gen[String] =
    Gen.frequency(
      3 -> Gen.oneOf("alice", "bob", "svc:1", "tenant\u0000a", "a:1:b", ""),
      3 -> genNonEmptyAlphaNum,
      2 -> Gen.choose(0, 10).flatMap(n => Gen.listOfN(n, Gen.oneOf('a', 'b', ':', '\u0000', '0', '1', '/')).map(_.mkString))
    )

  private val genUrl: Gen[String] =
    for
      host <- Gen.oneOf("hooks.example.com", "cb.test", "api.acme.org")
      seg  <- Gen.oneOf("v1", "events", "mcp", "cb/1")
    yield s"https://$host/$seg"

  private val genEventName: Gen[NonEmptyString] =
    Gen.oneOf("order.created", "order.updated", "user.login", "billing.paid", "repo.push").map(_.assume[Not[Empty]])

  private val genSubscriptionKey: Gen[SubscriptionKey] =
    for
      p    <- genPrincipal
      u    <- genUrl
      n    <- genEventName
      args <- Gen.option(genJsonObject(2))
    yield SubscriptionKey(p, u, n: String, args)

  private val genValidSecretBytes: Gen[Array[Byte]] =
    Gen
      .frequency(
        2 -> Gen.const(WebhookSecret.MinBytes),
        2 -> Gen.const(WebhookSecret.MaxBytes),
        6 -> Gen.choose(WebhookSecret.MinBytes, WebhookSecret.MaxBytes)
      )
      .flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray))

  private val genWebhookSecret: Gen[WebhookSecret] =
    genValidSecretBytes.map(b => WebhookSecret.fromBytes(b).fold(e => throw new IllegalStateException(e), identity))

  private val genWebhookId: Gen[WebhookId] =
    Gen
      .choose(1, 20)
      .flatMap(n => Gen.listOfN(n, Gen.oneOf((('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ Seq('_', '-')).toSeq)))
      .map(cs => ("msg_" + cs.mkString).assume[WebhookIdC])

  private val genErrorCategory: Gen[WebhookErrorCategory] =
    Gen.oneOf(
      WebhookErrorCategory.ConnectionRefused,
      WebhookErrorCategory.Timeout,
      WebhookErrorCategory.TlsError,
      WebhookErrorCategory.Http4xx,
      WebhookErrorCategory.Http5xx,
      WebhookErrorCategory.ChallengeFailed
    )

  private def makeOccurrence(seq: Int): EventOccurrence =
    EventOccurrence(
      eventId = s"evt-$seq".assume[Not[Empty]],
      name = "order.created",
      timestamp = "2026-12-17T12:00:00Z",
      data = JsonObject("seq" -> Json.fromInt(seq))
    )

  // ---------------------------------------------------------------------------
  // 1. CanonicalJson Laws
  // ---------------------------------------------------------------------------

  checkLaws(
    AlgebraicLaws.idempotent[Json]("CanonicalJson.normalize", genJson(2))(CanonicalJson.normalize)
  )

  propertyWithCoverage(
    "CanonicalJson: render(j) == render(normalize(j)) and recursive key-order invariance",
    Coverage.atLeast("has-object", 0.15),
    Coverage.atLeast("has-nested-object", 0.05)
  ) {
    val genPair = for
      j <- genJson(2)
      p <- GenUtil.permutedJson(j)
    yield (j, p)

    forAll(genPair) { (j, p) =>
      val hasObj       = j.isObject
      val hasNestedObj = j.asObject.exists(_.values.exists(v => v.isObject || v.asArray.exists(_.exists(_.isObject))))
      val r1           = CanonicalJson.render(j)
      val rNorm        = CanonicalJson.render(CanonicalJson.normalize(j))
      val rPerm        = CanonicalJson.render(p)
      val n1           = CanonicalJson.normalize(j)
      val nPerm        = CanonicalJson.normalize(p)
      Prop.classify(hasObj, "has-object")(
        Prop.classify(hasNestedObj, "has-nested-object")(
          Prop(r1 == rNorm && r1 == rPerm && n1 == nPerm) :|
            s"render/normalize mismatch: r1=$r1 rNorm=$rNorm rPerm=$rPerm"
        )
      )
    }
  }

  assertLawRejects(
    "CanonicalJson mutant: unsorted Printer.noSpaces fails key-order invariance", {
      val genMultiKeyObj = for
        k1 <- Gen.const("b")
        k2 <- Gen.const("a")
        v1 <- Gen.choose(1, 10).map(Json.fromInt)
        v2 <- Gen.choose(11, 20).map(Json.fromInt)
      yield (Json.obj(k1 -> v1, k2 -> v2), Json.obj(k2 -> v2, k1 -> v1))
      forAll(genMultiKeyObj) { (j1, j2) =>
        Prop(Printer.noSpaces.print(j1) == Printer.noSpaces.print(j2))
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 2. SubscriptionKey Laws
  // ---------------------------------------------------------------------------

  checkLaws(
    AlgebraicLaws.roundTrip[SubscriptionKey, Json]("SubscriptionKey JSON codec", genSubscriptionKey)(
      encode = _.asJson,
      decode = _.as[SubscriptionKey]
    )(using Shrink.shrinkAny)
  )

  propertyWithCoverage(
    "SubscriptionKey: None == Some(empty), key-order invariance, and principal isolation",
    Coverage.atLeast("non-empty-args", 0.4),
    Coverage.atLeast("distinct-principals", 0.5)
  ) {
    val genInput = for
      p1   <- genPrincipal
      p2   <- genPrincipal
      u    <- genUrl
      n    <- genEventName
      args <- genJsonObject(2)
      perm <- GenUtil.permutedJson(Json.fromJsonObject(args)).map(_.asObject.getOrElse(JsonObject.empty))
    yield (p1, p2, u, n: String, args, perm)

    forAll(genInput) { (p1, p2, u, n, args, perm) =>
      val kNone  = SubscriptionKey(p1, u, n, None)
      val kEmpty = SubscriptionKey(p1, u, n, Some(JsonObject.empty))
      val k1     = SubscriptionKey(p1, u, n, Some(args))
      val kPerm  = SubscriptionKey(p1, u, n, Some(perm))
      val kOther = SubscriptionKey(p2, u, n, Some(args))

      val noneEqEmpty = kNone == kEmpty && kNone.canonicalJson == kEmpty.canonicalJson && kNone.id == kEmpty.id
      val permEq      = k1 == kPerm && k1.hashCode == kPerm.hashCode && k1.canonicalJson == kPerm.canonicalJson && k1.id == kPerm.id
      val isoOk       = if p1 != p2 then k1 != kOther && k1.canonicalJson != kOther.canonicalJson else k1 == kOther

      Prop.classify(args.nonEmpty, "non-empty-args")(
        Prop.classify(p1 != p2, "distinct-principals")(
          Prop(noneEqEmpty && permEq && isoOk) :| s"SubscriptionKey law failed for p1=$p1 p2=$p2"
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 3. WellKnownWebhookReceiver.allowsPath Traversal Law
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "WellKnownWebhookReceiver.allowsPath: rejects '..' traversal segments and sibling prefixes, accepts valid sub-paths",
    Coverage.atLeast("traversal-rejected", 0.25),
    Coverage.atLeast("valid-subpath", 0.10),
    Coverage.atLeast("sibling-rejected", 0.10)
  ) {
    val genSeg = Gen.oneOf("hooks", "mcp", "v1", "orders", "events", "cb")
    val genCase = for
      base <- genSeg
      tail <- genSeg
      slash <- Gen.oneOf(true, false)
      prefix = if slash then s"/$base/" else s"/$base"
      mode <- Gen.oneOf(0, 1, 2, 3)
      path = mode match
        case 0 => s"/$base/$tail"
        case 1 => s"/$base/../$tail"
        case 2 => s"/$base/.."
        case _ => s"/${base}2/$tail"
    yield (prefix, path, mode)

    forAll(genCase) { (prefix, path, mode) =>
      val wk      = WellKnownWebhookReceiver(List(prefix))
      val allowed = wk.allowsPath(path)
      val expected = mode == 0
      Prop.classify(mode == 1 || mode == 2, "traversal-rejected")(
        Prop.classify(mode == 0, "valid-subpath")(
          Prop.classify(mode == 3, "sibling-rejected")(
            Prop(allowed == expected) :| s"prefix=$prefix path=$path expected=$expected got=$allowed"
          )
        )
      )
    }
  }

  assertLawRejects(
    "WellKnownWebhookReceiver mutant: allowsPath without '..' rejection accepts /hooks/../admin", {
      def buggyAllowsPath(receivers: List[String], path: String): Boolean =
        path.startsWith("/") && receivers.exists { prefix =>
          prefix.startsWith("/") && (
            path == prefix ||
              (prefix.endsWith("/") && path.startsWith(prefix)) ||
              path.startsWith(prefix + "/")
          )
        }
      forAll(Gen.oneOf("hooks", "mcp", "cb"), Gen.oneOf("admin", "secret", "internal")) { (base, target) =>
        Prop(!buggyAllowsPath(List(s"/$base/"), s"/$base/../$target"))
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 4. WebhookStoreState.endpointCacheKey & Evolve Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "WebhookStoreState.endpointCacheKey is strictly injective across NUL/colon/arbitrary strings",
    Coverage.atLeast("contains-nul", 0.10),
    Coverage.atLeast("distinct-pairs", 0.40)
  ) {
    val genPair = for
      p1 <- genPrincipal
      u1 <- genPrincipal
      (p2, u2) <- Gen.frequency(
                    3 -> Gen.const((p1 + "\u0000" + u1, "")), // classic NUL collision attack
                    2 -> Gen.const((p1, u1)),
                    5 -> Gen.zip(genPrincipal, genPrincipal)
                  )
    yield ((p1, u1), (p2, u2))

    forAll(genPair) { case ((p1, u1), (p2, u2)) =>
      val k1       = WebhookStoreState.endpointCacheKey(p1, u1)
      val k2       = WebhookStoreState.endpointCacheKey(p2, u2)
      val samePair = p1 == p2 && u1 == u2
      val hasNul   = p1.contains('\u0000') || p2.contains('\u0000') || u1.contains('\u0000') || u2.contains('\u0000')
      Prop.classify(hasNul, "contains-nul")(
        Prop.classify(!samePair, "distinct-pairs")(
          Prop((k1 == k2) == samePair) :| s"cacheKey collision/mismatch: ($p1,$u1)->$k1 vs ($p2,$u2)->$k2"
        )
      )
    }
  }

  assertLawRejects(
    "WebhookStoreState.endpointCacheKey mutant: NUL-delimited key collides when principal contains NUL", {
      def buggyKey(p: String, u: String): String = s"$p\u0000$u"
      forAll(Gen.alphaNumStr, Gen.alphaNumStr) { (a, b) =>
        val p1 = a
        val u1 = b + "\u0000c"
        val p2 = a + "\u0000" + b
        val u2 = "c"
        Prop(buggyKey(p1, u1) != buggyKey(p2, u2))
      }
    }
  )

  private val genStoreEvent: Gen[WebhookStoreEvent] =
    Gen.oneOf(
      for
        k   <- genSubscriptionKey
        s   <- genWebhookSecret
        ps  <- Gen.option(genWebhookSecret.map(PreviousSecret(_, 50000L)))
        rf  <- Gen.option(Gen.choose(1000L, 900000L))
        cur <- Gen.option(Gen.choose(0, 100).map(_.toString))
        t   <- Gen.choose(1000L, 100000L)
      yield WebhookStoreEvent.Subscribed(k, k.id, s, ps, rf, cur, "ep1", t),
      for
        k <- genSubscriptionKey
        t <- Gen.choose(1000L, 100000L)
      yield WebhookStoreEvent.Unsubscribed(k.id, t),
      for
        k   <- genSubscriptionKey
        cur <- Gen.option(Gen.choose(0, 100).map(_.toString))
        t   <- Gen.choose(1000L, 100000L)
      yield WebhookStoreEvent.CursorAdvanced(k.id, cur, t),
      for
        k   <- genSubscriptionKey
        act <- Gen.oneOf(true, false)
        err <- Gen.option(genErrorCategory)
        t   <- Gen.choose(1000L, 100000L)
      yield WebhookStoreEvent.DeliveryRecorded(k.id, DeliveryStatus(act, err), t),
      for
        p   <- genPrincipal
        u   <- genUrl
        t   <- Gen.choose(1000L, 100000L)
        exp <- Gen.option(Gen.choose(1000L, 200000L))
      yield WebhookStoreEvent.EndpointVerified(p, u, t, exp),
      for
        ks <- Gen.choose(0, 3).flatMap(n => Gen.listOfN(n, genSubscriptionKey.map(_.id: String)))
        t  <- Gen.choose(1000L, 100000L)
      yield WebhookStoreEvent.ExpiredPurged(ks, t)
    )

  checkLaws(
    AlgebraicLaws.monoidAction[WebhookStoreState, WebhookStoreEvent](
      "Evolve[WebhookStoreState, WebhookStoreEvent]",
      genS = Gen.const(WebhookStoreState.empty),
      genEs = Gen.choose(0, 10).flatMap(n => Gen.listOfN(n, genStoreEvent))
    )((s, es) => Evolve.replay(s, es))(using Shrink.shrinkAny, Shrink.shrinkAny)
  )

  checkLaws(
    AlgebraicLaws.roundTrip[WebhookStoreEvent, Json](
      "WebhookStoreEvent JSON codec",
      genStoreEvent
    )(_.asJson, _.as[WebhookStoreEvent])(using Shrink.shrinkAny)
  )

  // ---------------------------------------------------------------------------
  // 5. ReplayState & ReplayBuffer Laws
  // ---------------------------------------------------------------------------

  private enum ReplayOp:
    case Append(dtMs: Long)
    case Prune(dtMs: Long)

  private val genReplayScenario: Gen[(Int, Option[Long], List[ReplayOp])] =
    for
      maxRetained    <- Gen.oneOf(0, 1, 2, 3, 5, 10)
      maxRetentionMs <- Gen.option(Gen.oneOf(0L, 100L, 500L, 2000L))
      nOps           <- Gen.choose(0, 25)
      ops <- Gen.listOfN(
               nOps,
               Gen.frequency(
                 4 -> Gen.choose(0L, 400L).map(ReplayOp.Append.apply),
                 1 -> Gen.choose(0L, 600L).map(ReplayOp.Prune.apply)
               )
             )
    yield (maxRetained, maxRetentionMs, ops)

  propertyWithCoverage(
    "ReplayState: inductive structural invariants (bounded size, contiguous suffix floorSeq+1..headSeq, cursor==seq)",
    Coverage.atLeast("evicted-entries", 0.15),
    Coverage.atLeast("non-empty-buffer", 0.30)
  ) {
    forAll(genReplayScenario) { (maxRetained, maxRetentionMs, ops) =>
      val bound    = math.max(1, maxRetained)
      var state    = ReplayState.empty
      var nowMs    = 1000L
      var seqNum   = 0
      var allValid = true
      var reason   = ""

      def checkInvariant(s: ReplayState): Boolean =
        val sizeOk   = s.entries.size <= bound
        val floorOk  = s.floorSeq <= s.headSeq && s.headSeq == s.nextSeq - 1L
        val expected = ((s.floorSeq + 1L) to s.headSeq).toVector
        val contigOk = s.entries.map(_.seq) == expected
        val cursorOk = s.entries.forall(e => e.occurrence.cursor.contains(e.seq.toString))
        if !(sizeOk && floorOk && contigOk && cursorOk) then
          reason = s"sizeOk=$sizeOk floorOk=$floorOk contigOk=$contigOk cursorOk=$cursorOk state=$s"
          false
        else true

      allValid = checkInvariant(state)
      ops.foreach { op =>
        if allValid then
          op match
            case ReplayOp.Append(dt) =>
              nowMs += dt
              seqNum += 1
              val (next, entry) = state.append(makeOccurrence(seqNum), nowMs, maxRetained, maxRetentionMs)
              if entry.seq != state.nextSeq || !entry.occurrence.cursor.contains(entry.seq.toString) then
                allValid = false
                reason = s"append returned bad entry $entry for prev nextSeq=${state.nextSeq}"
              state = next
              if allValid then allValid = checkInvariant(state)
            case ReplayOp.Prune(dt) =>
              nowMs += dt
              state = state.prune(nowMs, maxRetentionMs)
              allValid = checkInvariant(state)
      }

      Prop.classify(state.floorSeq > 0L, "evicted-entries")(
        Prop.classify(state.entries.nonEmpty, "non-empty-buffer")(
          Prop(allValid) :| reason
        )
      )
    }
  }

  propertyWithCoverage(
    "ReplayState.replayFrom: bootstrap, contiguous cursor, gap detection, and maxAgeMs",
    Coverage.atLeast("bootstrap", 0.04),
    Coverage.atLeast("contiguous", 0.04),
    Coverage.atLeast("gap-stale", 0.04),
    Coverage.atLeast("gap-future", 0.04),
    Coverage.atLeast("gap-non-numeric", 0.04),
    Coverage.atLeast("max-age-applied", 0.04)
  ) {
    val genTest = for
      maxRetained <- Gen.choose(1, 6)
      nAppends    <- Gen.choose(1, 15)
      dts         <- Gen.listOfN(nAppends, Gen.choose(10L, 200L))
      mode        <- Gen.oneOf("bootstrap", "contiguous", "stale", "future", "bad", "aged")
    yield (maxRetained, dts, mode)

    forAll(genTest) { (maxRetained, dts, mode) =>
      var state = ReplayState.empty
      var nowMs = 1000L
      dts.zipWithIndex.foreach { (dt, i) =>
        nowMs += dt
        state = state.append(makeOccurrence(i + 1), nowMs, maxRetained, None)._1
      }

      mode match
        case "bootstrap" =>
          val (evts, startCur, trunc) = state.replayFrom(None, None, nowMs, None)
          Laws.tag("bootstrap")(
            Prop(evts.isEmpty && startCur == state.headCursor && !trunc)
          )
        case "contiguous" =>
          val c                       = state.floorSeq
          val (evts, startCur, trunc) = state.replayFrom(Some(c.toString), None, nowMs, None)
          val expectedSeqs            = ((c + 1L) to state.headSeq).toVector
          Laws.tag("contiguous")(
            Prop(!trunc && evts.map(_.seq) == expectedSeqs && startCur == c.toString) :|
              s"c=$c trunc=$trunc seqs=${evts.map(_.seq)} expected=$expectedSeqs startCur=$startCur"
          )
        case "stale" =>
          val stale = state.floorSeq - 1L
          val (evts, _, trunc) = state.replayFrom(Some(stale.toString), None, nowMs, None)
          Laws.tag("gap-stale")(
            Prop(trunc && evts == state.entries)
          )
        case "future" =>
          val future = state.headSeq + 1L
          val (evts, startCur, trunc) = state.replayFrom(Some(future.toString), None, nowMs, None)
          Laws.tag("gap-future")(
            Prop(trunc && evts.isEmpty && startCur == state.headCursor)
          )
        case "bad" =>
          val (evts, _, trunc) = state.replayFrom(Some("not-a-number"), None, nowMs, None)
          Laws.tag("gap-non-numeric")(
            Prop(trunc && evts == state.entries)
          )
        case _ =>
          val ageMs = 100L
          val (evts, _, trunc) = state.replayFrom(Some(state.floorSeq.toString), Some(ageMs), nowMs, None)
          val cutoff           = nowMs - ageMs
          val expected         = state.entries.dropWhile(_.storedAtMs < cutoff)
          val expectedTrunc    = expected.size < state.entries.size
          Laws.tag("max-age-applied")(
            Prop(evts == expected && trunc == expectedTrunc)
          )
    }
  }

  propertyWithCoverage(
    "ReplayBuffer: paginated poll homomorphism and cursor-stripping + nonReplayable invariants",
    Coverage.atLeast("multi-page", 0.20),
    Coverage.atLeast("single-page", 0.05)
  ) {
    val genInput = for
      maxRetained <- Gen.choose(3, 12)
      nPublishes  <- Gen.choose(0, 15)
      pageSize    <- Gen.choose(1, 5)
    yield (maxRetained, nPublishes, pageSize)

    forAll(genInput) { (maxRetained, nPublishes, pageSize) =>
      val rt = TestRuntime(0L)
      val (single, paged, pages, nonRepCur, nonRepPoll) = rt.run(
        for
          buf <- ReplayBuffer.inMemory[IO](maxRetained = maxRetained)
          _   <- (1 to nPublishes).toList.traverse_(i => buf.publish(makeOccurrence(i)))
          one <- buf.poll(Some("0"), None, None)
          // Paginate starting from "0"
          paginated <- {
            def loop(cur: Option[String], acc: List[EventOccurrence], count: Int): IO[(List[EventOccurrence], Option[String], Int)] =
              buf.poll(cur, None, Some(pageSize)).flatMap { out =>
                val nextAcc = acc ++ out.events
                if !out.hasMore || count > maxRetained + 5 then IO.pure((nextAcc, out.cursor, count + 1))
                else loop(out.cursor, nextAcc, count + 1)
              }
            loop(Some("0"), Nil, 0)
          }
          nr     <- ReplayBuffer.nonReplayable[IO]()
          _      <- nr.publish(makeOccurrence(1))
          nrCur  <- nr.currentCursor
          nrPoll <- nr.poll(Some("0"), Some(1000L), Some(5))
        yield (one, paginated, paginated._3, nrCur, nrPoll)
      )

      val (pagedEvents, pagedCursor, _) = paged
      val strippedOk                    = single.events.forall(_.cursor.isEmpty) && pagedEvents.forall(_.cursor.isEmpty)
      val homoOk                        = pagedEvents == single.events && pagedCursor == single.cursor
      val nonRepOk =
        nonRepCur.isEmpty && nonRepPoll.events.isEmpty && nonRepPoll.cursor.isEmpty && !nonRepPoll.truncated && !nonRepPoll.hasMore

      Prop.classify(pages > 1, "multi-page")(
        Prop.classify(pages == 1, "single-page")(
          Prop(strippedOk && homoOk && nonRepOk) :|
            s"strippedOk=$strippedOk homoOk=$homoOk nonRepOk=$nonRepOk pages=$pages"
        )
      )
    }
  }

  assertLawRejects(
    "ReplayState mutant: off-by-one floorSeq check falsely marks contiguous floorSeq cursor as truncated", {
      forAll(Gen.choose(1, 5), Gen.choose(6, 12)) { (maxRetained, n) =>
        var s = ReplayState.empty
        (1 to n).foreach(i => s = s.append(makeOccurrence(i), i.toLong * 10L, maxRetained, None)._1)
        val reqSeq       = s.floorSeq
        val buggyTrunc   = !(reqSeq > s.floorSeq && reqSeq <= s.headSeq) // off-by-one: > instead of >=
        Prop(!buggyTrunc)
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 6. WebhookSecret Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "WebhookSecret: length bounds [24, 64], parse/codec round-trip, rawBytes preservation, toString masking",
    Coverage.atLeast("too-short", 0.10),
    Coverage.atLeast("valid-length", 0.25),
    Coverage.atLeast("too-long", 0.10)
  ) {
    val genBytes = Gen.frequency(
      3 -> Gen.choose(0, 23).flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray)),
      5 -> genValidSecretBytes,
      3 -> Gen.choose(65, 96).flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray))
    )

    forAll(genBytes) { bytes =>
      val len = bytes.length
      val res = WebhookSecret.fromBytes(bytes)
      val ok =
        if len >= WebhookSecret.MinBytes && len <= WebhookSecret.MaxBytes then
          res match
            case Right(sec) =>
              val parseOk  = WebhookSecret.parse(sec.value) == Right(sec)
              val codecOk  = sec.asJson.as[WebhookSecret] == Right(sec)
              val bytesOk  = java.util.Arrays.equals(sec.rawBytes, bytes)
              val maskedOk = sec.toString == "WebhookSecret(***)" && !sec.toString.contains(sec.value)
              parseOk && codecOk && bytesOk && maskedOk
            case Left(_) => false
        else res.isLeft

      Prop.classify(len < 24, "too-short")(
        Prop.classify(len >= 24 && len <= 64, "valid-length")(
          Prop.classify(len > 64, "too-long")(
            Prop(ok) :| s"WebhookSecret law failed for len=$len res=$res"
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 7. WebhookSigning Laws
  // ---------------------------------------------------------------------------

  private val genBodyBytes: Gen[Array[Byte]] =
    Gen.choose(0, 128).flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray))

  propertyWithCoverage(
    "WebhookSigning: round-trip and overflow-safe timestamp window boundary (including Long.MinValue/MaxValue)",
    Coverage.atLeast("accepted-in-window", 0.20),
    Coverage.atLeast("rejected-boundary", 0.10),
    Coverage.atLeast("rejected-overflow-extreme", 0.10)
  ) {
    val genCase = for
      sec  <- genWebhookSecret
      id   <- genWebhookId
      body <- genBodyBytes
      tol  <- Gen.oneOf(0L, 1L, 300L, 3600L)
      now  <- Gen.oneOf(0L, 1700000000L, Long.MinValue + 1000L, Long.MaxValue - 1000L)
      (ts, kind) <- Gen.frequency(
                      4 -> Gen.choose(-tol, tol).map(d => (now + d, "in-window")),
                      3 -> Gen.oneOf(tol + 1L, -(tol + 1L)).map(d => (now + d, "boundary-out")),
                      3 -> Gen.oneOf(Long.MinValue, Long.MaxValue).map(t => (t, "extreme"))
                    )
    yield (sec, id, body, tol, now, ts, kind)

    forAll(genCase) { (sec, id, body, tol, now, ts, kind) =>
      val sig         = WebhookSigning.sign(sec, id, ts, body)
      val res         = WebhookSigning.verify(List(sec), id, ts, body, sig, now, tol)
      val expectedOk  = (BigInt(now) - BigInt(ts)).abs <= BigInt(tol)
      val isOverflow  = kind == "extreme" && !expectedOk
      Prop.classify(expectedOk, "accepted-in-window")(
        Prop.classify(kind == "boundary-out" && !expectedOk, "rejected-boundary")(
          Prop.classify(isOverflow, "rejected-overflow-extreme")(
            Prop(res.isRight == expectedOk) :| s"now=$now ts=$ts tol=$tol expectedOk=$expectedOk res=$res"
          )
        )
      )
    }
  }

  propertyWithCoverage(
    "WebhookSigning: tamper rejection (body flip, webhookId change, ts change, signature mutation)",
    Coverage.atLeast("tamper-body", 0.08),
    Coverage.atLeast("tamper-id", 0.08),
    Coverage.atLeast("tamper-ts", 0.08),
    Coverage.atLeast("tamper-sig", 0.08)
  ) {
    val genCase = for
      sec  <- genWebhookSecret
      id   <- genWebhookId
      body <- Gen.choose(1, 64).flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray))
      ts   <- Gen.choose(10000L, 2000000000L)
      mode <- Gen.oneOf("body", "id", "ts", "sig")
      idx  <- Gen.choose(0, body.length - 1)
    yield (sec, id, body, ts, mode, idx)

    forAll(genCase) { (sec, id, body, ts, mode, idx) =>
      val sig = WebhookSigning.sign(sec, id, ts, body)
      val res = mode match
        case "body" =>
          val tampered = body.clone()
          tampered(idx) = (tampered(idx) ^ 0x01).toByte
          WebhookSigning.verify(List(sec), id, ts, tampered, sig, ts)
        case "id" =>
          val otherId = ((id: String) + "x").assume[WebhookIdC]
          WebhookSigning.verify(List(sec), otherId, ts, body, sig, ts)
        case "ts" =>
          WebhookSigning.verify(List(sec), id, ts + 1L, body, sig, ts)
        case _ =>
          val raw = Base64.getDecoder.decode(sig.stripPrefix("v1,"))
          raw(0) = (raw(0) ^ 0xff).toByte
          val badSig = "v1," + Base64.getEncoder.encodeToString(raw)
          WebhookSigning.verify(List(sec), id, ts, body, badSig, ts)

      Laws.tag(s"tamper-$mode")(Prop(res.isLeft))
    }
  }

  propertyWithCoverage(
    "WebhookSigning: key-rotation signAll, disjoint rejection, fail-closed empty secrets, and dual v1+v1a enforcement",
    Coverage.atLeast("rotation-hit", 0.4),
    Coverage.atLeast("disjoint-rejected", 0.4)
  ) {
    val genCase = for
      s1   <- genWebhookSecret
      s2   <- genWebhookSecret
      s3   <- genWebhookSecret
      id   <- genWebhookId
      body <- genBodyBytes
      ts   <- Gen.choose(10000L, 2000000000L)
    yield (s1, s2, s3, id, body, ts)

    forAll(genCase) { (s1, s2, s3, id, body, ts) =>
      val dualSig     = WebhookSigning.signAll(List(s1, s2), id, ts, body)
      val verifyS1    = WebhookSigning.verify(List(s1), id, ts, body, dualSig, ts).isRight
      val verifyS2    = WebhookSigning.verify(List(s2), id, ts, body, dualSig, ts).isRight
      val disjoint    = s3 != s1 && s3 != s2
      val verifyDisj  = !disjoint || WebhookSigning.verify(List(s3), id, ts, body, dualSig, ts).isLeft
      val emptyClosed = WebhookSigning.verify(Nil, id, ts, body, dualSig, ts, verifyAsymmetric = None).isLeft

      // Dual v1 + v1a requirement when verifyAsymmetric = Some(...)
      val v1aToken        = "v1a,valid_asym_sig"
      val dualWithV1a     = WebhookSigning.signAll(List(s1), id, ts, body, extraSignatures = List(v1aToken))
      val asymCheck       = Some((sigB64: String, _: Array[Byte]) => sigB64 == "valid_asym_sig")
      val bothOk          = WebhookSigning.verify(List(s1), id, ts, body, dualWithV1a, ts, verifyAsymmetric = asymCheck).isRight
      val v1OnlyFails     = WebhookSigning.verify(List(s1), id, ts, body, dualSig, ts, verifyAsymmetric = asymCheck).isLeft
      val v1aOnlyFails    = WebhookSigning.verify(List(s1), id, ts, body, v1aToken, ts, verifyAsymmetric = asymCheck).isLeft

      Prop.classify(verifyS1 && verifyS2, "rotation-hit")(
        Prop.classify(disjoint, "disjoint-rejected")(
          Prop(verifyS1 && verifyS2 && verifyDisj && emptyClosed && bothOk && v1OnlyFails && v1aOnlyFails)
        )
      )
    }
  }

  assertLawRejects(
    "WebhookSigning mutant: naive 64-bit subtraction overflows on Long.MinValue", {
      def buggyWindowOk(nowSec: Long, tsSec: Long, toleranceSec: Long): Boolean =
        math.abs(nowSec - tsSec) <= toleranceSec // overflows when nowSec - tsSec == Long.MinValue!
      forAll(Gen.choose(1000L, 2000000000L)) { now =>
        val badTs = Long.MinValue + now
        Prop(!buggyWindowOk(now, badTs, 300L))
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 8. WatermarkState Laws
  // ---------------------------------------------------------------------------

  private val genWatermarkOps: Gen[(Option[String], List[Option[String]], Long)] =
    for
      init <- Gen.option(Gen.const("0"))
      n    <- Gen.choose(1, 12)
      cursors <- Gen.listOfN(n, Gen.frequency(4 -> Gen.const(true), 1 -> Gen.const(false))).map { flags =>
                   flags.zipWithIndex.map { (hasCur, idx) => if hasCur then Some((idx + 1).toString) else None }
                 }
      seed <- Gen.long
    yield (init, cursors, seed)

  propertyWithCoverage(
    "WatermarkState: exact safeCursorFor equation, settle commutativity & idempotence, permutation invariance, monotonicity",
    Coverage.atLeast("out-of-order-settle", 0.30),
    Coverage.atLeast("has-none-cursor", 0.10)
  ) {
    forAll(genWatermarkOps) { (init, cursors, seed) =>
      // Register all entries
      val (wm0, seqs) = cursors.foldLeft((WebhookDispatcher.WatermarkState.initial(init), Vector.empty[Long])) {
        case ((st, acc), cur) =>
          val (next, seq) = st.register(cur)
          (next, acc :+ seq)
      }

      // 1. Exact safeCursorFor equation on initial state
      val safeEqInit = seqs.forall(seq => wm0.safeCursorFor(seq) == wm0.settle(seq)._1.watermark)

      // 2. Pairwise settle commutativity & idempotence
      val pairsOk = seqs.forall { a =>
        val sA   = wm0.settle(a)._1
        val idem = sA.settle(a)._1 == sA
        val comm = seqs.forall(b => sA.settle(b)._1 == wm0.settle(b)._1.settle(a)._1)
        idem && comm
      }

      // 3. Permutation invariance & monotonicity along arbitrary settlement order
      val perm = new Random(seed).shuffle(seqs.toList)
      val (finalPerm, monoOk, safeMidOk) = perm.foldLeft((wm0, true, true)) { case ((st, mono, safe), seq) =>
        val safeMatch = st.safeCursorFor(seq) == st.settle(seq)._1.watermark
        val (next, _) = st.settle(seq)
        val prevNum   = st.watermark.flatMap(_.toLongOption).getOrElse(-1L)
        val nextNum   = next.watermark.flatMap(_.toLongOption).getOrElse(-1L)
        (next, mono && (nextNum >= prevNum), safe && safeMatch)
      }
      val finalInOrder = seqs.foldLeft(wm0)((st, seq) => st.settle(seq)._1)
      val permInvOk    = finalPerm.watermark == finalInOrder.watermark && finalPerm.entries.isEmpty && finalInOrder.entries.isEmpty

      val outOfOrder = perm != seqs.toList
      val hasNone    = cursors.exists(_.isEmpty)

      Prop.classify(outOfOrder, "out-of-order-settle")(
        Prop.classify(hasNone, "has-none-cursor")(
          Prop(safeEqInit && pairsOk && monoOk && safeMidOk && permInvOk) :|
            s"safeEqInit=$safeEqInit pairsOk=$pairsOk monoOk=$monoOk safeMidOk=$safeMidOk permInvOk=$permInvOk"
        )
      )
    }
  }

  assertLawRejects(
    "WatermarkState mutant: naive settle advancing watermark to settled entry violates monotonicity/safeCursor", {
      forAll(Gen.choose(2, 6)) { n =>
        // If entry n settles before entry 1, naive watermark jumps to n and then regresses to 1!
        val order = List(n, 1)
        var wm    = 0
        var mono  = true
        order.foreach { seq =>
          if seq < wm then mono = false
          wm = seq
        }
        Prop(mono)
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 9. HealthState Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "HealthState: rolling-window suspension absorption, reactivation reset, and recordSuccess recovery",
    Coverage.atLeast("suspended-absorbed", 0.25),
    Coverage.atLeast("below-threshold-active", 0.10)
  ) {
    val genCase = for
      minAttempts <- Gen.choose(1, 8)
      ratio       <- Gen.oneOf(0.5, 0.75, 0.95, 1.0)
      windowMs    <- Gen.oneOf(1000L, 60000L)
      nFails      <- Gen.choose(1, 12)
      cat         <- genErrorCategory
    yield (minAttempts, ratio, windowMs, nFails, cat)

    forAll(genCase) { (minAttempts, ratio, windowMs, nFails, cat) =>
      var h          = WebhookDispatcher.HealthState.initial
      var nowMs      = 10_000L
      var absorbOk   = true
      var wasSusp    = false
      var lastActive = true

      (1 to nFails).foreach { _ =>
        nowMs += 10L
        val prevSusp = h.suspended
        val (next, (status, susp)) = h.recordFailure(
          nowMs = nowMs,
          category = cat,
          throttled = None,
          retryAfterMs = None,
          windowMs = windowMs,
          minAttempts = minAttempts,
          failureRatio = ratio
        )
        if prevSusp && (!next.suspended || !susp || status.active) then absorbOk = false
        if status.active != !susp then absorbOk = false
        if susp then wasSusp = true
        lastActive = status.active
        h = next
      }

      // Check reactivation resets completely
      val react = h.reactivated
      val reactOk = !react.suspended && react.attempts.isEmpty && react.failedSinceMs.isEmpty

      // Check recordSuccess clears suspension and error
      val (recovered, recStatus) = h.recordSuccess(nowMs + 10L, windowMs)
      val recOk = !recovered.suspended && recovered.lastError.isEmpty && recovered.failedSinceMs.isEmpty &&
        recStatus.active && recStatus.lastError.isEmpty

      Prop.classify(wasSusp, "suspended-absorbed")(
        Prop.classify(!wasSusp && lastActive, "below-threshold-active")(
          Prop(absorbOk && reactOk && recOk)
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 10. computeBackoffMs & negotiateRefreshBefore Bounds Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "WebhookDispatcher.computeBackoffMs: bounded in [0, maxCap], overflow-safe, monotonic without hint, respects capped Retry-After",
    Coverage.atLeast("with-retry-after", 0.20),
    Coverage.atLeast("extreme-attempt", 0.08)
  ) {
    val genCase = for
      initMs <- Gen.oneOf(-100L, 0L, 1L, 500L, 1000L, 10000L)
      maxMs  <- Gen.oneOf(-50L, 0L, 1000L, 60000L, Long.MaxValue / 4L)
      attempt <- Gen.frequency(
                   3 -> Gen.oneOf(Int.MinValue, -1, 0, 1, 30, 31, 100, Int.MaxValue),
                   7 -> Gen.choose(0, 15)
                 )
      hint <- Gen.option(Gen.oneOf(-10L, 0L, 500L, 50000L, Long.MaxValue))
    yield (initMs, maxMs, attempt, hint)

    forAll(genCase) { (initMs, maxMs, attempt, hint) =>
      val base   = math.max(0L, initMs)
      val maxCap = math.max(base, maxMs)
      val d      = WebhookDispatcher.computeBackoffMs(initMs, maxMs, attempt, hint)
      val boundsOk = d >= 0L && d <= maxCap

      val noHint0 = WebhookDispatcher.computeBackoffMs(initMs, maxMs, attempt, None)
      val nextAtt = if attempt == Int.MaxValue then Int.MaxValue else attempt + 1
      val noHint1 = WebhookDispatcher.computeBackoffMs(initMs, maxMs, nextAtt, None)
      val monoOk  = noHint1 >= noHint0

      val hintOk = hint.forall { h =>
        val expected = math.min(maxCap, math.max(noHint0, h))
        d == expected
      }

      Prop.classify(hint.isDefined, "with-retry-after")(
        Prop.classify(attempt < 0 || attempt >= 30, "extreme-attempt")(
          Prop(boundsOk && monoOk && hintOk) :| s"d=$d maxCap=$maxCap noHint0=$noHint0 noHint1=$noHint1"
        )
      )
    }
  }

  propertyWithCoverage(
    "WebhookDispatcher.negotiateRefreshBefore: NoExpiry policy and TTL clamping bounds",
    Coverage.atLeast("no-expiry-granted", 0.05),
    Coverage.atLeast("no-expiry-fallback", 0.05),
    Coverage.atLeast("clamped-millis", 0.15)
  ) {
    val genTtl: Gen[TtlSpec] = Gen.oneOf(
      Gen.const(TtlSpec.Default),
      Gen.const(TtlSpec.NoExpiry),
      Gen.oneOf(1L, 100L, 60_000L, 5_000_000L).map(v => TtlSpec.Millis(v.assume[PositiveLongC]))
    )
    val genCase = for
      nowMs         <- Gen.choose(0L, 1_000_000_000L)
      ttl           <- genTtl
      defaultTtlMs  <- Gen.oneOf(0L, 1000L, 3_600_000L)
      minTtlMs      <- Gen.oneOf(0L, 1L, 60_000L)
      maxTtlMs      <- Gen.option(Gen.oneOf(1000L, 300_000L, 7_200_000L))
      allowNoExpiry <- Gen.oneOf(true, false)
    yield (nowMs, ttl, defaultTtlMs, minTtlMs, maxTtlMs, allowNoExpiry)

    forAll(genCase) { (nowMs, ttl, defaultTtlMs, minTtlMs, maxTtlMs, allowNoExpiry) =>
      val res = WebhookDispatcher.negotiateRefreshBefore(nowMs, ttl, defaultTtlMs, minTtlMs, maxTtlMs, allowNoExpiry)
      val ok = ttl match
        case TtlSpec.NoExpiry if allowNoExpiry => res.isEmpty
        case _ =>
          res match
            case None => false
            case Some(until) =>
              val delta   = until - nowMs
              val minPos  = math.max(1L, minTtlMs)
              val lowerOk = maxTtlMs match
                case Some(cap) if math.max(1L, cap) < minPos => delta == math.max(1L, cap)
                case _                                       => delta >= minPos
              val upperOk = maxTtlMs.forall(cap => delta <= math.max(1L, cap))
              delta >= 1L && lowerOk && upperOk

      Prop.classify(ttl == TtlSpec.NoExpiry && allowNoExpiry, "no-expiry-granted")(
        Prop.classify(ttl == TtlSpec.NoExpiry && !allowNoExpiry, "no-expiry-fallback")(
          Prop.classify(ttl.isInstanceOf[TtlSpec.Millis], "clamped-millis")(
            Prop(ok) :| s"negotiateRefreshBefore failed: res=$res"
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 11. EventProvider.filter, EventSet Deduplication & Paginate Laws
  // ---------------------------------------------------------------------------

  final private case class EmptyIn() derives Decoder, JsonSchemaOf
  final private case class EmptyOut() derives Encoder.AsObject, JsonSchemaOf

  private def makeEvent(name: String, desc: String): McpEvent[IO] =
    McpEvent[EmptyIn, EmptyOut](
      name = name.assume[Not[Empty]],
      description = desc.assume[Not[Empty]],
      delivery = NonEmptyList.one(EventDeliveryMode.Poll)
    ).build[IO]()

  propertyWithCoverage(
    "EventProvider.filter functor/monoid-action laws and hidden-cursor non-leakage",
    Coverage.atLeast("some-hidden", 0.15),
    Coverage.atLeast("some-visible", 0.15)
  ) {
    val genCase = for
      n        <- Gen.choose(0, 12)
      names    <- Gen.listOfN(n, Gen.oneOf("a.1", "a.2", "b.1", "b.2", "c.1", "c.2", "a.3", "b.3"))
      pageSize <- Gen.oneOf(-1, 0, 1, 2, 3, 5)
    yield (names, pageSize)

    forAll(genCase) { (names, pageSize) =>
      val events = names.zipWithIndex.map((n, i) => makeEvent(n, s"v$i"))
      val base   = new EventSet[IO](events, pageSize = pageSize)
      val p1: EventType => Boolean = et => !(et.name: String).startsWith("c.")
      val p2: EventType => Boolean = et => (et.name: String).endsWith(".1") || (et.name: String).startsWith("a.")

      val rt = TestRuntime(0L)
      val (comp1, comp2, idAll, baseAll, emptyAll, emptyList, emptyFound, leakedCursor, visibleCount, hiddenCount) = rt.run(
        for
          c1   <- base.filter(p1).filter(p2).allEvents
          c2   <- base.filter(e => p1(e) && p2(e)).allEvents
          idE  <- base.filter(_ => true).allEvents
          bE   <- base.allEvents
          zE   <- base.filter(_ => false).allEvents
          zL   <- base.filter(_ => false).list(None)
          zF   <- bE.headOption.fold(IO.pure(Option.empty[McpEvent[IO]]))(e => base.filter(_ => false).find(e.name: String))
          // Walk pages of filtered view and check nextCursor never names a hidden event
          f1    = base.filter(p1)
          vis  <- f1.allEvents.map(_.map(_.name: String).toSet)
          hid   = bE.map(_.name: String).toSet -- vis
          leak <- {
            def walk(cur: Option[Cursor], steps: Int): IO[Boolean] =
              if steps > bE.size + 2 then IO.pure(true)
              else
                f1.list(cur).flatMap { page =>
                  page.nextCursor match
                    case None => IO.pure(false)
                    case Some(nc) =>
                      if hid.contains(nc: String) then IO.pure(true)
                      else walk(Some(nc), steps + 1)
                }
            walk(None, 0)
          }
        yield (c1, c2, idE, bE, zE, zL, zF, leak, vis.size, hid.size)
      )

      val compOk  = comp1.map(_.definition) == comp2.map(_.definition)
      val idOk    = idAll.map(_.definition) == baseAll.map(_.definition)
      val emptyOk = emptyAll.isEmpty && emptyList.events.isEmpty && emptyList.nextCursor.isEmpty && emptyFound.isEmpty

      Prop.classify(hiddenCount > 0, "some-hidden")(
        Prop.classify(visibleCount > 0, "some-visible")(
          Prop(compOk && idOk && emptyOk && !leakedCursor)
        )
      )
    }
  }

  propertyWithCoverage(
    "EventSet deduplicates duplicate names (keeping last) and EventSet.paginate terminates visiting every event once",
    Coverage.atLeast("had-duplicates", 0.20),
    Coverage.atLeast("small-page-size", 0.15)
  ) {
    val genCase = for
      n        <- Gen.choose(0, 15)
      names    <- Gen.listOfN(n, Gen.oneOf("e.1", "e.2", "e.3", "e.4", "e.5"))
      pageSize <- Gen.oneOf(-2, 0, 1, 2, 3, 10)
    yield (names, pageSize)

    forAll(genCase) { (names, pageSize) =>
      val raw     = names.zipWithIndex.map((nm, idx) => makeEvent(nm, s"desc-$idx"))
      val set     = new EventSet[IO](raw, pageSize = pageSize)
      val hasDups = names.distinct.size < names.size

      val rt = TestRuntime(0L)
      val (all, walked, repeatedCursor, findConsistent) = rt.run(
        for
          allEvts <- set.allEvents
          // Walk paginate to completion with step guard
          walkRes <- {
            def walk(cur: Option[Cursor], seen: Set[String], acc: List[EventType], steps: Int): IO[(List[EventType], Boolean)] =
              if steps > allEvts.size + 2 then IO.pure((acc, true))
              else
                set.list(cur).flatMap { page =>
                  val nextAcc = acc ++ page.events
                  page.nextCursor match
                    case None => IO.pure((nextAcc, false))
                    case Some(nc) =>
                      val ncStr: String = nc
                      if seen.contains(ncStr) then IO.pure((nextAcc, true))
                      else walk(Some(nc), seen + ncStr, nextAcc, steps + 1)
                }
            walk(None, Set.empty, Nil, 0)
          }
          // Every element in allEvts must match find(name) and keep the LAST description from raw
          lastByName = raw.map(e => (e.name: String) -> e.definition.description).toMap
          cons <- allEvts.traverse { e =>
                    set.find(e.name: String).map(found =>
                      found.map(_.definition) == Some(e.definition) &&
                        lastByName.get(e.name: String).contains(e.definition.description)
                    )
                  }
        yield (allEvts, walkRes._1, walkRes._2, cons.forall(identity))
      )

      val distinctOk = all.map(_.name: String).distinct.size == all.size
      val exactWalk  = walked == all.map(_.definition) && !repeatedCursor

      Prop.classify(hasDups, "had-duplicates")(
        Prop.classify(pageSize <= 1, "small-page-size")(
          Prop(distinctOk && exactWalk && findConsistent) :|
            s"distinctOk=$distinctOk exactWalk=$exactWalk repeatedCursor=$repeatedCursor findConsistent=$findConsistent"
        )
      )
    }
  }

  assertLawRejects(
    "EventSet.paginate mutant: un-deduplicated duplicate names loop forever when pageSize == 1", {
      forAll(Gen.oneOf("dup.a", "dup.b")) { name =>
        val raw = List(makeEvent(name, "first"), makeEvent(name, "second"), makeEvent("tail.evt", "third"))
        // Calling paginate directly on un-deduplicated list with pageSize=1 repeats cursor `name` forever!
        val page1 = EventSet.paginate(raw, None, pageSize = 1)
        val page2 = EventSet.paginate(raw, page1.nextCursor, pageSize = 1)
        // A non-looping pagination must NEVER emit the same cursor twice
        Prop(page2.nextCursor != page1.nextCursor)
      }
    }
  )

  // ---------------------------------------------------------------------------
  // 12. EventsServer: Principal Isolation, StreamLimiter, computeHeartbeatMs
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "EventsServer: principal == None ALWAYS returns Forbidden (-32024) on events/subscribe & events/unsubscribe",
    Coverage.atLeast("subscribe-forbidden", 0.25),
    Coverage.atLeast("unsubscribe-forbidden", 0.25)
  ) {
    val genCase = for
      isSub <- Gen.oneOf(true, false)
      name  <- genEventName
      url   <- genUrl
      sec   <- genWebhookSecret
    yield (isSub, name, url, sec)

    forAll(genCase) { (isSub, name, url, sec) =>
      val rt = TestRuntime(0L)
      val baseServer = McpServer[IO](Implementation("test", "1.0.0"))
      val eventsSrv  = EventsServer[IO](baseServer, EventSet.of[IO](), principal = None)
      val meta       = RequestMeta(LatestProtocolVersion, ClientCapabilities())
      val req =
        if isSub then
          val params = SubscribeEventsRequestParams(
            name = name,
            delivery = WebhookDelivery(WebhookUrl.parse(url).fold(e => throw new IllegalStateException(e), identity), sec),
            _meta = meta
          )
          JsonRpcMessage.Request(RequestId.Num(1L), EventsMethod.Subscribe, Some(params.asJson))
        else
          val params = UnsubscribeEventsRequestParams(
            name = name,
            delivery = WebhookUnsubscribeDelivery(url.assume[Not[Empty]]),
            _meta = meta
          )
          JsonRpcMessage.Request(RequestId.Num(2L), EventsMethod.Unsubscribe, Some(params.asJson))

      val reply = rt.run(eventsSrv.handle(req))
      val forbidden = reply match
        case Some(JsonRpcMessage.Failure(_, err)) => err.code == ErrorCode.Forbidden
        case _                                    => false

      Prop.classify(isSub, "subscribe-forbidden")(
        Prop.classify(!isSub, "unsubscribe-forbidden")(
          Prop(forbidden) :| s"expected Forbidden (-32024), got $reply"
        )
      )
    }
  }

  propertyWithCoverage(
    "EventsServer.StreamLimiter: slot conservation (completion & cancellation), cross-principal isolation, and None != Some(\"\")",
    Coverage.atLeast("none-vs-empty-isolated", 0.10),
    Coverage.atLeast("cancelled-releases-slot", 0.50)
  ) {
    val genCase = for
      limit      <- Gen.choose(1, 4)
      useRefImpl <- Gen.oneOf(true, false)
      pA         <- Gen.oneOf(Option.empty[String], Some("alice"), Some(""))
      pB         <- Gen.oneOf(Some(""), Some("bob"), Option.empty[String]).suchThat(_ != pA)
    yield (limit, useRefImpl, pA, pB)

    forAll(genCase) { (limit, useRefImpl, pA, pB) =>
      val rt = TestRuntime(0L)
      val (satAOk, overBlocked, bUnblocked, afterCancelReacquired) = rt.run(
        for
          limiter <-
            if useRefImpl then cats.effect.Ref.of[IO, Map[Option[String], Int]](Map.empty).map(EventsServer.StreamLimiter.fromRef)
            else IO.pure(EventsServer.StreamLimiter.atomic[IO])
          // Acquire `limit` slots for pA
          acqA <- (1 to limit).toList.traverse(_ => limiter.tryAcquire(pA, limit))
          // Next acquire for pA must be denied
          overA <- limiter.tryAcquire(pA, limit)
          // pB (including Some("") when pA == None!) MUST NOT be blocked by pA
          acqB  <- limiter.tryAcquire(pB, limit)
          _     <- limiter.release(pB)
          // Release all pA slots, then test slot conservation under fiber cancellation
          _ <- (1 to limit).toList.traverse_(_ => limiter.release(pA))
          started <- Deferred[IO, Unit]
          fiber <- IO
                     .uncancelable { poll =>
                       limiter.tryAcquire(pA, 1).flatMap {
                         case true  => (started.complete(()) *> poll(IO.never)).guarantee(limiter.release(pA))
                         case false => IO.unit
                       }
                     }
                     .start
          _     <- started.get
          _     <- fiber.cancel
          reacq <- limiter.tryAcquire(pA, 1)
          _     <- limiter.release(pA)
        yield (acqA.forall(identity), !overA, acqB, reacq)
      )

      val noneVsEmpty = (pA.isEmpty && pB.contains("")) || (pB.isEmpty && pA.contains(""))
      Prop.classify(noneVsEmpty, "none-vs-empty-isolated")(
        Prop.classify(afterCancelReacquired, "cancelled-releases-slot")(
          Prop(satAOk && overBlocked && bUnblocked && afterCancelReacquired) :|
            s"pA=$pA pB=$pB satA=$satAOk overBlk=$overBlocked bUnblk=$bUnblocked reacq=$afterCancelReacquired"
        )
      )
    }
  }

  propertyWithCoverage(
    "EventsServer.computeHeartbeatMs always clamps into [max(1, min), max(max(1, min), max)]",
    Coverage.atLeast("clamped-low", 0.08),
    Coverage.atLeast("clamped-high", 0.08),
    Coverage.atLeast("in-range", 0.08)
  ) {
    val genCase = for
      minHb <- Gen.oneOf(-100L, 0L, 1L, 1000L, 5000L)
      maxHb <- Gen.oneOf(-50L, 0L, 500L, 5000L, 300000L)
      defHb <- Gen.oneOf(-10L, 0L, 500L, 30000L, 500000L)
      req   <- Gen.option(Gen.oneOf(1L, 500L, 5000L, 400000L).map(_.assume[PositiveLongC]))
    yield (defHb, minHb, maxHb, req)

    forAll(genCase) { (defHb, minHb, maxHb, req) =>
      val lo  = math.max(1L, minHb)
      val hi  = math.max(lo, maxHb)
      val raw = req.fold(defHb)(v => v: Long)
      val got: Long = EventsServer.computeHeartbeatMs(defHb, minHb, maxHb, req)
      Prop.classify(raw < lo, "clamped-low")(
        Prop.classify(raw > hi, "clamped-high")(
          Prop.classify(raw >= lo && raw <= hi, "in-range")(
            Prop(got >= lo && got <= hi && got >= 1L) :| s"got=$got not in [$lo, $hi]"
          )
        )
      )
    }
  }

  // ---------------------------------------------------------------------------
  // 13. EventsClient.extractHeaderParams Laws
  // ---------------------------------------------------------------------------

  propertyWithCoverage(
    "EventsClient.extractHeaderParams: accepts valid scalar RFC 9110 tokens and rejects invalid/reserved/duplicate/non-scalar",
    Coverage.atLeast("valid", 0.10),
    Coverage.atLeast("bad-empty-or-token", 0.05),
    Coverage.atLeast("bad-reserved", 0.05),
    Coverage.atLeast("bad-duplicate", 0.05),
    Coverage.atLeast("bad-non-scalar", 0.05)
  ) {
    val genValidToken = Gen.oneOf("Repo", "Tenant-Id", "Region_1", "X.Custom", "Env~Prod")
    val genScalarType = Gen.oneOf(
      Json.fromString("string"),
      Json.fromString("integer"),
      Json.fromString("number"),
      Json.fromString("boolean"),
      Json.arr(Json.fromString("string"), Json.fromString("null"))
    )
    val genNonScalarType = Gen.oneOf(
      Json.fromString("object"),
      Json.fromString("array"),
      Json.fromString("null"),
      Json.arr(Json.fromString("object"), Json.fromString("null"))
    )
    val genReserved = Gen.oneOf(
      "mcp-protocol-version",
      "MCP-Method",
      "Mcp-Name",
      "mcp-session-id",
      "Mcp-Param",
      "Mcp-Param-Foo",
      "mcp-param-bar"
    )
    val genBadToken = Gen.oneOf("", "bad space", "bad:colon", "bad\r\nline", "bad/slash", "bad\"quote")

    val genCase: Gen[(String, ObjectSchema)] = Gen.frequency(
      3 -> (for
        t1  <- genValidToken
        t2  <- genValidToken.suchThat(!_.equalsIgnoreCase(t1))
        ty1 <- genScalarType
        ty2 <- genScalarType
      yield ("valid", ObjectSchema(ListMap(
        "p1" -> Json.obj("type" -> ty1, "x-mcp-header" -> Json.fromString(t1)),
        "p2" -> Json.obj("type" -> ty2, "x-mcp-header" -> Json.fromString(t2)),
        "p3" -> Json.obj("type" -> Json.fromString("object")) // unannotated non-scalar is fine
      )))),
      2 -> genBadToken.map(tok =>
        ("bad-empty-or-token", ObjectSchema(ListMap("p1" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> tok.asJson))))
      ),
      2 -> genReserved.map(res =>
        ("bad-reserved", ObjectSchema(ListMap("p1" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> res.asJson))))
      ),
      2 -> genValidToken.map(tok =>
        ("bad-duplicate", ObjectSchema(ListMap(
          "p1" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> tok.asJson),
          "p2" -> Json.obj("type" -> "string".asJson, "x-mcp-header" -> tok.toUpperCase.asJson)
        )))
      ),
      2 -> (for
        tok <- genValidToken
        ty  <- genNonScalarType
      yield ("bad-non-scalar", ObjectSchema(ListMap("p1" -> Json.obj("type" -> ty, "x-mcp-header" -> tok.asJson)))))
    )

    forAll(genCase) { (kind, schema) =>
      val res = EventsClient.extractHeaderParams(schema)
      val ok =
        if kind == "valid" then res.isRight && res.map(_.keySet) == Right(Set("p1", "p2"))
        else res.isLeft
      Laws.tag(kind)(Prop(ok) :| s"kind=$kind res=$res")
    }
  }
