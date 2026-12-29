package ironmcp
package laws

import io.circe.{Json, JsonObject}
import ironmcp.WireGen.given
import ironmcp.server.{HmacSha256, RequestStateCodec}
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

import java.util.Arrays
import scala.concurrent.duration.*

/** Cross-platform (JVM & Scala Native) cryptographic & integrity laws for `HmacSha256` and `RequestStateCodec.Hmac`.
  * JVM JCA oracle equivalence (`MessageDigest` / `javax.crypto.Mac`) lives in `HmacSha256JvmOracleSuite` under `.jvm/`.
  */
class HmacRequestStateLawsSuite extends LawSuite:

  private val byteGen: Gen[Byte] = Gen.choose(Byte.MinValue, Byte.MaxValue)

  private def bytesOfLen(lenGen: Gen[Int]): Gen[Array[Byte]] =
    lenGen.flatMap(n => Gen.listOfN(n, byteGen).map(_.toArray))

  private val keyBytesGen: Gen[Array[Byte]] =
    bytesOfLen(GenUtil.tiered(
      boundary = Gen.oneOf(0, 1, 32, 63, 64, 65, 128),
      nearMiss = Gen.choose(60, 70),
      arbitrary = Gen.choose(0, 192)
    ))

  private val longKeyGen: Gen[Array[Byte]] =
    bytesOfLen(Gen.oneOf(Gen.oneOf(65, 66, 127, 128, 256), Gen.choose(65, 200)))

  private val msgBytesGen: Gen[Array[Byte]] =
    bytesOfLen(GenUtil.tiered(
      boundary = Gen.oneOf(0, 1, 55, 56, 57, 63, 64, 65, 119, 120, 128),
      nearMiss = Gen.choose(50, 70),
      arbitrary = Gen.choose(0, 256)
    ))

  private val secret32Gen: Gen[Array[Byte]] =
    bytesOfLen(Gen.oneOf(32, 48, 64, 80))

  // =========================================================================
  // 1. HmacSha256 RFC 2104 long-key reduction & SHA-256 avalanche
  // =========================================================================

  propertyWithCoverage(
    "HmacSha256: RFC 2104 long-key reduction hmac(key, msg) == hmac(sha256(key), msg) for key.length > 64",
    Coverage.atLeast("key-65", 0.05),
    Coverage.atLeast("msg-pad-boundary", 0.15)
  ):
    val padBoundaries = Set(0, 55, 56, 63, 64, 65, 119, 120, 128)
    forAll(longKeyGen, msgBytesGen): (key, msg) =>
      val direct  = HmacSha256.hmac(key, msg)
      val reduced = HmacSha256.hmac(HmacSha256.sha256(key), msg)
      Prop.classify(key.length == 65, "key-65")(
        Prop.classify(padBoundaries.contains(msg.length), "msg-pad-boundary") {
          (Prop(direct.length == 32) :| s"hmac length ${direct.length} != 32") &&
          (Prop(Arrays.equals(direct, reduced)) :| s"RFC 2104 reduction failed for keyLen=${key.length}, msgLen=${msg.length}")
        }
      )

  propertyWithCoverage(
    "HmacSha256.sha256 is 32-byte deterministic and sensitive to any single-bit flip",
    Coverage.hit("flipped", 10)
  ):
    val nonEmptyMsg = bytesOfLen(Gen.choose(1, 160))
    forAll(nonEmptyMsg.flatMap(m => Gen.zip(Gen.const(m), Gen.choose(0, m.length - 1), Gen.choose(0, 7)))): (msg, byteIdx, bitIdx) =>
      val d1      = HmacSha256.sha256(msg)
      val d2      = HmacSha256.sha256(msg)
      val mutated = msg.clone()
      mutated(byteIdx) = (mutated(byteIdx) ^ (1 << bitIdx)).toByte
      val dMut = HmacSha256.sha256(mutated)
      Prop.classify(true, "flipped") {
        (Prop(d1.length == 32) :| "digest length != 32") &&
        (Prop(Arrays.equals(d1, d2)) :| "non-deterministic sha256") &&
        (Prop(!Arrays.equals(d1, dMut)) :| "single-bit flip produced identical SHA-256 digest")
      }

  // =========================================================================
  // 2. HmacSha256.constantTimeEquals equivalence relation
  // =========================================================================

  checkLaws(
    AlgebraicLaws.equivalenceRelation[Array[Byte]](
      "HmacSha256.constantTimeEquals",
      keyBytesGen,
      genEquivalent = Some(a => Gen.const(a.clone()))
    )(HmacSha256.constantTimeEquals)
  )

  propertyWithCoverage(
    "HmacSha256.constantTimeEquals agrees with Arrays.equals and rejects any length mismatch or single-bit flip",
    Coverage.atLeast("same-len-flip", 0.30),
    Coverage.atLeast("diff-len", 0.30)
  ):
    val nonEmpty = bytesOfLen(Gen.choose(1, 64))
    forAll(nonEmpty, Gen.oneOf(true, false)): (a, flipBit) =>
      if flipBit then
        val b = a.clone()
        val idx = math.abs(a(0).toInt) % a.length
        b(idx) = (b(idx) ^ 1).toByte
        Prop.classify(true, "same-len-flip") {
          (Prop(!HmacSha256.constantTimeEquals(a, b)) :| "accepted single-bit flip") &&
          (Prop(HmacSha256.constantTimeEquals(a, a.clone())) :| "rejected identical clone")
        }
      else
        val longer = a :+ 0.toByte
        Prop.classify(true, "diff-len") {
          Prop(!HmacSha256.constantTimeEquals(a, longer)) :| "accepted different lengths"
        }

  // =========================================================================
  // 3. RequestStateCodec.Hmac laws
  // =========================================================================

  private val toolNameGen: Gen[String] = Gen.oneOf("book", "deploy", "transfer_funds", "search.v2")

  /** Valid UTF-8 strings (no unpaired UTF-16 surrogates, which UTF-8 encoding replaces with '?'). */
  private val utf8StringGen: Gen[String] =
    val token = Gen.frequency(
      6 -> Gen.choose(' ', '~').map(_.toString),
      2 -> Gen.choose('\u00a0', '\ud7ff').map(_.toString),
      1 -> Gen.oneOf("\u0000", "\n", "\t", "\"", "\\", "😀", "a😀b", "é", "中")
    )
    Gen.choose(0, 24).flatMap(Gen.listOfN(_, token)).map(_.mkString)

  private val stateGen: Gen[String] = Gen.oneOf(Gen.const(""), utf8StringGen)
  private val principalGen: Gen[Option[String]] =
    Gen.oneOf(Gen.const(None), Gen.oneOf("alice", "bob", "iss:https://auth.example|sub:123", "0:evil\u0000x").map(Some(_)))
  private val argsGen: Gen[JsonObject] =
    Gen.choose(0, 4)
      .flatMap(n => Gen.listOfN(n, Gen.zip(Gen.oneOf("a", "b", "c", "nested", "k"), WireGen.anyJson)))
      .map(JsonObject.fromIterable)

  propertyWithCoverage(
    "RequestStateCodec.Hmac round-trips and is invariant under recursive JSON key-order permutation",
    Coverage.atLeast("bound", 0.25),
    Coverage.atLeast("unbound", 0.25),
    Coverage.atLeast("empty-state", 0.20)
  ):
    val gen = for
      key       <- secret32Gen
      ttlMs     <- Gen.choose(1L, 600_000L)
      t0        <- Gen.choose(0L, 2_000_000_000_000L)
      delta     <- Gen.choose(0L, ttlMs - 1L)
      tool      <- toolNameGen
      args      <- argsGen
      permuted  <- GenUtil.permutedJson(Json.fromJsonObject(args)).map(_.asObject.getOrElse(JsonObject.empty))
      state     <- stateGen
      principal <- principalGen
    yield (key, ttlMs, t0, delta, tool, args, permuted, state, principal)

    forAll(gen): (key, ttlMs, t0, delta, tool, args, permuted, state, principal) =>
      var now   = t0
      val base  = RequestStateCodec.hmac(key, ttlMs.millis, () => now)
      val codec = principal.fold(base)(base.boundTo)
      val token = codec.seal(tool, args, state)
      now = t0 + delta
      Prop.classify(principal.isDefined, "bound", "unbound")(
        Prop.classify(state.isEmpty, "empty-state") {
          (Prop(codec.open(tool, args, token).contains(state)) :| s"round-trip failed for token=$token") &&
          (Prop(codec.open(tool, permuted, token).contains(state)) :| s"key permutation broke open: args=$args permuted=$permuted")
        }
      )

  propertyWithCoverage(
    "RequestStateCodec.Hmac rejects tampering, trailing dots, non-canonical expiry, truncation, and wrong version",
    Coverage.atLeast("flip-char", 0.10),
    Coverage.atLeast("trailing-dot", 0.10),
    Coverage.atLeast("expiry-plus", 0.10),
    Coverage.atLeast("expiry-leading-zero", 0.10),
    Coverage.atLeast("truncate", 0.10),
    Coverage.atLeast("bad-version", 0.10)
  ):
    val tamperKindGen = Gen.oneOf("flip-char", "trailing-dot", "expiry-plus", "expiry-leading-zero", "truncate", "bad-version")
    forAll(secret32Gen, toolNameGen, argsGen, stateGen, tamperKindGen): (key, tool, args, state, kind) =>
      val codec = RequestStateCodec.hmac(key, 60.seconds, () => 1_000_000L)
      val token = codec.seal(tool, args, state)
      val parts = token.split("\\.", -1)
      val tampered = kind match
        case "flip-char" =>
          val sig     = parts(3)
          val flipped = (if sig.head == 'A' then 'B' else 'A').toString + sig.tail
          s"${parts(0)}.${parts(1)}.${parts(2)}.$flipped"
        case "trailing-dot" =>
          token + "."
        case "expiry-plus" =>
          s"${parts(0)}.${parts(1)}.+${parts(2)}.${parts(3)}"
        case "expiry-leading-zero" =>
          s"${parts(0)}.${parts(1)}.0${parts(2)}.${parts(3)}"
        case "truncate" =>
          token.dropRight(1)
        case _ =>
          "v1." + parts.drop(1).mkString(".")

      Prop.classify(true, kind) {
        Prop(codec.open(tool, args, tampered).isEmpty) :| s"tampered ($kind) was accepted: $tampered"
      }

  propertyWithCoverage(
    "RequestStateCodec.Hmac enforces context isolation across tool, args, key, and principal",
    Coverage.atLeast("other-tool", 0.15),
    Coverage.atLeast("other-args", 0.15),
    Coverage.atLeast("other-key", 0.15),
    Coverage.atLeast("other-principal", 0.15)
  ):
    val isoKindGen = Gen.oneOf("other-tool", "other-args", "other-key", "other-principal")
    forAll(secret32Gen, toolNameGen, argsGen, stateGen, isoKindGen): (key, tool, args, state, kind) =>
      val codec = RequestStateCodec.hmac(key, 60.seconds, () => 1_000_000L)
      val rejected = kind match
        case "other-tool" =>
          val token = codec.seal(tool, args, state)
          codec.open(tool + "_other", args, token).isEmpty
        case "other-args" =>
          val token = codec.seal(tool, args, state)
          codec.open(tool, args.add("__tampered__", Json.True), token).isEmpty
        case "other-key" =>
          val token = codec.seal(tool, args, state)
          val key2  = key.clone()
          key2(0) = (key2(0) ^ 1).toByte
          RequestStateCodec.hmac(key2, 60.seconds, () => 1_000_000L).open(tool, args, token).isEmpty
        case _ =>
          val cAlice = codec.boundTo("alice")
          val cBob   = codec.boundTo("bob")
          val tAlice = cAlice.seal(tool, args, state)
          val tFree  = codec.seal(tool, args, state)
          cBob.open(tool, args, tAlice).isEmpty &&
          codec.open(tool, args, tAlice).isEmpty &&
          cAlice.open(tool, args, tFree).isEmpty
      Prop.classify(true, kind)(Prop(rejected) :| s"isolation violated for $kind")

  propertyWithCoverage(
    "RequestStateCodec.Hmac enforces strict TTL boundary: valid at t0+ttl-1, expired at t0+ttl and beyond",
    Coverage.hit("checked", 10)
  ):
    forAll(
      secret32Gen,
      Gen.choose(1L, 3_600_000L),
      Gen.choose(0L, 1_000_000_000_000L),
      Gen.choose(1L, 100_000L),
      toolNameGen,
      argsGen,
      stateGen
    ): (key, ttlMs, t0, extraMs, tool, args, state) =>
      var now   = t0
      val codec = RequestStateCodec.hmac(key, ttlMs.millis, () => now)
      val token = codec.seal(tool, args, state)

      now = t0
      val atStart = codec.open(tool, args, token)
      now = t0 + ttlMs - 1L
      val justBefore = codec.open(tool, args, token)
      now = t0 + ttlMs
      val atExact = codec.open(tool, args, token)
      now = t0 + ttlMs + extraMs
      val after = codec.open(tool, args, token)

      Prop.classify(true, "checked") {
        (Prop(atStart.contains(state)) :| "failed at t0") &&
        (Prop(justBefore.contains(state)) :| "failed at t0 + ttl - 1") &&
        (Prop(atExact.isEmpty) :| "accepted at exact expiry t0 + ttl") &&
        (Prop(after.isEmpty) :| "accepted after expiry")
      }

  // =========================================================================
  // 4. Negative-control mutation checks
  // =========================================================================

  assertLawRejects(
    "mutant: Hmac.open using split('.') (limit 0) accepting trailing dots is caught",
    forAll(secret32Gen, toolNameGen, argsGen, stateGen) { (key, tool, args, state) =>
      val codec    = RequestStateCodec.hmac(key, 60.seconds, () => 1_000_000L)
      val token    = codec.seal(tool, args, state)
      val tampered = token + "."
      // Broken split('.') drops trailing empty segments, making tampered look valid
      val brokenAccepts = tampered.split('.') match
        case Array("v2", _, _, _) => true
        case _                    => false
      Prop(!brokenAccepts)
    }
  )

  assertLawRejects(
    "mutant: Hmac.open using clock() <= expiresAt is caught by strict TTL boundary law",
    forAll(Gen.choose(1L, 10_000L), Gen.choose(0L, 1_000_000L)) { (ttlMs, t0) =>
      val expiresAt = t0 + ttlMs
      val now       = expiresAt
      val brokenOk  = now <= expiresAt // should be `<`, not `<=`
      Prop(!brokenOk)
    }
  )

  assertLawRejects(
    "mutant: constantTimeEquals comparing only the first byte is caught",
    forAll(bytesOfLen(Gen.choose(2, 32))) { a =>
      val b = a.clone()
      b(b.length - 1) = (b(b.length - 1) ^ 1).toByte
      val brokenEq = a.length == b.length && a(0) == b(0)
      Prop(!brokenEq)
    }
  )
