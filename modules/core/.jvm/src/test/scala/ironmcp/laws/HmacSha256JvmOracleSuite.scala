package ironmcp
package laws

import ironmcp.server.HmacSha256
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll

import java.security.MessageDigest
import java.util.Arrays
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

/** JVM-only differential oracle tests comparing `ironmcp.server.HmacSha256` against JDK JCA (`MessageDigest("SHA-256")`
  * and `Mac("HmacSHA256")`) across arbitrary keys (including 0, 63, 64, 65, 256 byte boundaries) and messages (including
  * SHA-256 55/56/64-byte padding boundaries).
  */
class HmacSha256JvmOracleSuite extends LawSuite:

  private val byteGen: Gen[Byte] = Gen.choose(Byte.MinValue, Byte.MaxValue)

  private def bytesOfLen(lenGen: Gen[Int]): Gen[Array[Byte]] =
    lenGen.flatMap(n => Gen.listOfN(n, byteGen).map(_.toArray))

  private val keyGen: Gen[Array[Byte]] =
    bytesOfLen(GenUtil.tiered(
      boundary = Gen.frequency(
        1 -> Gen.const(0),
        1 -> Gen.const(1),
        1 -> Gen.const(32),
        2 -> Gen.const(63),
        3 -> Gen.const(64),
        2 -> Gen.const(65),
        1 -> Gen.const(128),
        1 -> Gen.const(256)
      ),
      nearMiss = Gen.choose(60, 70),
      arbitrary = Gen.choose(0, 256)
    ))

  private val msgGen: Gen[Array[Byte]] =
    bytesOfLen(GenUtil.tiered(
      boundary = Gen.oneOf(0, 1, 55, 56, 57, 63, 64, 65, 119, 120, 128, 512, 1024),
      nearMiss = Gen.choose(50, 70),
      arbitrary = Gen.choose(0, 1024)
    ))

  private def jcaSha256(msg: Array[Byte]): Array[Byte] =
    MessageDigest.getInstance("SHA-256").digest(msg)

  private def jcaHmacSha256(key: Array[Byte], msg: Array[Byte]): Array[Byte] =
    val mac = Mac.getInstance("HmacSHA256")
    // JCA SecretKeySpec forbids empty byte arrays; per RFC 2104 an empty key zero-pads to 64 zero bytes.
    val effectiveKey = if key.isEmpty then new Array[Byte](64) else key
    mac.init(new SecretKeySpec(effectiveKey, "HmacSHA256"))
    mac.doFinal(msg)

  propertyWithCoverage(
    "HmacSha256.sha256 matches JCA MessageDigest(\"SHA-256\") across all lengths and padding boundaries",
    Coverage.atLeast("pad-boundary", 0.20),
    Coverage.atLeast("general", 0.40)
  ):
    val boundaries = Set(0, 55, 56, 57, 63, 64, 65, 119, 120, 128)
    forAll(msgGen): msg =>
      val ours = HmacSha256.sha256(msg)
      val jdk  = jcaSha256(msg)
      Prop.classify(boundaries.contains(msg.length), "pad-boundary", "general") {
        Prop(Arrays.equals(ours, jdk)) :| s"SHA-256 mismatch at len=${msg.length}"
      }

  propertyWithCoverage(
    "HmacSha256.hmac matches JCA Mac(\"HmacSHA256\") across key lengths 0..256 and message lengths 0..1024",
    Coverage.atLeast("key-short", 0.20),
    Coverage.hit("key-64", 2),
    Coverage.atLeast("key-long", 0.20)
  ):
    forAll(keyGen, msgGen): (key, msg) =>
      val ours = HmacSha256.hmac(key, msg)
      val jdk  = jcaHmacSha256(key, msg)
      val keyLabel =
        if key.length < 64 then "key-short"
        else if key.length == 64 then "key-64"
        else "key-long"
      Prop.classify(true, keyLabel) {
        Prop(Arrays.equals(ours, jdk)) :| s"HMAC-SHA256 mismatch at keyLen=${key.length}, msgLen=${msg.length}"
      }

  assertLawRejects(
    "mutant: HMAC truncating keys > 64 bytes instead of hashing them is caught by JCA oracle",
    forAll(bytesOfLen(Gen.choose(65, 128)), msgGen) { (key, msg) =>
      val broken = HmacSha256.hmac(key.take(64), msg)
      val jdk    = jcaHmacSha256(key, msg)
      Prop(Arrays.equals(broken, jdk))
    }
  )
