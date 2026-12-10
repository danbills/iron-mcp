package ironmcp
package protocol

import io.circe.{Codec, Decoder, Encoder, HCursor, JsonObject}
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEncoder}

import scala.compiletime.constValueTuple
import scala.deriving.Mirror

/** Wire-level Circe derivation for MCP protocol models.
  *
  *   - Decoding honors Scala default parameter values (`Configuration.default.withDefaults`),
  *     so omitted defaulted fields (such as `resultType = ResultType.Complete` or
  *     `ElicitFormParams.mode = Some("form")`) decode cleanly instead of failing.
  *   - Encoding omits only fields whose value is `None` (shallow, per-field), never
  *     emitting `"field": null` for absent optional fields while preserving intentional
  *     `null`s in non-`Option` `Json` fields (e.g. `LoggingMessageParams.data`) and nested
  *     inside user payloads (`arguments`, `structuredContent`, `ElicitResult.content`,
  *     `CreateMessageParams.metadata`, `_meta`).
  *
  * Zero reflection: derives entirely at compile time from Scala 3 `Mirror`s, so it
  * cross-compiles identically on JVM, Scala Native, and Scala.js.
  */
trait WireCodec[A] extends Codec.AsObject[A]

object WireCodec:

  val defaultConfiguration: Configuration = Configuration.default.withDefaults

  def from[A](dec: Decoder[A], enc: Encoder.AsObject[A]): WireCodec[A] =
    new WireCodec[A]:
      def apply(c: HCursor): Decoder.Result[A] = dec(c)
      def encodeObject(a: A): JsonObject       = enc.encodeObject(a)

  def omitNone[A <: Product](base: Encoder.AsObject[A], labels: Array[String]): Encoder.AsObject[A] =
    Encoder.AsObject.instance[A] { value =>
      var obj = base.encodeObject(value)
      var i   = 0
      while i < labels.length do
        value.productElement(i) match
          case None => obj = obj.remove(labels(i))
          case _    => ()
        i += 1
      obj
    }

  inline def encoder[A <: Product](using mirror: Mirror.ProductOf[A]): Encoder.AsObject[A] =
    given Configuration = defaultConfiguration
    val base            = ConfiguredEncoder.derived[A]
    val labels          = constValueTuple[mirror.MirroredElemLabels].productIterator.map(_.toString).toArray
    omitNone(base, labels)

  inline def decoder[A](using Mirror.Of[A]): Decoder[A] =
    given Configuration = defaultConfiguration
    ConfiguredDecoder.derived[A]

  inline def derived[A <: Product](using Mirror.ProductOf[A]): WireCodec[A] =
    from(decoder[A], encoder[A])
