package ironmcp
package protocol

import io.circe.*

/** A server saying "I cannot answer until the client does something for me" —
  * sampling, elicitation, or a roots listing.
  *
  * Only `tools/call`, `prompts/get` and `resources/read` may return this, which
  * is why it is a distinct type rather than a flag on every result: the
  * dispatcher can only produce it where the spec allows it.
  */
final case class InputRequiredResult(
    inputRequests: Option[Map[String, Json]] = None,
    requestState: Option[String] = None,
    resultType: ResultType = ResultType.InputRequired,
    _meta: Option[ResultMeta] = None
)

object InputRequiredResult:
  private val derivedEncoder: Encoder.AsObject[InputRequiredResult] = WireCodec.encoder[InputRequiredResult]
  private val derivedDecoder: Decoder[InputRequiredResult]          = WireCodec.decoder[InputRequiredResult]

  given Codec.AsObject[InputRequiredResult] = Codec.AsObject.from(
    Decoder.instance { cursor =>
      for
        rt <- cursor.get[ResultType]("resultType")
        _ <- Either.cond(
               rt == ResultType.InputRequired,
               (),
               DecodingFailure(s"expected resultType 'input_required', got $rt", cursor.history)
             )
        result <- derivedDecoder(cursor)
      yield result
    },
    derivedEncoder
  )

/** The three results a client can hand back. */
enum ClientCapabilityNeeded:
  case Sampling, Elicitation, ElicitationUrl, Roots

object ClientCapabilityNeeded:
  extension (self: ClientCapabilityNeeded)
    def satisfiedBy(capabilities: ClientCapabilities): Boolean = self match
      case ClientCapabilityNeeded.Sampling       => capabilities.supportsSampling
      case ClientCapabilityNeeded.Elicitation    => capabilities.supportsElicitation
      case ClientCapabilityNeeded.ElicitationUrl => capabilities.elicitation.flatMap(_.url).isDefined
      case ClientCapabilityNeeded.Roots          => capabilities.supportsRoots
