package ironmcp
package transport

import io.circe.{Json, parser}
import io.circe.syntax.*
import ironmcp.protocol.*

/** Serialisation rules that apply to every transport.
  *
  * Protocol codecs omit `None` fields themselves rather than stripping nulls
  * globally, so intentional `null` values inside user payloads (`arguments`,
  * `structuredContent`, error `data`, `_meta`, skill `frontmatter`) survive
  * intact, and `Failure(None, _)` keeps its required `"id": null`.
  */
object Wire:

  def encode(message: JsonRpcMessage): String =
    message.asJson.noSpaces

  def decode(raw: String): Either[JsonRpcError, JsonRpcMessage] =
    parser.parse(raw) match
      case Left(failure) =>
        Left(JsonRpcError(ErrorCode.ParseError, nonEmpty(s"invalid JSON: ${failure.message}")))
      case Right(json) =>
        json.as[JsonRpcMessage].left.map { failure =>
          JsonRpcError(ErrorCode.InvalidRequest, nonEmpty(failure.message), Some(failure.message.asJson))
        }

  /** Errors that arise before an id is known are reported against a null id,
    * which JSON-RPC permits precisely for this case.
    */
  def errorResponse(error: JsonRpcError): String =
    encode(JsonRpcMessage.Failure(None, error))

  /** A decoder's message, which the protocol requires non-empty. */
  private[transport] def nonEmpty(value: String): NonEmptyString =
    (if value.isEmpty then "unspecified error" else value).asInstanceOf[NonEmptyString]

  def json(value: Json): String = value.deepDropNullValues.noSpaces
