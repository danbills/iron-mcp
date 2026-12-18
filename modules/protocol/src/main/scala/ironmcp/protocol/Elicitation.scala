package ironmcp
package protocol

import io.circe.*
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*

type ElicitFormMode = String :| StrictEqual["form"]
type ElicitUrlMode  = String :| StrictEqual["url"]

/** One request a server embeds in an `input_required` result: `{method, params}`.
  * The client answers it by putting the bare result under the same key in
  * `inputResponses` on its retry.
  */
final case class InputRequest(method: NonEmptyString, params: Option[Json] = None)

object InputRequest:
  given Codec.AsObject[InputRequest] = WireCodec.derived

  val ElicitMethod: NonEmptyString = "elicitation/create"
  val SampleMethod: NonEmptyString = "sampling/createMessage"
  val RootsMethod: NonEmptyString  = "roots/list"

  /** A form-mode `elicitation/create`. */
  def elicit(params: ElicitFormParams): InputRequest = InputRequest(ElicitMethod, Some(params.asJson))

  /** A URL-mode `elicitation/create`: the user goes to a page (a sign-in, a
    * payment) rather than filling a form.
    */
  def elicitUrl(params: ElicitUrlParams): InputRequest = InputRequest(ElicitMethod, Some(params.asJson))

  /** A `sampling/createMessage`: a completion from the client's model. */
  def sample(params: CreateMessageParams): InputRequest = InputRequest(SampleMethod, Some(params.asJson))

  /** A `roots/list`: the client's filesystem roots. */
  val listRoots: InputRequest = InputRequest(RootsMethod, Some(Json.obj()))

  /** The client capability one embedded request needs: a URL-mode elicitation
    * needs `elicitation.url`, which a client declares separately from forms.
    */
  def needsOf(request: InputRequest): Option[ClientCapabilityNeeded] =
    val urlMode = request.method == ElicitMethod && request.params.exists(_.hcursor.get[String]("mode").contains("url"))
    if urlMode then Some(ClientCapabilityNeeded.ElicitationUrl) else needs(request.method)

  /** The client capability an embedded request needs, when it is one the spec defines. */
  def needs(method: String): Option[ClientCapabilityNeeded] = method match
    case "elicitation/create"     => Some(ClientCapabilityNeeded.Elicitation)
    case "sampling/createMessage" => Some(ClientCapabilityNeeded.Sampling)
    case "roots/list"             => Some(ClientCapabilityNeeded.Roots)
    case _                        => None

/** Form-mode `elicitation/create` params. The requested schema is a flat object
  * of primitive fields, per the spec.
  */
final case class ElicitFormParams(
    message: NonEmptyString,
    requestedSchema: ObjectSchema,
    // Optional on the wire: the spec's own examples sometimes leave it out.
    mode: Option[ElicitFormMode] = Some("form"),
    _meta: Option[MetaObject] = None
) derives WireCodec

/** URL-mode `elicitation/create` params: the client shows `message` and offers
  * to open `url`, where the interaction happens out of band (the server never
  * sees what the user types there). `elicitationId` names the interaction, so
  * the server can match its completion.
  */
final case class ElicitUrlParams(
    message: NonEmptyString,
    url: Uri,
    elicitationId: NonEmptyString,
    mode: ElicitUrlMode = "url",
    _meta: Option[MetaObject] = None
) derives WireCodec

enum ElicitAction:
  case Accept, Decline, Cancel

object ElicitAction:
  given Encoder[ElicitAction] = action => Json.fromString(action.toString.toLowerCase)
  given Decoder[ElicitAction] = Decoder[String].emap {
    case "accept"  => Right(ElicitAction.Accept)
    case "decline" => Right(ElicitAction.Decline)
    case "cancel"  => Right(ElicitAction.Cancel)
    case other     => Left(s"not an elicitation action: $other")
  }

/** What the client sends back for one `elicitation/create`. `content` is the
  * user's untrusted input; decode it into a refined type before using it.
  */
final case class ElicitResult(
    action: ElicitAction,
    content: Option[JsonObject] = None,
    _meta: Option[MetaObject] = None
) derives WireCodec
