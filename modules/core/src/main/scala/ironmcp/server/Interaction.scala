package ironmcp
package server

import io.circe.{Decoder, Json, JsonObject, Printer}
import io.circe.syntax.*
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import scala.concurrent.duration.*

/** What an interactive tool's handler returns: either it needs input from the
  * client first (`Left`, built with [[ToolContext.ask]]), or it is done.
  */
type Interaction[+O] = Either[InputRequiredResult, O]

object Interaction:
  def done[O](value: O): Interaction[O] = Right(value)

/** Protects `requestState` on its trip through the client.
  *
  * A stateless server keeps a multi-round tool's progress in `requestState`, and
  * the client hands it back on the retry. The client can change it on the way,
  * so a server that trusts it as-is can be talked into skipping a confirmation
  * or acting on details the user never approved. The codec seals the state
  * when it leaves and refuses it on the way back if it was altered, moved to
  * another call, or (for [[RequestStateCodec.hmac]]) has expired or comes back
  * from another principal.
  */
trait RequestStateCodec:
  def seal(tool: String, arguments: JsonObject, state: String): String
  def open(tool: String, arguments: JsonObject, token: String): Option[String]

object RequestStateCodec:

  /** HMAC-SHA256 over the state, the tool name, the call's arguments, an expiry
    * time and, once [[Hmac.boundTo]] names one, the caller. A sealed state
    * cannot be edited, replayed on another tool or with other arguments, used
    * after `ttl`, or (when bound) used by another principal. Replicas behind a
    * load balancer must share the key, and their clocks must roughly agree.
    *
    * Within `ttl` the same principal can still send the same sealed state with
    * the same arguments more than once: the codec is stateless, so it cannot
    * tell a retry from a replay. A step that must run only once (a payment, a
    * send) needs a nonce in the state that the server records as used.
    *
    * The state itself is only encoded, not encrypted: do not put secrets in it.
    *
    * @param ttl how long a sealed state stays valid; long enough for a person to
    *   answer the question it carries
    * @param clock the current time in epoch milliseconds (for tests)
    */
  def hmac(
      key: Array[Byte],
      ttl: FiniteDuration = DefaultTtl,
      clock: () => Long = () => System.currentTimeMillis()
  ): Hmac =
    require(key.length >= 32, "a requestState key needs at least 32 bytes")
    require(ttl > Duration.Zero, "a requestState ttl must be positive")
    Hmac(key.clone(), ttl.toMillis, clock, None)

  /** How long an [[hmac]]-sealed state stays valid unless told otherwise. */
  val DefaultTtl: FiniteDuration = 15.minutes

  /** The [[hmac]] codec. Bind it to the authenticated caller per request with
    * [[boundTo]], where the server is built for that caller:
    *
    * {{{
    * val states = RequestStateCodec.hmac(key)
    * McpAuthServer.routesFor(validator, config) { (_, claims) =>
    *   claims.principal match   // iss + sub, or iss + client_id
    *     case Some(caller) =>
    *       given RequestStateCodec = states.boundTo(caller)
    *       IO.pure(Right(McpServer[IO](info, tools = Some(ToolSet.of(book)))))   // def book(using RequestStateCodec)
    *     case None => IO.pure(Left(Response[IO](Status.Forbidden)))   // no identity to bind to
    * }
    * }}}
    */
  final class Hmac private[RequestStateCodec] (
      secret: Array[Byte],
      ttlMillis: Long,
      clock: () => Long,
      principal: Option[String]
  ) extends RequestStateCodec:
    private val encoder = Base64.getUrlEncoder.withoutPadding
    private val decoder = Base64.getUrlDecoder

    /** The same key and ttl, sealing and opening only for `principal`: a state
      * sealed for one principal does not open for another, nor for an unbound
      * codec, nor the other way round.
      */
    def boundTo(principal: String): Hmac = Hmac(secret, ttlMillis, clock, Some(principal))

    private def mac(tool: String, arguments: JsonObject, expiresAt: Long, state: String): Array[Byte] =
      // Arguments are compared by content, not by the client's key order. The
      // principal is length-prefixed so no principal can run into the fields after it.
      val canonical = Json.fromJsonObject(arguments).printWith(Printer.noSpaces.copy(sortKeys = true))
      val bound     = principal.fold("-")(p => s"${p.length}:$p")
      HmacSha256.hmac(secret, s"v2\u0000$tool\u0000$canonical\u0000$bound\u0000$expiresAt\u0000$state".getBytes(UTF_8))

    def seal(tool: String, arguments: JsonObject, state: String): String =
      val expiresAt = clock() + ttlMillis
      val payload   = encoder.encodeToString(state.getBytes(UTF_8))
      s"v2.$payload.$expiresAt.${encoder.encodeToString(mac(tool, arguments, expiresAt, state))}"

    def open(tool: String, arguments: JsonObject, token: String): Option[String] =
      token.split("\\.", -1) match
        case Array("v2", payload, expires, signature) =>
          for
            state     <- scala.util.Try(String(decoder.decode(payload), UTF_8)).toOption
            expiresAt <- expires.toLongOption
            if expiresAt.toString == expires // one spelling per token: no "+", no leading zeros
            received  <- scala.util.Try(decoder.decode(signature)).toOption
            if HmacSha256.constantTimeEquals(received, mac(tool, arguments, expiresAt, state))
            if clock() < expiresAt
          yield state
        case _ => None

  /** Passes the state through untouched. Only for tests, or for a tool whose
    * state carries nothing a client could gain by changing.
    */
  val unprotected: RequestStateCodec = new RequestStateCodec:
    def seal(tool: String, arguments: JsonObject, state: String): String         = state
    def open(tool: String, arguments: JsonObject, token: String): Option[String] = Some(token)

/** What an interactive tool can see of the request beyond its arguments. */
final class ToolContext private[server] (val params: CallToolParams, val requestState: Option[String]):

  def clientCapabilities: ClientCapabilities = params._meta.clientCapabilities

  /** The client's raw answer under `key`, whatever was asked. */
  def raw(key: String): Option[Json] = params.inputResponses.flatMap(_.get(key))

  /** The client's answer to the elicitation sent under `key`, if it sent one. */
  def response(key: String): Option[ElicitResult] =
    raw(key).flatMap(_.as[ElicitResult].toOption)

  /** The completion the client's model produced for the [[Sample]] sent under
    * `key`. It is model output the server did not control: untrusted input.
    */
  def sampled(key: String): Option[CreateMessageResult] =
    raw(key).flatMap(_.as[CreateMessageResult].toOption)

  /** The sampled text for `key`, when the model answered with text. */
  def sampledText(key: String): Option[String] =
    sampled(key).collect { case CreateMessageResult(_, ContentBlock.Text(text, _, _), _, _) => text }

  /** The client's roots, for the [[Roots.list]] sent under `key`. */
  def roots(key: String): Option[List[Root]] =
    raw(key).flatMap(_.as[ListRootsResult].toOption).map(_.roots)

  /** The accepted form content under `key`, decoded into `R`. The content is
    * user input, so it is validated like tool arguments: every refinement on
    * `R` must hold, or this is `None`.
    */
  def accepted[R: Decoder](key: String): Option[R] =
    response(key)
      .filter(_.action == ElicitAction.Accept)
      .flatMap(_.content)
      .flatMap(content => Json.fromJsonObject(content).as[R].toOption)

  /** Ends this round asking the client for input; `state` comes back on the retry. */
  def ask(state: String)(requests: (String, InputRequest)*): Interaction[Nothing] =
    Left(InputRequiredResult(inputRequests = Some(requests.map((key, request) => key -> request.asJson).toMap), requestState = Some(state)))

object Elicit:

  /** A form whose fields are `R`'s: the requested schema is derived from it,
    * and [[ToolContext.accepted]] decodes the answer back into it.
    */
  def form[R](message: NonEmptyString)(using schema: JsonSchemaOf[R]): InputRequest =
    InputRequest.elicit(ElicitFormParams(message, schema.schema.as[ObjectSchema].getOrElse(ObjectSchema.empty)))

  /** Sends the user to `url` (a sign-in, a consent page) and asks them to come
    * back. The answer says only whether they agreed to go
    * ([[ToolContext.response]]); what happened there, the server learns its
    * own way, by `elicitationId`.
    */
  def url(message: NonEmptyString, url: Uri, elicitationId: NonEmptyString): InputRequest =
    InputRequest.elicitUrl(ElicitUrlParams(message, url, elicitationId))

object Sample:

  /** Asks the client's model to complete one user message. */
  def message(
      prompt: String,
      maxTokens: PositiveInt,
      systemPrompt: Option[String] = None,
      modelPreferences: Option[ModelPreferences] = None,
      temperature: Option[Double] = None
  ): InputRequest =
    InputRequest.sample(
      CreateMessageParams(
        messages = List(SamplingMessage(Role.user, ContentBlock.Text(prompt))),
        maxTokens = maxTokens,
        systemPrompt = systemPrompt,
        modelPreferences = modelPreferences,
        temperature = temperature
      )
    )

  /** A full `sampling/createMessage`, for a conversation or non-text content. */
  def apply(params: CreateMessageParams): InputRequest = InputRequest.sample(params)

object Roots:

  /** Asks the client for its filesystem roots; read them with [[ToolContext.roots]]. */
  val list: InputRequest = InputRequest.listRoots
