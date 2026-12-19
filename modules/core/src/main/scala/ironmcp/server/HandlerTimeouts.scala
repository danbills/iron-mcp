package ironmcp
package server

import cats.ApplicativeThrow
import cats.effect.Temporal
import io.circe.Json
import io.circe.syntax.*
import ironmcp.protocol.*

import scala.concurrent.duration.FiniteDuration

/** How long a request may run before the server gives up on it.
  *
  * The most specific limit wins: a tool's entry in `tools` (for `tools/call`),
  * then the method's entry in `methods`, then `default`. With none of them, the
  * request runs as long as it takes, which is what [[McpServer]] does alone.
  *
  * `default` does not apply to the methods in `longLived`: a stream that is
  * meant to stay open (`subscriptions/listen`, the Events extension's
  * `events/stream`) is not a slow request. An entry in `methods` still bounds
  * one of them.
  *
  * A request that runs out of time is answered at once, and its fiber is
  * canceled without waiting: a handler stuck in an uncancelable region or a
  * non-interruptible blocking call does not hold the reply back (its
  * finalizers run when it does give way). The answer is:
  *
  *   - `tools/call` gets a `CallToolResult` with `isError`, because a tool that
  *     does not finish is a tool that failed at its job, and the model can read
  *     that and try something else;
  *   - any other method gets `-32603` with `data.timeoutMs`, since there is no
  *     result shape for "too slow".
  *
  * A notification has no reply to wait for, so it is never timed.
  */
final case class HandlerTimeouts(
    default: Option[FiniteDuration] = None,
    methods: Map[String, FiniteDuration] = Map.empty,
    tools: Map[String, FiniteDuration] = Map.empty,
    longLived: Set[String] = HandlerTimeouts.LongLived
):
  (default.toList ++ methods.values ++ tools.values).foreach { limit =>
    require(limit.length > 0, s"a handler timeout must be positive, got $limit")
  }

  /** The limit for one request, if any. */
  def limitFor(method: String, params: Option[Json]): Option[FiniteDuration] =
    val tool =
      if method == (Method.ToolsCall.wire: String) then
        params.flatMap(_.hcursor.get[String]("name").toOption).flatMap(tools.get)
      else None
    tool.orElse(methods.get(method)).orElse(default.filterNot(_ => longLived.contains(method)))

object HandlerTimeouts:

  /** Methods whose requests are streams meant to stay open, so `default`
    * leaves them alone: `subscriptions/listen` and `events/stream`.
    */
  val LongLived: Set[String] = Set(Method.SubscriptionsListen.wire, "events/stream")

  /** One limit for every request. */
  def apply(limit: FiniteDuration): HandlerTimeouts = HandlerTimeouts(default = Some(limit))

  /** `handler`, with every request it answers bounded by `timeouts`. */
  def wrap[F[_]: Temporal](handler: ServerHandler[F], timeouts: HandlerTimeouts): ServerHandler[F] =
    new Timed(handler, timeouts)

  /** The reply to a request that ran out of time after `limit`. */
  def timedOut(request: JsonRpcMessage.Request, limit: FiniteDuration): JsonRpcMessage =
    val method = request.method: String
    if method == (Method.ToolsCall.wire: String) then
      val name = request.params.flatMap(_.hcursor.get[String]("name").toOption).getOrElse("")
      JsonRpcMessage.Success(
        request.id,
        CallToolResult(content = List(ContentBlock.Text(s"Tool '$name' timed out after $limit.")), isError = Some(true)).asJson
      )
    else
      JsonRpcMessage.Failure(
        Some(request.id),
        JsonRpcError(
          ErrorCode.InternalError,
          s"$method timed out after $limit".assumeNonEmpty,
          Some(Json.obj("timeoutMs" -> Json.fromLong(limit.toMillis)))
        )
      )

  private final class Timed[F[_]](underlying: ServerHandler[F], timeouts: HandlerTimeouts)(using F: Temporal[F])
      extends ServerHandler[F]:

    private def bounded(message: JsonRpcMessage)(run: F[Option[JsonRpcMessage]]): F[Option[JsonRpcMessage]] =
      message match
        case request @ JsonRpcMessage.Request(_, method, params) =>
          timeouts.limitFor(method, params) match
            case Some(limit) =>
              // The handler's own errors travel as values, so the only error
              // left is timeoutAndForget's TimeoutException.
              F.flatMap(F.handleError(F.timeoutAndForget(F.map(F.attempt(run))(Some(_)), limit))(_ => None)) {
                case Some(outcome) => F.fromEither(outcome)
                case None          => F.pure(Some(timedOut(request, limit)))
              }
            case None        => run
        case _ => run

    def handle(message: JsonRpcMessage): F[Option[JsonRpcMessage]] =
      bounded(message)(underlying.handle(message))

    def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[F]): F[Option[JsonRpcMessage]] =
      bounded(message)(underlying.handleRecovering(message))

    override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[F]): F[Option[JsonRpcMessage]] =
      bounded(message)(underlying.handleEmitting(message, emit))

    override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[F])(using
        ApplicativeThrow[F]
    ): F[Option[JsonRpcMessage]] =
      bounded(message)(underlying.handleEmittingRecovering(message, emit))

extension [F[_]](self: ServerHandler[F])
  /** [[HandlerTimeouts.wrap]]: `server.withTimeouts(HandlerTimeouts(30.seconds))`. */
  def withTimeouts(timeouts: HandlerTimeouts)(using Temporal[F]): ServerHandler[F] = HandlerTimeouts.wrap(self, timeouts)
