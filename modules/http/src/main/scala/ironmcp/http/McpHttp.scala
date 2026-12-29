package ironmcp
package http

import cats.data.{Kleisli, OptionT}
import cats.effect.{Async, Concurrent, Deferred, Resource}
import cats.effect.std.Queue
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.Stream
import com.comcast.ip4s.{Host, Port as IpPort, ipv4}
import fs2.io.net.Network
import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*
import ironmcp.server.ServerHandler
import ironmcp.transport.Wire
import org.http4s.*
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.headers.`Content-Type`
import org.http4s.server.Server
import org.typelevel.ci.CIString
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

import java.nio.charset.StandardCharsets.UTF_8

/** The Streamable HTTP binding of revision 2026-07-28, stateless.
  *
  * Every message is its own POST; a request gets one `application/json` reply,
  * a notification gets `202`. There are no sessions and no GET stream, so a GET
  * or DELETE is `405`, and `Mcp-Session-Id` / `Last-Event-ID` are ignored.
  *
  * A request that emits notifications while it runs (progress) is answered
  * with an SSE stream scoped to it instead, when the client's `Accept` allows
  * `text/event-stream`: the notifications as they happen, then the reply, then
  * the end of the stream. The choice is made by what happens first. If the
  * reply is ready before any notification, it goes out as plain JSON, with the
  * same status codes as always. Without `text/event-stream` in `Accept`,
  * notifications are dropped.
  *
  * The headers that mirror the body (`MCP-Protocol-Version`, `Mcp-Method`,
  * `Mcp-Name`) are required and must agree with it; a mismatch is `400` with
  * `-32020`, so a proxy routing on a header and this server reading the body
  * cannot be told two different things.
  *
  * `serverFor` builds the server for each request. That is where per-request
  * context such as an access token's claims gets in: close the tools over it.
  * `McpServer` holds no state, so building one per request costs nothing.
  */
object McpHttp:

  /** 4 MiB: the server's cap on a request body, and [[McpHttpClient]]'s caps
    * on a reply body and on one event of a reply stream.
    */
  val DefaultMaxBodyBytes: Int = 4 * 1024 * 1024

  /** @param path         the MCP endpoint
    * @param allowOrigin  which `Origin` values may call; a browser page from
    *                     anywhere else gets `403` (DNS rebinding guard)
    * @param allowHost    which `Host` values are served, for the same reason
    * @param maxBodyBytes larger bodies get `413` before any parsing
    * @param cors         answer CORS for the origins `allowOrigin` accepts, so
    *                     a host page in a browser (on another port or origin)
    *                     can call: a preflight `OPTIONS` gets `204`, and replies
    *                     carry `Access-Control-Allow-Origin` and expose
    *                     `WWW-Authenticate` and `MCP-Protocol-Version`
    * @param paramHeaders optional mapping from `(method, params)` to
    *                     `Map[argumentProperty, headerSuffix]` declaring
    *                     `Mcp-Param-{Suffix}` headers to validate against
    *                     `params.arguments`
    */
  final case class Config(
      path: EndpointPath = "/mcp",
      allowOrigin: String => Boolean = Loopback.origin,
      allowHost: String => Boolean = Loopback.host,
      maxBodyBytes: Int = DefaultMaxBodyBytes,
      cors: Boolean = false,
      paramHeaders: (String, Option[Json]) => Map[String, String] = (_, _) => Map.empty
  )

  object Loopback:
    private val names = Set("localhost", "127.0.0.1", "[::1]", "::1")

    private def validPortSuffix(suffix: String): Boolean =
      suffix.isEmpty || (suffix.startsWith(":") && suffix.length > 1 && suffix.drop(1).forall(_.isDigit))

    /** `localhost:5000`, `127.0.0.1`, `[::1]:5000`, ... */
    def host(value: String): Boolean =
      if value.startsWith("[") then
        val close = value.indexOf(']')
        close > 0 && validPortSuffix(value.substring(close + 1)) && names.contains(value.substring(0, close + 1).toLowerCase)
      else
        val colon          = value.indexOf(':')
        val (name, suffix) = if colon < 0 then (value, "") else (value.substring(0, colon), value.substring(colon))
        validPortSuffix(suffix) && names.contains(name.toLowerCase)

    def origin(value: String): Boolean =
      val sep = value.indexOf("://")
      if sep <= 0 then false
      else
        val scheme = value.substring(0, sep).toLowerCase
        (scheme == "http" || scheme == "https") && host(value.substring(sep + 3))

  private val supported: String = ironmcp.protocol.LatestProtocolVersion

  val ProtocolVersionHeader: CIString = McpHeaders.ProtocolVersion
  val MethodHeader: CIString          = McpHeaders.Method
  val NameHeader: CIString            = McpHeaders.Name

  private val protocolVersionHeader: Header.Raw = Header.Raw(ProtocolVersionHeader, supported)

  private enum SingleHeader:
    case Missing
    case Single(value: String)
    case Duplicate

  private def singleHeader[F[_]](request: Request[F], name: CIString): SingleHeader =
    request.headers.get(name).map(_.toList) match
      case None           => SingleHeader.Missing
      case Some(h :: Nil) => SingleHeader.Single(h.value)
      case Some(_)        => SingleHeader.Duplicate

  private def withProtocolVersion[F[_]](response: Response[F]): Response[F] =
    response.putHeaders(protocolVersionHeader)

  /** Routes for a server that is the same for every request. */
  def routes[F[_]: Concurrent](server: ServerHandler[F], config: Config): HttpRoutes[F] =
    routesFor(config)(_ => Concurrent[F].pure(Right(server)))

  /** Routes for a server with an effectful per-request `Mcp-Param-*` lookup (e.g. for dynamic catalogs). */
  def routes[F[_]: Concurrent](
      server: ServerHandler[F],
      config: Config,
      paramHeadersF: (String, Option[Json]) => F[Map[String, String]]
  ): HttpRoutes[F] =
    routesFor(config, paramHeadersF)(_ => Concurrent[F].pure(Right(server)))

  def routes[F[_]: Concurrent](server: ServerHandler[F]): HttpRoutes[F] = routes(server, Config())

  def routesFor[F[_]](config: Config)(serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]])(using
      F: Concurrent[F]
  ): HttpRoutes[F] =
    routesForImpl(config, None)(serverFor)

  /** Like [[routesFor]], with an opt-in effectful `Mcp-Param-*` header lookup merged over
    * [[Config.paramHeaders]] for catalogs whose schemas change at runtime.
    */
  def routesFor[F[_]](
      config: Config,
      paramHeadersF: (String, Option[Json]) => F[Map[String, String]]
  )(serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]])(using
      F: Concurrent[F]
  ): HttpRoutes[F] =
    routesForImpl(config, Some(paramHeadersF))(serverFor)

  private def routesForImpl[F[_]](
      config: Config,
      paramHeadersF: Option[(String, Option[Json]) => F[Map[String, String]]]
  )(serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]])(using
      F: Concurrent[F]
  ): HttpRoutes[F] =
    Kleisli { (request: Request[F]) =>
      if request.uri.path.renderString != (config.path: String) then OptionT.none
      else
        val origin = Cors.origin(request, config)
        OptionT.liftF {
          request.method match
            case org.http4s.Method.POST => post(request, config, paramHeadersF, serverFor).map(Cors.reply(origin))
            case org.http4s.Method.OPTIONS if config.cors => F.pure(Cors.preflight(request, origin))
            case _ =>
              F.pure(Response[F](Status.MethodNotAllowed).putHeaders(Header.Raw(CIString("Allow"), "POST"), protocolVersionHeader))
        }
    }

  /** CORS for browser hosts, when [[Config.cors]] is on. Only an origin that
    * `allowOrigin` accepts is ever echoed back, so this opens nothing the
    * Origin check would refuse.
    */
  private object Cors:
    private val exposed = "WWW-Authenticate, MCP-Protocol-Version"

    /** The request's `Origin`, if CORS is on and the single origin is allowed. */
    def origin[F[_]](request: Request[F], config: Config): Option[String] =
      if !config.cors then None
      else
        singleHeader(request, CIString("Origin")) match
          case SingleHeader.Single(o) if config.allowOrigin(o) => Some(o)
          case _                                               => None

    def reply[F[_]](origin: Option[String])(response: Response[F]): Response[F] =
      origin.fold(response)(o =>
        response.putHeaders(
          Header.Raw(CIString("Access-Control-Allow-Origin"), o),
          Header.Raw(CIString("Access-Control-Expose-Headers"), exposed),
          Header.Raw(CIString("Vary"), "Origin")
        )
      )

    /** `204` with what the browser asked to send, for an allowed origin;
      * `403` otherwise.
      */
    def preflight[F[_]](request: Request[F], origin: Option[String]): Response[F] =
      origin match
        case None => Response[F](Status.Forbidden)
        case Some(o) =>
          val asked = request.headers.get(CIString("Access-Control-Request-Headers")).map(_.head.value)
          val allowed = Response[F](Status.NoContent).putHeaders(
            Header.Raw(CIString("Access-Control-Allow-Origin"), o),
            Header.Raw(CIString("Access-Control-Allow-Methods"), "POST, OPTIONS"),
            Header.Raw(CIString("Access-Control-Max-Age"), "600"),
            Header.Raw(CIString("Vary"), "Origin")
          )
          asked.fold(allowed)(h => allowed.putHeaders(Header.Raw(CIString("Access-Control-Allow-Headers"), h)))

  /** Binds the routes to `host:port`. The default host is loopback, as the spec
    * advises for a local server.
    *
    * @param logger Ember's own log (connection and server errors); `None`
    *               discards it
    */
  def serve[F[_]: {Async, Network}](
      routes: HttpRoutes[F],
      port: Port,
      host: String = "127.0.0.1",
      logger: Option[Logger[F]] = None
  ): Resource[F, Server] =
    // `Port` is 1-65535, which ip4s always takes; the Option is ip4s' own type.
    Resource.eval(Async[F].fromOption(IpPort.fromInt(port), IllegalArgumentException(s"$port is not a TCP port"))).flatMap { ipPort =>
      EmberServerBuilder
        .default[F]
        .withLogger(logger.getOrElse(NoOpLogger[F]))
        .withHost(Host.fromString(host).getOrElse(ipv4"127.0.0.1"))
        .withPort(ipPort)
        .withHttpApp(routes.orNotFound)
        .build
    }

  private def isJsonContentType[F[_]](request: Request[F]): Boolean =
    singleHeader(request, CIString("Content-Type")) match
      case SingleHeader.Single(_) =>
        request.contentType.exists(ct =>
          ct.mediaType.mainType.equalsIgnoreCase("application") && ct.mediaType.subType.equalsIgnoreCase("json")
        )
      case _ => false

  private def post[F[_]](
      request: Request[F],
      config: Config,
      paramHeadersF: Option[(String, Option[Json]) => F[Map[String, String]]],
      serverFor: Request[F] => F[Either[Response[F], ServerHandler[F]]]
  )(using F: Concurrent[F]): F[Response[F]] =
    singleHeader(request, CIString("Origin")) match
      case SingleHeader.Duplicate =>
        F.pure(failure(Status.BadRequest, None, ErrorCode.InvalidRequest, "duplicate Origin header"))
      case SingleHeader.Single(o) if !config.allowOrigin(o) =>
        F.pure(failure(Status.Forbidden, None, ErrorCode.InvalidRequest, "origin not allowed"))
      case _ =>
        singleHeader(request, CIString("Host")) match
          case SingleHeader.Duplicate =>
            F.pure(failure(Status.BadRequest, None, ErrorCode.InvalidRequest, "duplicate Host header"))
          case SingleHeader.Single(h) if !config.allowHost(h) =>
            F.pure(failure(Status.Forbidden, None, ErrorCode.InvalidRequest, "host not allowed"))
          case _ =>
            if !isJsonContentType(request) then
              F.pure(failure(Status.UnsupportedMediaType, None, ErrorCode.InvalidRequest, "Content-Type must be application/json"))
            else
              request.body.take(config.maxBodyBytes.toLong + 1).compile.to(Array).flatMap { bytes =>
                if bytes.length > config.maxBodyBytes then
                  F.pure(failure(Status.PayloadTooLarge, None, ErrorCode.InvalidRequest, "request body too large"))
                else
                  Wire.decode(String(bytes, UTF_8)) match
                    case Left(error) => F.pure(failure(Status.BadRequest, None, error))
                    case Right(JsonRpcMessage.Success(_, _) | JsonRpcMessage.Failure(_, _)) =>
                      F.pure(failure(Status.BadRequest, None, ErrorCode.InvalidRequest, "a client does not send responses"))
                    case Right(notification @ JsonRpcMessage.Notification(method, params)) =>
                      checkHeaders(request, method, params, config, paramHeadersF).flatMap {
                        case Some(error) => F.pure(failure(Status.BadRequest, None, error))
                        case None =>
                          serverFor(request).flatMap {
                            case Left(response) => F.pure(withProtocolVersion(response))
                            case Right(server)  => server.handleRecovering(notification).as(accepted)
                          }
                      }
                    case Right(message @ JsonRpcMessage.Request(id, method, params)) =>
                      checkHeaders(request, method, params, config, paramHeadersF).flatMap {
                        case Some(error) => F.pure(failure(Status.BadRequest, Some(id), error))
                        case None =>
                          serverFor(request).flatMap {
                            case Left(response) => F.pure(withProtocolVersion(response))
                            case Right(server)  => answer(server, message, request)
                          }
                      }
              }

  /** Answers one validated request with `server`: plain JSON, or an SSE stream
    * when the request emits notifications and `request` accepts one. For
    * transports that do their own checks first and need the same answer.
    */
  def answer[F[_]: Concurrent](server: ServerHandler[F], message: JsonRpcMessage.Request, request: Request[F]): F[Response[F]] =
    if acceptsEventStream(request) then streamed(server, message)
    else server.handleRecovering(message).map(replied)

  private def accepted[F[_]]: Response[F] =
    Response[F](Status.Accepted).putHeaders(protocolVersionHeader)

  private def replied[F[_]](reply: Option[JsonRpcMessage]): Response[F] = reply match
    case Some(message) => json(statusOf(message), Wire.encode(message))
    case None          => accepted

  private def mediaRangeSpecificity(range: MediaRange): Int =
    if range.mainType == "*" then 0
    else if range.satisfiedBy(MediaType.text.plain) then 1
    else 2

  private def acceptsEventStream[F[_]](request: Request[F]): Boolean =
    val matches = request.headers
      .get[headers.Accept]
      .toList
      .flatMap(_.values.toList)
      .filter(_.mediaRange.satisfiedBy(MediaType.`text/event-stream`))
    matches
      .map(m => mediaRangeSpecificity(m.mediaRange))
      .maxOption
      .exists(best => matches.exists(m => mediaRangeSpecificity(m.mediaRange) == best && m.qValue > QValue.Zero))

  /** Per request, before a handler that emits has to wait for the client. */
  private[http] val MaxQueuedNotifications: Int = 64

  private enum StreamItem:
    case Notify(notification: JsonRpcMessage.Notification)
    case Reply(reply: Option[JsonRpcMessage])
    case Failed(error: Throwable)
    case Canceled

  /** Runs the request with a sink, and answers with SSE only once a
    * notification arrives ahead of the reply. One queue carries both, in order,
    * so the first item decides: a reply means nothing was emitted before it.
    *
    * The queue is bounded: a client that reads slowly slows its own request
    * down instead of filling memory. Once the client is `gone`, nothing waits
    * for room in it, so the request can always be cancelled.
    */
  private def streamed[F[_]](server: ServerHandler[F], message: JsonRpcMessage)(using F: Concurrent[F]): F[Response[F]] =
    (Queue.bounded[F, StreamItem](MaxQueuedNotifications), Deferred[F, Unit]).flatMapN { (queue, gone) =>
      def offer(item: StreamItem): F[Unit] =
        queue.tryOffer(item).ifM(F.unit, F.race(gone.get, queue.offer(item)).void)
      F.uncancelable { poll =>
        server
          .handleEmittingRecovering(message, n => offer(StreamItem.Notify(n)))
          .attempt
          .flatMap {
            case Right(reply) => offer(StreamItem.Reply(reply))
            case Left(err)    => offer(StreamItem.Failed(err))
          }
          .onCancel(offer(StreamItem.Canceled))
          .start
          .flatMap { fiber =>
            val hangUp = gone.complete(()) *> fiber.cancel
            poll(queue.take).onCancel(hangUp).flatMap {
              case StreamItem.Reply(reply) => F.pure(replied(reply))
              case StreamItem.Failed(err)  => F.raiseError(err)
              case StreamItem.Canceled     => F.pure(accepted)
              case StreamItem.Notify(notification) =>
                val rest = Stream.fromQueueUnterminated(queue).takeThrough {
                  case StreamItem.Notify(_) => true
                  case _                    => false
                }
                val events = (Stream.emit(StreamItem.Notify(notification)) ++ rest).flatMap {
                  case StreamItem.Notify(n)          => Stream.emit(ServerSentEvent(data = Some(Wire.encode(n))))
                  case StreamItem.Reply(Some(reply)) => Stream.emit(ServerSentEvent(data = Some(Wire.encode(reply))))
                  case StreamItem.Reply(None)        => Stream.empty
                  case StreamItem.Canceled           => Stream.empty
                  case StreamItem.Failed(err)        => Stream.raiseError[F](err)
                }
                // A client that hangs up stops the request with it.
                F.pure(Response[F](Status.Ok).putHeaders(protocolVersionHeader).withEntity(events.onFinalize(hangUp)))
            }
          }
      }
    }

  private def checkHeaders[F[_]](
      request: Request[F],
      method: String,
      params: Option[Json],
      config: Config,
      paramHeadersF: Option[(String, Option[Json]) => F[Map[String, String]]]
  )(using F: Concurrent[F]): F[Option[JsonRpcError]] =
    headerProblem(request, method, params) match
      case some @ Some(_) => F.pure(some)
      case None           => paramHeaderProblem(request, method, params, config, paramHeadersF)

  /** The header checks of "Server Validation", in the order the spec lists them. */
  private def headerProblem[F[_]](
      request: Request[F],
      method: String,
      params: Option[Json]
  ): Option[JsonRpcError] =
    val bodyVersion  = params.flatMap(_.hcursor.downField("_meta").get[String](ReservedMeta.ProtocolVersion).toOption)
    val expectedName = McpHeaders.nameParam(method).flatMap(field => params.flatMap(_.hcursor.get[String](field).toOption))

    (singleHeader(request, ProtocolVersionHeader), bodyVersion) match
      case (SingleHeader.Duplicate, _) => Some(mismatch("duplicate MCP-Protocol-Version header"))
      case (SingleHeader.Missing, _)   => Some(mismatch("the MCP-Protocol-Version header is required"))
      case (SingleHeader.Single(version), _) if version != supported =>
        Some(
          JsonRpcError(
            ErrorCode.UnsupportedProtocolVersion,
            "unsupported protocol version",
            Some(Json.obj("supported" -> Json.arr(Json.fromString(supported)), "requested" -> Json.fromString(version)))
          )
        )
      case (SingleHeader.Single(version), Some(body)) if body != version =>
        Some(mismatch(s"MCP-Protocol-Version header '$version' does not match the body's '$body'"))
      case (SingleHeader.Single(_), _) =>
        singleHeader(request, MethodHeader) match
          case SingleHeader.Duplicate => Some(mismatch("duplicate Mcp-Method header"))
          case SingleHeader.Missing   => Some(mismatch("the Mcp-Method header is required"))
          case SingleHeader.Single(value) if value != method =>
            Some(mismatch(s"Mcp-Method header '$value' does not match body method '$method'"))
          case SingleHeader.Single(_) =>
            (expectedName, singleHeader(request, NameHeader)) match
              case (_, SingleHeader.Duplicate)  => Some(mismatch("duplicate Mcp-Name header"))
              case (None, SingleHeader.Missing) => None
              case (None, SingleHeader.Single(_)) =>
                Some(mismatch(s"unexpected Mcp-Name header for method '$method'"))
              case (Some(_), SingleHeader.Missing) =>
                Some(mismatch("the Mcp-Name header is required"))
              case (Some(expected), SingleHeader.Single(raw)) =>
                McpHeaders.decode(raw) match
                  case None => Some(mismatch("the Mcp-Name header is not valid base64"))
                  case Some(value) if value != expected =>
                    Some(mismatch(s"Mcp-Name header value '$value' does not match body value '$expected'"))
                  case Some(_) => None

  private def paramHeaderProblem[F[_]](
      request: Request[F],
      method: String,
      params: Option[Json],
      config: Config,
      paramHeadersF: Option[(String, Option[Json]) => F[Map[String, String]]]
  )(using F: Concurrent[F]): F[Option[JsonRpcError]] =
    val staticDeclared = config.paramHeaders(method, params)
    val declaredF = paramHeadersF match
      case None => F.pure(staticDeclared)
      case Some(lookup) =>
        lookup(method, params).map(dynamic => if dynamic.isEmpty then staticDeclared else staticDeclared ++ dynamic)
    declaredF.map(validateParamHeaders(request, params, _))

  private def validateParamHeaders[F[_]](
      request: Request[F],
      params: Option[Json],
      declared: Map[String, String]
  ): Option[JsonRpcError] =
    if declared.isEmpty then None
    else
      val args = params.flatMap(_.hcursor.downField("arguments").as[JsonObject].toOption)
      declared.iterator
        .map { (prop, suffix) =>
          val headerName = McpHeaders.paramHeader(suffix)
          val expected   = args.flatMap(_(prop)).flatMap(McpHeaders.formatParamValue)
          (expected, singleHeader(request, headerName)) match
            case (_, SingleHeader.Duplicate) =>
              Some(mismatch(s"duplicate $headerName header"))
            case (None, SingleHeader.Missing) =>
              None
            case (None, SingleHeader.Single(_)) =>
              Some(mismatch(s"unexpected $headerName header for absent argument '$prop'"))
            case (Some(_), SingleHeader.Missing) =>
              Some(mismatch(s"the $headerName header is required"))
            case (Some(exp), SingleHeader.Single(raw)) =>
              McpHeaders.decode(raw) match
                case None =>
                  Some(mismatch(s"the $headerName header is not valid base64"))
                case Some(value) if value != exp =>
                  Some(mismatch(s"$headerName header value '$value' does not match body value '$exp'"))
                case Some(_) =>
                  None
        }
        .collectFirst { case Some(error) => error }

  private def mismatch(message: String): JsonRpcError =
    JsonRpcError(ErrorCode.HeaderMismatch, message.asInstanceOf[NonEmptyString])

  /** Errors the spec gives an HTTP status of their own; everything else is a 200. */
  private def statusOf(reply: JsonRpcMessage): Status = reply match
    case JsonRpcMessage.Failure(_, error) =>
      error.code match
        case ErrorCode.MethodNotFound => Status.NotFound
        case ErrorCode.UnsupportedProtocolVersion | ErrorCode.HeaderMismatch | ErrorCode.MissingRequiredClientCapability =>
          Status.BadRequest
        case _ => Status.Ok
    case _ => Status.Ok

  private def failure[F[_]](status: Status, id: Option[RequestId], code: ErrorCode, message: String): Response[F] =
    failure(status, id, JsonRpcError(code, message.asInstanceOf[NonEmptyString]))

  private def failure[F[_]](status: Status, id: Option[RequestId], error: JsonRpcError): Response[F] =
    json(status, Wire.encode(JsonRpcMessage.Failure(id, error)))

  private def json[F[_]](status: Status, body: String): Response[F] =
    Response[F](status)
      .withEntity(body)
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders(protocolVersionHeader)
