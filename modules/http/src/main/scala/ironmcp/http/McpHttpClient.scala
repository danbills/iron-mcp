package ironmcp
package http

import cats.effect.{Async, Concurrent, Resource}
import cats.syntax.all.*
import fs2.{Pipe, Pull, RaiseThrowable, Stream}
import fs2.io.net.Network
import io.circe.Json
import ironmcp.client.{ClientTransport, McpClientError}
import ironmcp.protocol.{JsonRpcMessage, LatestProtocolVersion, ReservedMeta}
import ironmcp.transport.Wire
import org.http4s.*
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.{`Content-Type`, `WWW-Authenticate`}
import org.typelevel.ci.CIString
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

import scala.concurrent.duration.Duration

/** The client side of Streamable HTTP: one POST per message to the MCP
  * endpoint, with the headers the binding mirrors from the body.
  *
  * A request is answered by a JSON body or by an SSE stream scoped to it; in
  * the stream, notifications go to `onNotification` until the response with
  * the request's id arrives. A `400` or `404` carrying a JSON-RPC error (an
  * unsupported version, an unknown method, a header mismatch) is that error.
  * Any other answer that is not 2xx (including `401`, `403`, and `5xx`) is
  * [[McpClientError.Http]], with its `WWW-Authenticate` challenges, which is
  * what a client needs to re-authorize; [[challenges]] parses them.
  *
  * `headers` is evaluated for every request, so credentials can change between
  * calls (a step-up after `insufficient_scope`, a refreshed token).
  *
  * Replies are bounded the way the server bounds requests: a JSON reply body
  * over `maxBodyBytes`, or one event of an SSE stream over `maxEventBytes`
  * (the bytes between two blank lines), fails the call with
  * [[McpClientError.TooLarge]] without reading the rest. Both default to
  * [[McpHttp.DefaultMaxBodyBytes]] (4 MiB). The body of a rejected request is
  * read only up to `maxBodyBytes` and truncated there. The stream as a whole is
  * not bounded: it may carry any number of events that are each under the cap.
  */
object McpHttpClient:

  def transport[F[_]](
      client: Client[F],
      endpoint: Uri,
      headers: F[Headers],
      onNotification: JsonRpcMessage.Notification => F[Unit],
      paramHeaders: (String, Option[Json]) => Map[String, String] = (_, _) => Map.empty,
      maxBodyBytes: Int = McpHttp.DefaultMaxBodyBytes,
      maxEventBytes: Int = McpHttp.DefaultMaxBodyBytes
  )(using F: Concurrent[F]): ClientTransport[F] = new ClientTransport[F]:

    require(maxBodyBytes > 0, s"maxBodyBytes must be positive, got $maxBodyBytes")
    require(maxEventBytes > 0, s"maxEventBytes must be positive, got $maxEventBytes")

    private def charset(response: Response[F]): java.nio.charset.Charset =
      response.charset.getOrElse(Charset.`UTF-8`).nioCharset

    /** A success body, whole, or [[McpClientError.TooLarge]] once it passes
      * `maxBodyBytes`: a declared `Content-Length` over the cap fails before
      * any byte is read, and an undeclared one after `maxBodyBytes + 1`.
      */
    private def readBounded(response: Response[F], method: String): F[String] =
      val tooLarge = McpClientError.TooLarge(s"the response to $method", maxBodyBytes.toLong)
      if response.contentLength.exists(_ > maxBodyBytes.toLong) then F.raiseError(tooLarge)
      else
        response.body.take(maxBodyBytes.toLong + 1).compile.to(Array).flatMap { bytes =>
          if bytes.length > maxBodyBytes then F.raiseError(tooLarge)
          else F.pure(new String(bytes, charset(response)))
        }

    /** An error body, cut at `maxBodyBytes`: it only goes into the error. */
    private def readTruncated(response: Response[F]): F[String] =
      response.body.take(maxBodyBytes.toLong).compile.to(Array).map { bytes =>
        new String(bytes, charset(response))
      }

    private def post(message: JsonRpcMessage, method: String, params: Option[Json]): F[Request[F]] =
      headers.map { extra =>
        val version = params
          .flatMap(_.hcursor.downField("_meta").get[String](ReservedMeta.ProtocolVersion).toOption)
          .getOrElse(LatestProtocolVersion: String)
        val name = McpHeaders.nameParam(method).flatMap(field => params.flatMap(_.hcursor.get[String](field).toOption))
        val paramHdrs = McpHeaders
          .paramHeadersFor(params, paramHeaders(method, params))
          .map((k, v) => Header.Raw(k, v))
        Request[F](Method.POST, endpoint)
          .withEntity(Wire.encode(message))
          .withContentType(`Content-Type`(MediaType.application.json))
          .putHeaders(
            Header.Raw(CIString("Accept"), "application/json, text/event-stream"),
            Header.Raw(McpHeaders.ProtocolVersion, version),
            Header.Raw(McpHeaders.Method, method)
          )
          .putHeaders(name.map(n => Header.Raw(McpHeaders.Name, McpHeaders.encode(n))).toList)
          .putHeaders(paramHdrs)
          .putHeaders(extra.headers)
      }

    private def rejected(response: Response[F], body: String): McpClientError =
      McpClientError.Http(
        response.status.code,
        response.headers.get(CIString("WWW-Authenticate")).fold(Nil)(_.toList.map(_.value)),
        body
      )

    def request(message: JsonRpcMessage.Request): F[JsonRpcMessage] =
      post(message, message.method, message.params).flatMap { req =>
        client.run(req).use { response =>
          val isStream = response.contentType.exists(_.mediaType.satisfies(MediaType.`text/event-stream`))
          if response.status.isSuccess && isStream then
            response.body
              .through(McpHttpClient.limitEvents(maxEventBytes, message.method))
              .through(ServerSentEvent.decoder[F])
              .evalMapFilter { event =>
                event.data.flatMap(data => Wire.decode(data).toOption) match
                  case Some(n: JsonRpcMessage.Notification) => onNotification(n).as(None)
                  case Some(reply @ JsonRpcMessage.Success(id, _)) if id == message.id       => F.pure(Some(reply))
                  case Some(reply @ JsonRpcMessage.Failure(Some(id), _)) if id == message.id => F.pure(Some(reply))
                  case _                                                                       => F.pure(None)
              }
              .head
              .compile
              .last
              .flatMap(F.fromOption(_, McpClientError.Closed(s"the event stream ended without a response to ${message.method: String}")))
          else
            (if response.status.isSuccess then readBounded(response, message.method) else readTruncated(response)).flatMap { body =>
              if response.status.isSuccess then
                Wire.decode(body) match
                  case Right(reply @ JsonRpcMessage.Success(id, _)) if id == message.id =>
                    F.pure(reply)
                  case Right(reply @ JsonRpcMessage.Failure(Some(id), _)) if id == message.id =>
                    F.pure(reply)
                  case Right(JsonRpcMessage.Success(id, _)) =>
                    F.raiseError(McpClientError.Malformed(s"${message.method: String}: response id $id does not match request id ${message.id}"))
                  case Right(JsonRpcMessage.Failure(id, _)) =>
                    F.raiseError(McpClientError.Malformed(s"${message.method: String}: response id $id does not match request id ${message.id}"))
                  case _ =>
                    F.raiseError(McpClientError.Malformed(s"${message.method: String}: no JSON-RPC response in the body"))
              else if (response.status == Status.BadRequest || response.status == Status.NotFound) &&
                response.headers.get(CIString("WWW-Authenticate")).isEmpty
              then
                // A modern server answers a rejected request with a JSON-RPC error
                // body (400 -32020/-32021/-32022, 404 -32601): that is the answer.
                Wire.decode(body) match
                  case Right(reply @ JsonRpcMessage.Failure(Some(id), _)) if id == message.id =>
                    F.pure(reply)
                  case Right(reply @ JsonRpcMessage.Failure(None, _)) if response.status == Status.BadRequest =>
                    F.pure(reply)
                  case Right(JsonRpcMessage.Failure(Some(id), _)) =>
                    F.raiseError(McpClientError.Malformed(s"${message.method: String}: response id $id does not match request id ${message.id}"))
                  case _ =>
                    F.raiseError(rejected(response, body))
              else
                F.raiseError(rejected(response, body))
            }
        }
      }

    def notify(message: JsonRpcMessage.Notification): F[Unit] =
      post(message, message.method, message.params).flatMap { req =>
        client.run(req).use { response =>
          if response.status.isSuccess then F.unit
          else readTruncated(response).flatMap(body => F.raiseError(rejected(response, body)))
        }
      }

  def transport[F[_]: Concurrent](client: Client[F], endpoint: Uri): ClientTransport[F] =
    transport(client, endpoint, Concurrent[F].pure(Headers.empty), _ => Concurrent[F].unit)

  /** An ember client for `endpoint`, for callers that do not have an http4s
    * client already.
    *
    * @param endpoint           the MCP HTTP endpoint
    * @param headers            evaluated per request (e.g., refreshed credentials)
    * @param logger             Ember's own log; `None` discards it
    * @param paramHeaders       mapping from `(method, params)` to
    *                           `Map[argumentProperty, headerSuffix]` for
    *                           `Mcp-Param-*` headers
    * @param onNotification     handler for notifications arriving on SSE
    *                           response streams (such as `notifications/progress`
    *                           or `events/stream` push notifications); `None`
    *                           discards them
    * @param timeout            Ember's request header receive timeout; `None`
    *                           keeps Ember's default (`45.seconds`). Pass
    *                           `Some(Duration.Inf)` for requests that may wait
    *                           arbitrarily long before the first response byte.
    * @param idleConnectionTime Ember's per-socket read/write idle timeout; `None`
    *                           keeps Ember's default (`60.seconds`). For
    *                           long-lived SSE streams such as `events/stream`,
    *                           set this above `3 * heartbeatMs` or to
    *                           `Some(Duration.Inf)` so quiet streams are not
    *                           closed before the stream watchdog fires.
    * @param maxBodyBytes       cap on a JSON reply body (4 MiB by default)
    * @param maxEventBytes      cap on one SSE event of a reply stream (4 MiB
    *                           by default)
    */
  def ember[F[_]: {Async, Network}](
      endpoint: Uri,
      headers: Option[F[Headers]] = None,
      logger: Option[Logger[F]] = None,
      paramHeaders: (String, Option[Json]) => Map[String, String] = (_, _) => Map.empty,
      onNotification: Option[JsonRpcMessage.Notification => F[Unit]] = None,
      timeout: Option[Duration] = None,
      idleConnectionTime: Option[Duration] = None,
      maxBodyBytes: Int = McpHttp.DefaultMaxBodyBytes,
      maxEventBytes: Int = McpHttp.DefaultMaxBodyBytes
  ): Resource[F, ClientTransport[F]] =
    val base        = EmberClientBuilder.default[F].withLogger(logger.getOrElse(NoOpLogger[F]))
    val withTimeout = timeout.fold(base)(base.withTimeout)
    val builder     = idleConnectionTime.fold(withTimeout)(withTimeout.withIdleConnectionTime)
    builder.build.map(client =>
      transport(
        client,
        endpoint,
        headers.getOrElse(Async[F].pure(Headers.empty)),
        onNotification.getOrElse(_ => Async[F].unit),
        paramHeaders,
        maxBodyBytes,
        maxEventBytes
      )
    )

  /** Fails the stream with [[McpClientError.TooLarge]] once one SSE event
    * passes `maxEventBytes`. An event is the bytes between two blank lines
    * (`\n`, `\r\n` or `\r` ends a line); line terminators do not count, and
    * comment lines do, since the decoder buffers a line before it can tell.
    * Runs ahead of `ServerSentEvent.decoder`, which buffers an event whole.
    */
  private[http] def limitEvents[F[_]: RaiseThrowable](maxEventBytes: Int, method: String): Pipe[F, Byte, Byte] =
    def go(in: Stream[F, Byte], eventBytes: Long, lineBytes: Long, afterCr: Boolean): Pull[F, Byte, Unit] =
      in.pull.uncons.flatMap {
        case None => Pull.done
        case Some((chunk, rest)) =>
          var event = eventBytes
          var line  = lineBytes
          var cr    = afterCr
          var i     = 0
          while i < chunk.size && event <= maxEventBytes do
            val b = chunk(i)
            if b == '\r' || (b == '\n' && !cr) then
              if line == 0 then event = 0 // a blank line ends the event
              line = 0
              cr = b == '\r'
            else if b == '\n' then cr = false // the LF of a CRLF
            else
              cr = false
              line += 1
              event += 1
            i += 1
          if event > maxEventBytes then
            Pull.output(chunk.take(i)) >>
              Pull.raiseError[F](McpClientError.TooLarge(s"an event in the response stream to $method", maxEventBytes.toLong))
          else Pull.output(chunk) >> go(rest, event, line, cr)
      }
    in => go(in, 0L, 0L, false).stream

  /** The challenges of a rejected request (RFC 6750 for Bearer: `error`,
    * `scope`, `resource_metadata`, `error_description` are its params).
    */
  def challenges(error: McpClientError.Http): List[Challenge] =
    error.wwwAuthenticate.flatMap(value => `WWW-Authenticate`.parse(value).toOption.toList.flatMap(_.values.toList))
