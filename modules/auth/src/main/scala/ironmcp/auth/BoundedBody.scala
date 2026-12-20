package ironmcp
package auth

import cats.effect.Concurrent
import cats.syntax.all.*
import io.circe.Decoder
import io.circe.parser.decode
import org.http4s.client.{Client, UnexpectedStatus}
import org.http4s.headers.Accept
import org.http4s.{Headers, MediaType, Method, Request, Response, Uri}

import java.nio.charset.StandardCharsets.UTF_8

/** Reads an authorization server's JSON without trusting its size: metadata,
  * keys and tokens are a few kilobytes, so a longer body is an error.
  */
private[auth] object BoundedBody:

  val MaxBytes: Int = 1024 * 1024

  final case class TooLarge(maxBytes: Int) extends Exception(s"the response is longer than $maxBytes bytes")

  def json[F[_], A: Decoder](response: Response[F], maxBytes: Int = MaxBytes)(using F: Concurrent[F]): F[A] =
    if response.contentLength.exists(_ > maxBytes.toLong) then F.raiseError(TooLarge(maxBytes))
    else
      response.body.take(maxBytes.toLong + 1).compile.to(Array).flatMap { bytes =>
        if bytes.length > maxBytes then F.raiseError(TooLarge(maxBytes))
        else F.fromEither(decode[A](new String(bytes, UTF_8)))
      }

  /** An error body, cut at `maxBytes`. */
  def truncated[F[_]: Concurrent](response: Response[F], maxBytes: Int = MaxBytes): F[String] =
    response.body.take(maxBytes.toLong).compile.to(Array).map(new String(_, UTF_8))

  /** `GET`s a JSON document; any status but success is an error. */
  def get[F[_], A: Decoder](http: Client[F], uri: Uri)(using F: Concurrent[F]): F[A] =
    val request = Request[F](Method.GET, uri, headers = Headers(Accept(MediaType.application.json)))
    http.run(request).use { response =>
      if response.status.isSuccess then json[F, A](response)
      else F.raiseError(UnexpectedStatus(response.status, request.method, request.uri))
    }
