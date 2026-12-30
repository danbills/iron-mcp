package ironmcp
package decisions
package http

import cats.effect.{Async, Concurrent, Resource, Temporal}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import fs2.{Pipe, Stream}
import fs2.io.net.Network
import io.circe.Json
import org.http4s.*
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.`Content-Type`
import org.typelevel.ci.CIString
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.TimeoutException
import scala.concurrent.duration.*
import scala.util.control.NonFatal

/** HTTP [[DecisionClient]] for the Strands Decider System-1 protocol
  * (`POST <baseUri>/v1/systemone` and `GET <baseUri>/health`) over http4s.
  *
  * Enforces:
  *   - Bounded response reads (`<= config.maxResponseBytes`) on both endpoints
  *   - Deterministic retry classification: `408`, `429` (honoring numeric `Retry-After`
  *     seconds clamped to `config.maxBackoff`), `5xx`, and retryable transport/IO
  *     exceptions retry up to `config.maxRetries`; other `4xx` and malformed JSON
  *     fail immediately with zero retries
  *   - RTX 4090 concurrency guard: a FIFO [[Semaphore]] of size `config.maxConcurrency`
  *     where payloads whose encoded UTF-8 body exceeds `config.largePayloadThresholdBytes`
  *     acquire ALL `maxConcurrency` permits (exclusive concurrency = 1), while smaller
  *     payloads acquire 1 permit (up to `maxConcurrency`)
  */
final class SystemOneHttpClient[F[_]] private (
    client: Client[F],
    val config: SystemOneHttpClient.Config,
    semaphore: Semaphore[F]
)(using F: Temporal[F])
    extends DecisionClient[F]:

  import SystemOneHttpClient.*

  private val systemOneUri: Uri = config.baseUri / "v1" / "systemone"
  private val healthUri: Uri    = config.baseUri / "health"

  private val authHeader: List[Header.Raw] =
    config.apiKey.map(k => Header.Raw(CIString("Authorization"), s"Bearer $k")).toList

  def decide(request: DecisionRequest): F[Either[DecisionError, DecisionReply]] =
    val effectiveReq = request.copy(reuseState = request.reuseState && config.defaultReuseState)
    val encodedBytes = SystemOneCodec.encodeRequest(effectiveReq).noSpaces.getBytes(UTF_8)
    val permits      = permitsForBodySize(encodedBytes.length, config)

    val httpReq = Request[F](Method.POST, systemOneUri)
      .withEntity(encodedBytes)
      .withContentType(`Content-Type`(MediaType.application.json))
      .putHeaders(Header.Raw(CIString("Accept"), "application/json"))
      .putHeaders(authHeader)

    executeWithRetries(attempt = 0) {
      withPermits(permits) {
        sendDecideOnce(effectiveReq, httpReq)
      }
    }

  def health: F[Either[DecisionError, DeciderHealth]] =
    val httpReq = Request[F](Method.GET, healthUri)
      .putHeaders(Header.Raw(CIString("Accept"), "application/json"))
      .putHeaders(authHeader)

    executeWithRetries(attempt = 0) {
      sendHealthOnce(httpReq)
    }

  private def withPermits[A](permits: Long)(fa: F[A]): F[A] =
    Resource.make(semaphore.acquireN(permits))(_ => semaphore.releaseN(permits)).use(_ => fa)

  private def sendDecideOnce(
      request: DecisionRequest,
      httpReq: Request[F]
  ): F[AttemptOutcome[DecisionReply]] =
    client
      .run(httpReq)
      .use { response =>
        val code = response.status.code
        if response.status.isSuccess then
          readBounded(response, config.maxResponseBytes).map {
            case Left(err)   => AttemptOutcome.Done(Left(err))
            case Right(body) => AttemptOutcome.Done(SystemOneCodec.decodeResponseString(request, body))
          }
        else if isRetryableStatus(code) then
          val retryAfter = if code == 429 then parseRetryAfter(response, config.maxBackoff) else None
          readTruncated(response, config.maxResponseBytes).map { body =>
            AttemptOutcome.Retryable(DecisionError.Rejected(code, body), retryAfter)
          }
        else
          readTruncated(response, config.maxResponseBytes).map { body =>
            AttemptOutcome.Done(Left(DecisionError.Rejected(code, body)))
          }
      }
      .handleError(classifyThrowable)

  private def sendHealthOnce(httpReq: Request[F]): F[AttemptOutcome[DeciderHealth]] =
    client
      .run(httpReq)
      .use { response =>
        val code = response.status.code
        if response.status.isSuccess then
          readBounded(response, config.maxResponseBytes).map {
            case Left(err)   => AttemptOutcome.Done(Left(err))
            case Right(body) => AttemptOutcome.Done(SystemOneCodec.decodeHealthString(body))
          }
        else if isRetryableStatus(code) then
          val retryAfter = if code == 429 then parseRetryAfter(response, config.maxBackoff) else None
          readTruncated(response, config.maxResponseBytes).map { body =>
            AttemptOutcome.Retryable(DecisionError.Rejected(code, body), retryAfter)
          }
        else
          readTruncated(response, config.maxResponseBytes).map { body =>
            AttemptOutcome.Done(Left(DecisionError.Rejected(code, body)))
          }
      }
      .handleError(classifyThrowable)

  private def executeWithRetries[A](attempt: Int)(runOnce: F[AttemptOutcome[A]]): F[Either[DecisionError, A]] =
    runOnce.flatMap {
      case AttemptOutcome.Done(res) =>
        F.pure(res)
      case AttemptOutcome.Retryable(err, retryAfter) =>
        if attempt >= config.maxRetries then F.pure(Left(err))
        else
          val delay = retryAfter.getOrElse(backoffForAttempt(attempt, config.baseBackoff, config.maxBackoff))
          F.sleep(delay) *> executeWithRetries(attempt + 1)(runOnce)
    }

  private def classifyThrowable[A](err: Throwable): AttemptOutcome[A] =
    err match
      case te: DecisionError.TransportError if te.retryable =>
        AttemptOutcome.Retryable(te, None)
      case te: DecisionError.TransportError =>
        AttemptOutcome.Done(Left(te))
      case _: IOException | _: TimeoutException =>
        val detail = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName)
        AttemptOutcome.Retryable(DecisionError.TransportError(detail, retryable = true, cause = Some(err)), None)
      case NonFatal(_) =>
        val detail = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName)
        AttemptOutcome.Done(Left(DecisionError.TransportError(detail, retryable = false, cause = Some(err))))
      case fatal =>
        throw fatal

object SystemOneHttpClient:

  final case class Config(
      baseUri: Uri,
      apiKey: Option[String] = None,
      maxResponseBytes: Int = 4 * 1024 * 1024,
      maxRetries: Int = 3,
      baseBackoff: FiniteDuration = 200.millis,
      maxBackoff: FiniteDuration = 5.seconds,
      largePayloadThresholdBytes: Int = 32 * 1024,
      maxConcurrency: Int = 2,
      defaultReuseState: Boolean = true
  ):
    require(maxResponseBytes > 0, s"maxResponseBytes must be positive, got $maxResponseBytes")
    require(maxRetries >= 0, s"maxRetries must be non-negative, got $maxRetries")
    require(baseBackoff >= Duration.Zero, s"baseBackoff must be non-negative, got $baseBackoff")
    require(maxBackoff >= Duration.Zero, s"maxBackoff must be non-negative, got $maxBackoff")
    require(largePayloadThresholdBytes > 0, s"largePayloadThresholdBytes must be positive, got $largePayloadThresholdBytes")
    require(maxConcurrency >= 1, s"maxConcurrency must be >= 1, got $maxConcurrency")

  /** Creates a [[SystemOneHttpClient]] over an existing http4s [[Client]], allocating its FIFO concurrency semaphore. */
  def make[F[_]: Temporal](client: Client[F], config: Config): F[SystemOneHttpClient[F]] =
    Semaphore[F](config.maxConcurrency.toLong).map(sem => new SystemOneHttpClient[F](client, config, sem))

  /** Resource wrapper around [[make]]. */
  def resource[F[_]: Temporal](client: Client[F], config: Config): Resource[F, SystemOneHttpClient[F]] =
    Resource.eval(make(client, config))

  /** Builds a managed Ember HTTP client and wraps it as a [[SystemOneHttpClient]]. */
  def ember[F[_]: {Async, Network}](
      config: Config,
      logger: Option[Logger[F]] = None,
      timeout: Option[Duration] = None
  ): Resource[F, SystemOneHttpClient[F]] =
    val base    = EmberClientBuilder.default[F].withLogger(logger.getOrElse(NoOpLogger[F]))
    val builder = timeout.fold(base)(base.withTimeout)
    builder.build.evalMap(client => make(client, config))

  private enum AttemptOutcome[+A]:
    case Done(result: Either[DecisionError, A])
    case Retryable(error: DecisionError, retryAfter: Option[FiniteDuration])

  /** True for HTTP status codes eligible for retry: `408`, `429`, and `5xx`. */
  def isRetryableStatus(code: Int): Boolean =
    code == 408 || code == 429 || (code >= 500 && code <= 599)

  /** Computes the RTX 4090 semaphore permit count for an encoded UTF-8 request body. */
  def permitsForBodySize(bodyBytes: Int, config: Config): Long =
    if bodyBytes > config.largePayloadThresholdBytes then config.maxConcurrency.toLong
    else 1L

  /** Computes bounded exponential backoff (`baseBackoff * 2^attempt`, capped at `maxBackoff`). */
  def backoffForAttempt(attempt: Int, baseBackoff: FiniteDuration, maxBackoff: FiniteDuration): FiniteDuration =
    val maxMs  = math.max(0L, maxBackoff.toMillis)
    val baseMs = math.min(maxMs, math.max(0L, baseBackoff.toMillis))
    if baseMs == 0L then Duration.Zero
    else
      val shift = math.min(30, math.max(0, attempt))
      val mult  = 1L << shift
      val expMs = if baseMs > maxMs / mult then maxMs else baseMs * mult
      math.min(maxMs, expMs).millis

  /** Parses numeric `Retry-After` seconds header, clamped to `[0, maxBackoff]`. */
  def parseRetryAfter[F[_]](response: Response[F], maxBackoff: FiniteDuration): Option[FiniteDuration] =
    response.headers
      .get(CIString("Retry-After"))
      .flatMap(nel => parseRetryAfterSeconds(nel.head.value, maxBackoff))

  def parseRetryAfterSeconds(raw: String, maxBackoff: FiniteDuration): Option[FiniteDuration] =
    raw.trim.toLongOption.filter(_ >= 0L).map { secs =>
      val maxMs = math.max(0L, maxBackoff.toMillis)
      if secs > maxMs / 1000L then maxMs.millis
      else math.min(maxMs, secs * 1000L).millis
    }

  private def charset[F[_]](response: Response[F]): java.nio.charset.Charset =
    response.charset.getOrElse(Charset.`UTF-8`).nioCharset

  private def readBounded[F[_]](response: Response[F], maxBytes: Int)(using F: Concurrent[F]): F[Either[DecisionError, String]] =
    val overflow = Left(DecisionError.InvalidResponse(s"Response body exceeds maxResponseBytes ($maxBytes)"))
    if response.contentLength.exists(_ > maxBytes.toLong) then F.pure(overflow)
    else
      response.body.take(maxBytes.toLong + 1L).compile.to(Array).map { bytes =>
        if bytes.length > maxBytes then overflow
        else Right(new String(bytes, charset(response)))
      }

  private def readTruncated[F[_]](response: Response[F], maxBytes: Int)(using F: Concurrent[F]): F[String] =
    response.body.take(maxBytes.toLong).compile.to(Array).map(bytes => new String(bytes, charset(response)))

/** Streaming helper running System-1 queries over `fs2.Stream` while honoring the client's concurrency guard. */
object DeciderPipe:

  /** Evaluates `query` over a stream of JSON states with bounded concurrency while preserving input order.
    *
    * When backed by [[SystemOneHttpClient]], every call passes through the client's FIFO
    * RTX 4090 semaphore guard so payloads exceeding `largePayloadThresholdBytes` run exclusively (`c = 1`).
    */
  def stream[F[_]: Concurrent, M: DecisionBrand, A](
      client: DecisionClient[F],
      query: ModelQuery[M, A],
      inputs: Stream[F, Json],
      maxConcurrency: Int = 2,
      modelId: Option[String] = None,
      reuseState: Boolean = true
  ): Stream[F, Either[DecisionError, A]] =
    require(maxConcurrency >= 1, s"maxConcurrency must be >= 1, got $maxConcurrency")
    val model = modelId.getOrElse(DecisionBrand[M].defaultModelId)
    inputs.parEvalMap(maxConcurrency) { state =>
      client.run[M, A](model, state, query, reuseState = reuseState)
    }

  /** Pipe variant mapping arbitrary elements `In` via `toState` and pairing each item with its decoded outcome. */
  def pipe[F[_]: Concurrent, M: DecisionBrand, In, Out](
      client: DecisionClient[F],
      toState: In => Json,
      query: ModelQuery[M, Out],
      maxConcurrency: Int = 2,
      modelId: Option[String] = None,
      reuseState: Boolean = true
  ): Pipe[F, In, (In, Either[DecisionError, Out])] =
    require(maxConcurrency >= 1, s"maxConcurrency must be >= 1, got $maxConcurrency")
    val model = modelId.getOrElse(DecisionBrand[M].defaultModelId)
    _.parEvalMap(maxConcurrency) { item =>
      client.run[M, Out](model, toState(item), query, reuseState = reuseState).map(res => (item, res))
    }
