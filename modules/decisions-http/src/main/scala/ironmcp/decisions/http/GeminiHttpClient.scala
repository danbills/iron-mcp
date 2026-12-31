package ironmcp
package decisions
package http

import cats.effect.{Async, Concurrent, Resource}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.io.net.Network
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

/** HTTP [[DecisionClient]] for the Google Gemini Decisions API (`POST /v1beta/decisions`) over http4s.
  *
  * Enforces:
  *   - Pre-HTTP Iron validation via [[GeminiCodec.validateRequest]] (zero HTTP calls on invalid requests)
  *   - `x-goog-api-key` authentication from [[GeminiApiKey]] with automatic secret redaction in all error messages
  *   - Bounded response reads (`<= config.maxResponseBytes`, default 4 MiB matching `McpHttp.DefaultMaxBodyBytes`)
  *   - Deterministic retry classification: `408`, `429`, `5xx` (honoring `Retry-After` clamped to `config.maxBackoff`),
  *     and retryable `IOException` / `TimeoutException` retry up to `config.maxRetries`; non-retryable `4xx`,
  *     pre-HTTP `InvalidRequest`, oversized responses, and malformed JSON fail immediately with zero retries
  *   - Plugs directly into `GuardedTools`, `ElicitationGate`, `RoutedTools`, `RoutedSkills`, `TaskSentinel`,
  *     `EventRouterPipe`, `SemanticCompaction`, and `DlqClassifier`
  */
final class GeminiHttpClient[F[_]] private (
    client: Client[F],
    val config: GeminiHttpClient.Config
)(using F: Async[F])
    extends DecisionClient[F]:

  import GeminiHttpClient.*

  private val apiKeyHeader: Header.Raw =
    Header.Raw(CIString("x-goog-api-key"), config.apiKey.reveal)

  def decide(request: DecisionRequest): F[Either[DecisionError, DecisionReply]] =
    val preflight = for
      wire <- GeminiCodec.validateRequest(request).leftMap(_.toDecisionError)
      uri <- endpointUri(config.baseUrl)
               .leftMap(err => DecisionError.InvalidQuery(List(s"Invalid Gemini base URL '${config.baseUrl.value}': $err")))
    yield (wire, uri)

    preflight match
      case Left(err) => F.pure(Left(err))
      case Right((wire, uri)) =>
        val payloadBytes = wire.toJson.noSpaces.getBytes(UTF_8)
        val httpReq = Request[F](Method.POST, uri)
          .withEntity(payloadBytes)
          .withContentType(`Content-Type`(MediaType.application.json))
          .putHeaders(
            Header.Raw(CIString("Accept"), "application/json"),
            apiKeyHeader
          )

        executeWithRetries(attempt = 0) {
          sendOnce(wire, httpReq)
        }

  /** Verifies that the configured Gemini Decisions endpoint URI is well-formed without consuming API quota. */
  def health: F[Either[DecisionError, DeciderHealth]] =
    F.pure(
      endpointUri(config.baseUrl)
        .leftMap(err => DecisionError.InvalidQuery(List(s"Invalid Gemini base URL '${config.baseUrl.value}': $err")))
        .as(DeciderHealth(status = "ok", model = Some(GeminiDecision2.DefaultModelId), vision = Some(true)))
    )

  private def sendOnce(
      wire: GeminiWireRequest,
      httpReq: Request[F]
  ): F[AttemptOutcome[DecisionReply]] =
    client
      .run(httpReq)
      .use { response =>
        val code = response.status.code
        if response.status.isSuccess then
          readBounded(response, config.maxResponseBytes).map {
            case Left(err) => AttemptOutcome.Done(Left(err))
            case Right(body) =>
              val safeBody = redactSecret(body, config.apiKey)
              AttemptOutcome.Done(
                GeminiCodec
                  .decodeResponseString(wire, safeBody)
                  .leftMap(err => DecisionError.InvalidResponse(redactSecret(err.message, config.apiKey)))
              )
          }
        else if isRetryableStatus(code) then
          val retryAfter = parseRetryAfter(response, config.maxBackoff)
          readTruncated(response, config.maxResponseBytes).map { body =>
            val safeBody = redactSecret(body, config.apiKey)
            AttemptOutcome.Retryable(DecisionError.Rejected(code, safeBody), retryAfter)
          }
        else
          readTruncated(response, config.maxResponseBytes).map { body =>
            val safeBody = redactSecret(body, config.apiKey)
            AttemptOutcome.Done(Left(DecisionError.Rejected(code, safeBody)))
          }
      }
      .timeout(config.timeout)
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
        val safeDetail = redactSecret(te.detail, config.apiKey)
        AttemptOutcome.Retryable(te.copy(detail = safeDetail), None)
      case te: DecisionError.TransportError =>
        val safeDetail = redactSecret(te.detail, config.apiKey)
        AttemptOutcome.Done(Left(te.copy(detail = safeDetail)))
      case _: IOException | _: TimeoutException =>
        val rawDetail  = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName)
        val safeDetail = redactSecret(rawDetail, config.apiKey)
        AttemptOutcome.Retryable(DecisionError.TransportError(safeDetail, retryable = true, cause = Some(err)), None)
      case NonFatal(_) =>
        val rawDetail  = Option(err.getMessage).filter(_.nonEmpty).getOrElse(err.getClass.getSimpleName)
        val safeDetail = redactSecret(rawDetail, config.apiKey)
        AttemptOutcome.Done(Left(DecisionError.TransportError(safeDetail, retryable = false, cause = Some(err))))
      case fatal =>
        throw fatal

object GeminiHttpClient:

  val DefaultBaseUrl: GeminiBaseUrl = GeminiBaseUrl.Default
  val DefaultMaxResponseBytes: Int  = 4 * 1024 * 1024

  final case class Config(
      apiKey: GeminiApiKey,
      baseUrl: GeminiBaseUrl = DefaultBaseUrl,
      maxResponseBytes: Int = DefaultMaxResponseBytes,
      maxRetries: Int = 3,
      baseBackoff: FiniteDuration = 200.millis,
      maxBackoff: FiniteDuration = 5.seconds,
      timeout: FiniteDuration = 2.minutes
  ):
    require(maxResponseBytes > 0, s"maxResponseBytes must be positive, got $maxResponseBytes")
    require(maxRetries >= 0, s"maxRetries must be non-negative, got $maxRetries")
    require(baseBackoff >= Duration.Zero, s"baseBackoff must be non-negative, got $baseBackoff")
    require(maxBackoff >= Duration.Zero, s"maxBackoff must be non-negative, got $maxBackoff")
    require(timeout > Duration.Zero, s"timeout must be positive, got $timeout")

    override def toString: String =
      s"Config(apiKey=<redacted>, baseUrl=${baseUrl.value}, maxResponseBytes=$maxResponseBytes, " +
        s"maxRetries=$maxRetries, baseBackoff=$baseBackoff, maxBackoff=$maxBackoff, timeout=$timeout)"

  /** Wraps an existing http4s [[Client]] as a [[GeminiHttpClient]]. */
  def apply[F[_]: Async](client: Client[F], config: Config): GeminiHttpClient[F] =
    new GeminiHttpClient[F](client, config)

  /** Effectful constructor matching [[SystemOneHttpClient.make]]. */
  def make[F[_]: Async](client: Client[F], config: Config): F[GeminiHttpClient[F]] =
    Async[F].pure(apply(client, config))

  /** Resource wrapper around [[apply]]. */
  def resource[F[_]: Async](client: Client[F], config: Config): Resource[F, GeminiHttpClient[F]] =
    Resource.pure(apply(client, config))

  /** Builds a managed Ember HTTP client and wraps it as a [[GeminiHttpClient]]. */
  def ember[F[_]: {Async, Network}](
      config: Config,
      logger: Option[Logger[F]] = None
  ): Resource[F, GeminiHttpClient[F]] =
    EmberClientBuilder
      .default[F]
      .withLogger(logger.getOrElse(NoOpLogger[F]))
      .withTimeout(config.timeout)
      .build
      .map(client => apply(client, config))

  private enum AttemptOutcome[+A]:
    case Done(result: Either[DecisionError, A])
    case Retryable(error: DecisionError, retryAfter: Option[FiniteDuration])

  /** Normalizes a Gemini base URL to its `POST .../v1beta/decisions` endpoint URI. */
  def endpointUri(baseUrl: GeminiBaseUrl): Either[String, Uri] =
    val cleaned = baseUrl.value.trim.replaceAll("/+$", "")
    val target =
      if cleaned.endsWith("/decisions") then cleaned
      else if cleaned.endsWith("/v1beta") then s"$cleaned/decisions"
      else s"$cleaned/v1beta/decisions"
    Uri.fromString(target).leftMap(_.message)

  /** Redacts every occurrence of `key` in `text`. */
  def redactSecret(text: String, key: GeminiApiKey): String =
    key.redact(text)

  /** True for HTTP status codes eligible for retry: `408`, `429`, and `5xx`. */
  def isRetryableStatus(code: Int): Boolean =
    code == 408 || code == 429 || (code >= 500 && code <= 599)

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

  /** Parses numeric `Retry-After` seconds header (integer or fractional), clamped to `[0, maxBackoff]`. */
  def parseRetryAfter[F[_]](response: Response[F], maxBackoff: FiniteDuration): Option[FiniteDuration] =
    response.headers
      .get(CIString("Retry-After"))
      .flatMap(nel => parseRetryAfterSeconds(nel.head.value, maxBackoff))

  def parseRetryAfterSeconds(raw: String, maxBackoff: FiniteDuration): Option[FiniteDuration] =
    raw.trim.toDoubleOption.filter(s => s.isFinite && s >= 0.0).map { secs =>
      val maxNanos   = math.max(0L, maxBackoff.toNanos)
      val maxSeconds = maxNanos.toDouble / 1e9
      if secs >= maxSeconds then FiniteDuration(maxNanos, NANOSECONDS)
      else FiniteDuration(math.min(maxNanos, math.round(secs * 1e9)), NANOSECONDS)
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
