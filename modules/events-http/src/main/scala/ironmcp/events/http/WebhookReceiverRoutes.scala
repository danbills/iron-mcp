package ironmcp
package events
package http

import cats.Applicative
import cats.data.{Kleisli, OptionT}
import cats.effect.{Clock, Concurrent, Ref, Sync}
import cats.syntax.all.*
import io.circe.{Json, parser}
import io.circe.syntax.*
import org.http4s.*
import org.http4s.headers.`Content-Type`
import org.typelevel.ci.CIString

import java.nio.charset.StandardCharsets.UTF_8

/** Lookup of signing secrets for an MCP webhook receiver. */
trait SecretLookup[F[_]]:

  /** Active signing secrets (current plus any rotation grace-period secrets) for a known `subscriptionId`.
    * Returning `Nil` indicates the subscription ID is not yet bound.
    */
  def secretsFor(subscriptionId: String): F[List[WebhookSecret]]

  /** Unbound secrets belonging to in-flight `events/subscribe` requests awaiting synchronous verification. */
  def pendingSecrets: F[List[WebhookSecret]]

object SecretLookup:

  /** Convenience in-memory [[SecretLookup]] backed by a `Ref` for webhook receivers and tests. */
  final class InMemory[F[_]] private[SecretLookup] (
      boundRef: Ref[F, Map[String, List[WebhookSecret]]],
      pendingRef: Ref[F, List[WebhookSecret]]
  )(using F: Applicative[F])
      extends SecretLookup[F]:

    def secretsFor(subscriptionId: String): F[List[WebhookSecret]] =
      boundRef.get.map(_.getOrElse(subscriptionId, Nil))

    def pendingSecrets: F[List[WebhookSecret]] =
      pendingRef.get

    /** Registers a pending secret before calling `events/subscribe`. */
    def addPending(secret: WebhookSecret): F[Unit] =
      pendingRef.update(list => if list.contains(secret) then list else secret :: list)

    /** Binds `secret` to `subscriptionId` (preserving prior secrets for dual-sign rotation) and removes it from pending. */
    def bind(subscriptionId: String, secret: WebhookSecret): F[Unit] =
      boundRef.update { m =>
        val existing = m.getOrElse(subscriptionId, Nil)
        val updated  = if existing.contains(secret) then existing else secret :: existing
        m.updated(subscriptionId, updated)
      } *> pendingRef.update(_.filterNot(_ == secret))

    /** Sets the exact active secret list for `subscriptionId` (e.g., `[newSecret, oldSecret]` during rotation). */
    def setSecrets(subscriptionId: String, secrets: List[WebhookSecret]): F[Unit] =
      boundRef.update(_.updated(subscriptionId, secrets))

    /** Removes all secrets for `subscriptionId` (e.g., on unsubscribe or termination). */
    def remove(subscriptionId: String): F[Unit] =
      boundRef.update(_ - subscriptionId)

  def inMemory[F[_]: Sync]: F[InMemory[F]] =
    (Ref.of[F, Map[String, List[WebhookSecret]]](Map.empty), Ref.of[F, List[WebhookSecret]](Nil))
      .mapN((b, p) => new InMemory(b, p))

/** Verified webhook payload delivered to a receiver handler (never `WebhookBody.Verification`). */
final case class ReceivedWebhook(
    subscriptionId: String,
    webhookId: WebhookId,
    timestampSec: Long,
    body: WebhookBody
)

/** http4s routes for MCP webhook receivers (`POST` receiver + `GET /.well-known/mcp-webhook-receiver.json`).
  *
  * Enforces SEP-3415 §3.5 receiver rules:
  *   - Rejects bodies larger than `maxBodyBytes` (default `256 KiB`) with `413 Payload Too Large`.
  *   - Verifies Standard Webhooks signatures strictly over raw HTTP body bytes (`300s` replay window,
  *     dual-secret support, optional Ed25519 `v1a` verification); invalid/expired signatures get `401`.
  *   - Handles `WebhookBody.Verification(challenge)` against pending unbound secrets (and bound secrets),
  *     echoing `{"challenge":"<nonce>"}` with `200 OK` without forwarding to the event handler.
  *   - Returns `503 Service Unavailable` (or configurable `425 Too Early`) when an `Event`, `Gap`,
  *     or `Terminated` delivery arrives for an unknown `X-MCP-Subscription-Id` (handling the
  *     subscribe/delivery race).
  */
object WebhookReceiverRoutes:

  private val WebhookIdHeader: CIString        = CIString(WebhookSigning.WebhookIdHeader)
  private val WebhookTimestampHeader: CIString = CIString(WebhookSigning.WebhookTimestampHeader)
  private val WebhookSignatureHeader: CIString = CIString(WebhookSigning.WebhookSignatureHeader)
  private val SubscriptionIdHeader: CIString   = CIString(EventsExtension.SubscriptionIdHeader)

  final case class Config[F[_]](
      path: String = "/webhooks/mcp",
      maxBodyBytes: Int = EventsExtension.MaxWebhookBodyBytes,
      toleranceSec: Long = EventsExtension.SignatureTimestampToleranceSeconds,
      unknownSubscriptionStatus: Status = Status.ServiceUnavailable,
      verifyAsymmetric: Option[(String, Array[Byte]) => Boolean] = None,
      onVerificationBound: Option[(String, WebhookSecret) => F[Unit]] = None
  )

  private enum SingleHeader:
    case Missing
    case Single(value: String)
    case Duplicate

  private def singleHeader[F[_]](request: Request[F], name: CIString): SingleHeader =
    request.headers.get(name).map(_.toList) match
      case None           => SingleHeader.Missing
      case Some(h :: Nil) => SingleHeader.Single(h.value)
      case Some(_)        => SingleHeader.Duplicate

  private final case class ParsedHeaders(
      webhookId: WebhookId,
      timestampSec: Long,
      signature: String,
      subscriptionId: String
  )

  private def parseHeaders[F[_]](request: Request[F]): Either[Status, ParsedHeaders] =
    val sigHeaders: Either[Status, (WebhookId, Long, String)] =
      (
        singleHeader(request, WebhookIdHeader),
        singleHeader(request, WebhookTimestampHeader),
        singleHeader(request, WebhookSignatureHeader)
      ) match
        case (SingleHeader.Single(rawId), SingleHeader.Single(rawTs), SingleHeader.Single(sig)) if sig.trim.nonEmpty =>
          (WebhookId.parse(rawId.trim), rawTs.trim.toLongOption) match
            case (Right(id), Some(ts)) => Right((id, ts, sig))
            case _                     => Left(Status.Unauthorized)
        case _ =>
          Left(Status.Unauthorized)

    sigHeaders.flatMap { (id, ts, sig) =>
      singleHeader(request, SubscriptionIdHeader) match
        case SingleHeader.Single(subId) if subId.trim.nonEmpty =>
          Right(ParsedHeaders(id, ts, sig, subId.trim))
        case _ =>
          Left(Status.BadRequest)
    }

  private def challengeResponse[F[_]](challenge: String): Response[F] =
    Response[F](Status.Ok)
      .withEntity(Json.obj("challenge" -> Json.fromString(challenge)).noSpaces)
      .withContentType(`Content-Type`(MediaType.application.json))

  private def matchPendingSecret(
      pending: List[WebhookSecret],
      headers: ParsedHeaders,
      rawBody: Array[Byte],
      nowSec: Long,
      toleranceSec: Long,
      verifyAsymmetric: Option[(String, Array[Byte]) => Boolean]
  ): Option[WebhookSecret] =
    pending.find { secret =>
      WebhookSigning
        .verify(
          secrets = List(secret),
          webhookId = headers.webhookId,
          timestampSec = headers.timestampSec,
          rawBody = rawBody,
          signatureHeader = headers.signature,
          nowSec = nowSec,
          toleranceSec = toleranceSec,
          verifyAsymmetric = verifyAsymmetric
        )
        .isRight
    }

  /** Builds webhook receiver routes that respond `200 OK` after `onDelivery` succeeds. */
  def routes[F[_]: {Concurrent, Clock}](
      secrets: SecretLookup[F],
      config: Config[F] = Config[F]()
  )(onDelivery: ReceivedWebhook => F[Unit]): HttpRoutes[F] =
    routesWithStatus(secrets, config)(delivery => onDelivery(delivery).as(Status.Ok))

  /** Builds webhook receiver routes allowing `onDelivery` to choose the HTTP response status. */
  def routesWithStatus[F[_]](
      secrets: SecretLookup[F],
      config: Config[F] = Config[F]()
  )(onDelivery: ReceivedWebhook => F[Status])(using
      F: Concurrent[F],
      clock: Clock[F]
  ): HttpRoutes[F] =
    Kleisli { (request: Request[F]) =>
      if request.uri.path.renderString != config.path then OptionT.none
      else
        OptionT.liftF {
          request.method match
            case Method.POST => handlePost(request, secrets, config, onDelivery)
            case _ =>
              F.pure(Response[F](Status.MethodNotAllowed).putHeaders(Header.Raw(CIString("Allow"), "POST")))
        }
    }

  private def handlePost[F[_]](
      request: Request[F],
      secrets: SecretLookup[F],
      config: Config[F],
      onDelivery: ReceivedWebhook => F[Status]
  )(using F: Concurrent[F], clock: Clock[F]): F[Response[F]] =
    request.body.take(config.maxBodyBytes.toLong + 1).compile.to(Array).flatMap { rawBody =>
      if rawBody.length > config.maxBodyBytes then F.pure(Response[F](Status.PayloadTooLarge))
      else
        parseHeaders(request) match
          case Left(status) => F.pure(Response[F](status))
          case Right(headers) =>
            clock.realTime.map(_.toSeconds).flatMap { nowSec =>
              val drift = (BigInt(nowSec) - BigInt(headers.timestampSec)).abs
              if drift > BigInt(config.toleranceSec) then F.pure(Response[F](Status.Unauthorized))
              else
                secrets.secretsFor(headers.subscriptionId).flatMap { boundSecrets =>
                  if boundSecrets.nonEmpty then
                    handleBound(headers, rawBody, boundSecrets, nowSec, secrets, config, onDelivery)
                  else
                    handleUnbound(headers, rawBody, nowSec, secrets, config)
                }
            }
    }

  private def handleBound[F[_]](
      headers: ParsedHeaders,
      rawBody: Array[Byte],
      boundSecrets: List[WebhookSecret],
      nowSec: Long,
      secrets: SecretLookup[F],
      config: Config[F],
      onDelivery: ReceivedWebhook => F[Status]
  )(using F: Concurrent[F]): F[Response[F]] =
    val verified = WebhookSigning.verify(
      secrets = boundSecrets,
      webhookId = headers.webhookId,
      timestampSec = headers.timestampSec,
      rawBody = rawBody,
      signatureHeader = headers.signature,
      nowSec = nowSec,
      toleranceSec = config.toleranceSec,
      verifyAsymmetric = config.verifyAsymmetric
    )
    verified match
      case Right(()) =>
        parser.decode[WebhookBody](new String(rawBody, UTF_8)) match
          case Right(WebhookBody.Verification(challenge)) =>
            F.pure(challengeResponse(challenge))
          case Right(body) =>
            onDelivery(ReceivedWebhook(headers.subscriptionId, headers.webhookId, headers.timestampSec, body))
              .map(status => Response[F](status))
          case Left(_) =>
            F.pure(Response[F](Status.BadRequest))
      case Left(_) =>
        // Allow re-verification signed with a pending rotated secret for an already-known subscription ID.
        secrets.pendingSecrets.flatMap { pending =>
          matchPendingSecret(pending, headers, rawBody, nowSec, config.toleranceSec, config.verifyAsymmetric) match
            case Some(matched) =>
              parser.decode[WebhookBody](new String(rawBody, UTF_8)) match
                case Right(WebhookBody.Verification(challenge)) =>
                  config.onVerificationBound.fold(F.unit)(_(headers.subscriptionId, matched)) *>
                    F.pure(challengeResponse(challenge))
                case _ =>
                  F.pure(Response[F](Status.Unauthorized))
            case None =>
              F.pure(Response[F](Status.Unauthorized))
        }

  private def handleUnbound[F[_]](
      headers: ParsedHeaders,
      rawBody: Array[Byte],
      nowSec: Long,
      secrets: SecretLookup[F],
      config: Config[F]
  )(using F: Concurrent[F]): F[Response[F]] =
    // Verify against pending secrets BEFORE decoding JSON so unauthenticated requests to unknown
    // subscription IDs never trigger JSON parsing or expose a 400-vs-503 oracle.
    secrets.pendingSecrets.flatMap { pending =>
      matchPendingSecret(pending, headers, rawBody, nowSec, config.toleranceSec, config.verifyAsymmetric) match
        case Some(matched) =>
          parser.decode[WebhookBody](new String(rawBody, UTF_8)) match
            case Right(WebhookBody.Verification(challenge)) =>
              config.onVerificationBound.fold(F.unit)(_(headers.subscriptionId, matched)) *>
                F.pure(challengeResponse(challenge))
            case Right(_) =>
              F.pure(Response[F](config.unknownSubscriptionStatus))
            case Left(_) =>
              F.pure(Response[F](Status.BadRequest))
        case None =>
          // Subscribe/delivery race: return retryable status (default 503, configurable 425).
          F.pure(Response[F](config.unknownSubscriptionStatus))
    }

  /** Serves `GET /.well-known/mcp-webhook-receiver.json` with `{"receivers": [...]}`. */
  def wellKnownRoutes[F[_]](receivers: List[String])(using F: Applicative[F]): HttpRoutes[F] =
    val body = WellKnownWebhookReceiver(receivers).asJson.noSpaces
    Kleisli { (request: Request[F]) =>
      if request.uri.path.renderString != EventsExtension.WellKnownReceiverPath then OptionT.none
      else
        OptionT.liftF {
          request.method match
            case Method.GET =>
              F.pure(
                Response[F](Status.Ok)
                  .withEntity(body)
                  .withContentType(`Content-Type`(MediaType.application.json))
              )
            case _ =>
              F.pure(Response[F](Status.MethodNotAllowed).putHeaders(Header.Raw(CIString("Allow"), "GET")))
        }
    }
