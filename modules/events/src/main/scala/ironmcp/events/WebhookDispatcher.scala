package ironmcp
package events

import cats.Applicative
import cats.effect.{Deferred, Fiber, Ref, Resource, Temporal}
import cats.effect.std.{Random, SecureRandom, Supervisor}
import cats.effect.syntax.all.*
import cats.syntax.all.*
import io.circe.JsonObject
import io.circe.parser.decode
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import scala.concurrent.duration.*

/** Cross-platform webhook subscription manager and outbound delivery engine for
  * MCP `io.modelcontextprotocol/events` (SEP-3415).
  *
  * Handles:
  *   - 5-step anti-flooding endpoint verification before subscription activation
  *   - Canonical subscription key upsert, 3-state TTL negotiation, per-principal quotas, and secret rotation dual-signing
  *   - Independent per-event bounded exponential-backoff delivery over [[WebhookTransport]]
  *   - Safe-to-persist watermark cursor tracking under concurrent out-of-order acknowledgements
  *   - Rolling failure-window suspension and reactivation on refresh
  *   - Control envelopes (`verification`, `gap`, `terminated`) and background expiry sweeping
  */
final class WebhookDispatcher[F[_]] private (
    val store: WebhookStore[F],
    val transport: WebhookTransport[F],
    val config: WebhookDispatcher.Config[F],
    random: Random[F],
    runtimesRef: Ref[F, Map[String, WebhookDispatcher.SubRuntime[F]]]
)(using F: Temporal[F]):

  import WebhookDispatcher.*

  /** Verifies a callback endpoint for `(principal, url)` before activating a subscription.
    *
    * Checks in order:
    *   1. Cached per-`(principal, url)` verification in [[WebhookStore]] (never shared across principals)
    *   2. `config.allowlist(url)`
    *   3. `config.outOfBandVerified(principal, url)`
    *   4. `https://<origin>/.well-known/mcp-webhook-receiver.json` covering the callback path
    *   5. Synchronous signed `WebhookBody.Verification(challenge)` POST and constant-time challenge echo check
    */
  def verifyEndpoint(
      principal: String,
      url: WebhookUrl,
      subscriptionId: NonEmptyString,
      secret: WebhookSecret
  ): F[Either[JsonRpcError, Unit]] =
    store.isEndpointVerified(principal, url).flatMap {
      case true => F.pure(Right(()))
      case false =>
        if config.allowlist(url) then
          store.markEndpointVerified(principal, url, config.verificationCacheTtlMs).as(Right(()))
        else
          config.outOfBandVerified(principal, url).flatMap {
            case true =>
              store.markEndpointVerified(principal, url, config.verificationCacheTtlMs).as(Right(()))
            case false =>
              checkWellKnown(url).flatMap {
                case true =>
                  store.markEndpointVerified(principal, url, config.verificationCacheTtlMs).as(Right(()))
                case false =>
                  runChallengeHandshake(principal, url, subscriptionId, secret)
              }
          }
    }

  /** Creates or refreshes a webhook subscription for an authenticated `principal`. */
  def subscribe(
      principal: String,
      event: McpEvent[F],
      arguments: Option[JsonObject],
      delivery: WebhookDelivery,
      cursor: Option[String],
      maxAgeMs: Option[NonNegativeLong],
      ttl: TtlSpec
  ): F[Either[JsonRpcError, SubscribeEventsResult]] =
    event.webhookSource match
      case None =>
        F.pure(Left(EventsError.unsupported("deliveryMode", Some(EventDeliveryMode.Webhook.asJson), "event does not support webhook delivery")))
      case Some(sourceFn) =>
        val key   = SubscriptionKey(principal, delivery.url, event.name, arguments)
        val idStr = key.id: String
        store.get(key).flatMap { existingOpt =>
          checkQuota(principal, existingOpt.isDefined).flatMap {
            case Left(err) => F.pure(Left(err))
            case Right(_) =>
              verifyEndpoint(principal, delivery.url, key.id, delivery.secret).flatMap {
                case Left(err) => F.pure(Left(err))
                case Right(_) =>
                  for
                    nowMs      <- currentTimeMs
                    refreshMs   = negotiateRefreshBefore(nowMs, ttl)
                    liveOpt    <- runtimesRef.get.map(_.get(idStr).filter(_.fiber.isDefined))
                    result     <- liveOpt match
                                    case Some(runtime) if existingOpt.isDefined =>
                                      // Live refresh: rotate secret, update TTL, reactivate if suspended, keep live watermark.
                                      for
                                        outcome <- store.upsert(
                                                     key = key,
                                                     secret = delivery.secret,
                                                     refreshBeforeMs = refreshMs,
                                                     cursor = cursor,
                                                     schemaEpoch = event.schemaEpoch,
                                                     rotationGraceMs = config.dualSignGraceMs,
                                                     replaceCursor = false
                                                   )
                                        _ <- reactivateRuntime(runtime)
                                      yield Right(
                                        outcome.subscription.toSubscribeResult(
                                          truncated = false,
                                          statusOnRefresh = outcome.previousStatus
                                        )
                                      )

                                    case _ =>
                                      // New subscription or lapsed/restarted subscription with no live fiber.
                                      val startCursor = cursor.orElse(existingOpt.flatMap(_.cursor))
                                      for
                                        start <- sourceFn(Some(principal), key.arguments, startCursor, maxAgeMs)
                                        outcome <- store.upsert(
                                                     key = key,
                                                     secret = delivery.secret,
                                                     refreshBeforeMs = refreshMs,
                                                     cursor = start.cursor,
                                                     schemaEpoch = event.schemaEpoch,
                                                     rotationGraceMs = config.dualSignGraceMs,
                                                     replaceCursor = true
                                                   )
                                        _ <- attachLiveStream(idStr, start.cursor, start.stream)
                                      yield Right(
                                        outcome.subscription.toSubscribeResult(
                                          truncated = start.truncated,
                                          statusOnRefresh = outcome.previousStatus
                                        )
                                      )
                  yield result
              }
          }
        }

  /** Removes a webhook subscription matching `(principal, url, name, arguments)` and stops delivery. */
  def unsubscribe(
      principal: String,
      name: NonEmptyString,
      arguments: Option[JsonObject],
      url: String
  ): F[Either[JsonRpcError, UnsubscribeEventsResult]] =
    val key   = SubscriptionKey(principal, url, name, arguments)
    val idStr = key.id: String
    stopRuntime(idStr) *> store.remove(key).map {
      case Some(_) => Right(UnsubscribeEventsResult())
      case None    => Left(EventsError.notFound(Some(NotFoundKind.Subscription), "subscription not found"))
    }

  /** Delivers a single event occurrence to `subscriptionId`, respecting safe watermark ordering,
    * bounded exponential-backoff retries, `410`/`413` non-retryable rules, and suspension.
    */
  def deliverEvent(subscriptionId: String, occurrence: EventOccurrence): F[DeliveryOutcome] =
    store.getById(subscriptionId).flatMap {
      case None => F.pure(DeliveryOutcome.SubscriptionNotFound)
      case Some(sub) =>
        ensureRuntime(subscriptionId, sub.cursor).flatMap { runtime =>
          registerInFlight(runtime, occurrence.cursor).flatMap { seq =>
            deliverRegisteredEvent(subscriptionId, runtime, seq, occurrence)
          }
        }
    }

  /** Delivers a `WebhookBody.Gap(cursor)` control envelope and updates the subscription watermark. */
  def deliverGap(subscriptionId: String, cursor: Option[String]): F[DeliveryOutcome] =
    store.getById(subscriptionId).flatMap {
      case None => F.pure(DeliveryOutcome.SubscriptionNotFound)
      case Some(sub) =>
        ensureRuntime(subscriptionId, sub.cursor).flatMap { runtime =>
          deliverGapInternal(subscriptionId, runtime, cursor)
        }
    }

  /** Delivers a `WebhookBody.Terminated(error)` control envelope, stops any live fiber,
    * and removes the subscription from [[WebhookStore]].
    */
  def terminate(subscriptionId: String, error: JsonRpcError): F[DeliveryOutcome] =
    terminateInternal(subscriptionId, error, stopLiveFiber = true)

  /** Purges expired subscriptions from [[WebhookStore]] and cancels their live delivery fibers. */
  def sweepExpired: F[List[String]] =
    for
      expired <- store.purgeExpired
      _       <- expired.traverse_(stopRuntime)
    yield expired

  /** Currently tracked subscription IDs with active runtime state. */
  def activeSubscriptionIds: F[Set[String]] =
    runtimesRef.get.map(_.keySet)

  /** Reattaches live delivery fibers for persisted active subscriptions after a restart.
    *
    * Subscriptions whose event type was removed terminate with `NotFound(Event)`;
    * subscriptions whose `schemaEpoch` changed terminate with `Unsupported(schema_changed)`.
    */
  def recover(provider: EventProvider[F]): F[Unit] =
    store.listActive.flatMap { subs =>
      subs.traverse_ { sub =>
        val idStr = sub.id: String
        provider.find(sub.key.name).flatMap {
          case None =>
            terminate(idStr, EventsError.notFound(Some(NotFoundKind.Event), "event type was removed")).void
          case Some(event) if sub.schemaEpoch.nonEmpty && sub.schemaEpoch != event.schemaEpoch =>
            terminate(idStr, EventsError.schemaChanged("payloadSchema")).void
          case Some(event) =>
            event.webhookSource match
              case None =>
                terminate(idStr, EventsError.unsupported("deliveryMode", Some(EventDeliveryMode.Webhook.asJson))).void
              case Some(sourceFn) =>
                sourceFn(Some(sub.key.principal), sub.key.arguments, sub.cursor, None).flatMap { start =>
                  attachLiveStream(idStr, start.cursor.orElse(sub.cursor), start.stream)
                }
        }
      }
    }

  private def currentTimeMs: F[Long] =
    F.realTime.map(_.toMillis)

  private def checkQuota(principal: String, isRefresh: Boolean): F[Either[JsonRpcError, Unit]] =
    if isRefresh then F.pure(Right(()))
    else
      config.maxSubscriptionsPerPrincipal match
        case None => F.pure(Right(()))
        case Some(limit) =>
          store.listForPrincipal(principal).map { current =>
            if current.size >= limit then
              Left(EventsError.resourceExhausted("subscriptions", Some(limit), "maximum webhook subscriptions reached for principal"))
            else Right(())
          }

  private[events] def negotiateRefreshBefore(nowMs: Long, ttl: TtlSpec): Option[Long] =
    WebhookDispatcher.negotiateRefreshBefore(
      nowMs = nowMs,
      ttl = ttl,
      defaultTtlMs = config.defaultTtlMs,
      minTtlMs = config.minTtlMs,
      maxTtlMs = config.maxTtlMs,
      allowNoExpiry = config.allowNoExpiry
    )

  private def checkWellKnown(url: WebhookUrl): F[Boolean] =
    parseOriginAndPath(url) match
      case Left(_) => F.pure(false)
      case Right((origin, path)) =>
        transport.getWellKnown(origin).map {
          case Right(resp) if resp.isSuccess =>
            decode[WellKnownWebhookReceiver](String(resp.body, UTF_8)).toOption.exists(_.allowsPath(path))
          case _ => false
        }

  private def runChallengeHandshake(
      principal: String,
      url: WebhookUrl,
      subscriptionId: NonEmptyString,
      secret: WebhookSecret
  ): F[Either[JsonRpcError, Unit]] =
    for
      challenge <- generateChallenge(random)
      webhookId <- generateWebhookId(random, Some("verification"))
      nowMs     <- currentTimeMs
      tsSec      = nowMs / 1000L
      rawBody    = (WebhookBody.Verification(challenge): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      extraSigs <- computeAsymmetricSignature(webhookId, tsSec, rawBody)
      sig        = WebhookSigning.signAll(List(secret), webhookId, tsSec, rawBody, extraSigs)
      headers    = webhookHeaders(webhookId, tsSec, sig, subscriptionId)
      response  <- transport.post(url, headers, rawBody)
      result    <- response match
                     case Left(cat) =>
                       F.pure(Left(EventsError.callbackEndpointError(cat, sanitizedErrorMessage(cat))))
                     case Right(resp) if resp.isSuccess =>
                       val matched =
                         io.circe.parser
                           .parse(String(resp.body, UTF_8))
                           .toOption
                           .flatMap(_.hcursor.get[String]("challenge").toOption)
                           .exists(echoed => WebhookSigning.constantTimeEquals(echoed, challenge: String))
                       if matched then
                         store.markEndpointVerified(principal, url, config.verificationCacheTtlMs).as(Right(()))
                       else
                         F.pure(
                           Left(
                             EventsError.callbackEndpointError(
                               WebhookErrorCategory.ChallengeFailed,
                               sanitizedErrorMessage(WebhookErrorCategory.ChallengeFailed)
                             )
                           )
                         )
                     case Right(resp) =>
                       val cat = classifyVerificationStatus(resp.status)
                       F.pure(Left(EventsError.callbackEndpointError(cat, sanitizedErrorMessage(cat))))
    yield result

  private def computeAsymmetricSignature(
      webhookId: WebhookId,
      timestampSec: Long,
      rawBody: Array[Byte]
  ): F[List[String]] =
    config.asymmetricSigner match
      case None         => F.pure(Nil)
      case Some(signer) => signer(webhookId: String, timestampSec, rawBody).map(_.toList)

  private def webhookHeaders(
      webhookId: WebhookId,
      timestampSec: Long,
      signature: String,
      subscriptionId: NonEmptyString
  ): List[(String, String)] =
    List(
      "Content-Type"                        -> "application/json",
      WebhookSigning.WebhookIdHeader        -> (webhookId: String),
      WebhookSigning.WebhookTimestampHeader -> timestampSec.toString,
      WebhookSigning.WebhookSignatureHeader -> signature,
      EventsExtension.SubscriptionIdHeader  -> (subscriptionId: String)
    )

  private def ensureRuntime(subId: String, initialCursor: Option[String]): F[SubRuntime[F]] =
    runtimesRef.get.flatMap { current =>
      current.get(subId) match
        case Some(rt) => F.pure(rt)
        case None =>
          for
            wmRef     <- Ref.of[F, WatermarkState](WatermarkState.initial(initialCursor))
            healthRef <- Ref.of[F, HealthState](HealthState.initial)
            gate      <- Deferred[F, Unit]
            gateRef   <- Ref.of[F, Deferred[F, Unit]](gate)
            fresh      = SubRuntime(wmRef, healthRef, gateRef, fiber = None)
            chosen    <- runtimesRef.modify { m =>
                           m.get(subId) match
                             case Some(existing) => (m, existing)
                             case None           => (m.updated(subId, fresh), fresh)
                         }
          yield chosen
    }

  private def attachLiveStream(
      subId: String,
      initialCursor: Option[String],
      stream: fs2.Stream[F, EventStreamItem]
  ): F[Unit] =
    for
      _         <- stopRuntime(subId)
      wmRef     <- Ref.of[F, WatermarkState](WatermarkState.initial(initialCursor))
      healthRef <- Ref.of[F, HealthState](HealthState.initial)
      gate      <- Deferred[F, Unit]
      gateRef   <- Ref.of[F, Deferred[F, Unit]](gate)
      baseRt     = SubRuntime(wmRef, healthRef, gateRef, fiber = None)
      _         <- runtimesRef.update(_.updated(subId, baseRt))
      fiber     <- F.start(runSubscriptionStream(subId, baseRt, stream))
      _         <- runtimesRef.update { m =>
                     m.get(subId) match
                       case Some(rt) => m.updated(subId, rt.copy(fiber = Some(fiber)))
                       case None     => m
                   }
    yield ()

  private def runSubscriptionStream(
      subId: String,
      runtime: SubRuntime[F],
      stream: fs2.Stream[F, EventStreamItem]
  ): F[Unit] =
    Supervisor[F](await = true)
      .use { sup =>
        stream
          .takeThrough {
            case EventStreamItem.Terminated(_) => false
            case _                             => true
          }
          .evalMap {
            case EventStreamItem.Event(occ) =>
              registerInFlight(runtime, occ.cursor).flatMap { seq =>
                sup.supervise(deliverRegisteredEvent(subId, runtime, seq, occ)).void
              }
            case EventStreamItem.Gap(gapCursor) =>
              sup.supervise(deliverGapInternal(subId, runtime, gapCursor)).void
            case EventStreamItem.Error(_) =>
              // Recoverable upstream error: webhook protocol has no transient error envelope; stay open.
              F.unit
            case EventStreamItem.Terminated(err) =>
              terminateInternal(subId, err, stopLiveFiber = false).void
          }
          .compile
          .drain
      }
      .guarantee(
        runtimesRef.update { m =>
          m.get(subId) match
            case Some(rt) if rt.watermark eq runtime.watermark => m - subId
            case _                                             => m
        }
      )

  private def stopRuntime(subId: String): F[Unit] =
    runtimesRef
      .modify(m => (m - subId, m.get(subId)))
      .flatMap {
        case None => F.unit
        case Some(rt) =>
          // Wake any parked fibers before cancelling.
          rt.resumeGate.get.flatMap(_.complete(()).void) *>
            rt.fiber.traverse_(_.cancel)
      }

  private def reactivateRuntime(runtime: SubRuntime[F]): F[Unit] =
    for
      newGate <- Deferred[F, Unit]
      _       <- runtime.health.update(_.reactivated)
      oldGate <- runtime.resumeGate.getAndSet(newGate)
      _       <- oldGate.complete(()).void
    yield ()

  private def registerInFlight(runtime: SubRuntime[F], cursor: Option[String]): F[Long] =
    runtime.watermark.modify(_.register(cursor))

  private def settleInFlight(subId: String, runtime: SubRuntime[F], seq: Long): F[Unit] =
    runtime.watermark.modify(_.settle(seq)).flatMap {
      case Some(newWatermark) => store.advanceCursor(subId, newWatermark)
      case None               => F.unit
    }

  private def deliverRegisteredEvent(
      subId: String,
      runtime: SubRuntime[F],
      seq: Long,
      occurrence: EventOccurrence
  ): F[DeliveryOutcome] =
    generateWebhookId(random, controlType = None).flatMap { webhookId =>
      def buildBody: F[Array[Byte]] =
        runtime.watermark.get.map { wm =>
          val safeCursor = wm.safeCursorFor(seq)
          val payload    = occurrence.copy(cursor = safeCursor)
          (WebhookBody.Event(payload): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
        }

      deliverWithRetries(subId, runtime, webhookId, buildBody, countHealth = true).flatTap {
        case DeliveryOutcome.Delivered | DeliveryOutcome.NonRetryable(_) | DeliveryOutcome.PayloadTooLarge(_) |
            DeliveryOutcome.Abandoned(_) =>
          settleInFlight(subId, runtime, seq)
        case DeliveryOutcome.SubscriptionNotFound =>
          F.unit
      }
    }

  private def deliverGapInternal(
      subId: String,
      runtime: SubRuntime[F],
      cursor: Option[String]
  ): F[DeliveryOutcome] =
    generateWebhookId(random, controlType = Some("gap")).flatMap { webhookId =>
      val rawBody = (WebhookBody.Gap(cursor): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
      deliverWithRetries(subId, runtime, webhookId, F.pure(rawBody), countHealth = true).flatTap {
        case DeliveryOutcome.Delivered =>
          runtime.watermark.update(_.advanceToGap(cursor)) *> store.advanceCursor(subId, cursor)
        case _ => F.unit
      }
    }

  private def terminateInternal(
      subId: String,
      error: JsonRpcError,
      stopLiveFiber: Boolean
  ): F[DeliveryOutcome] =
    store.getById(subId).flatMap {
      case None => F.pure(DeliveryOutcome.SubscriptionNotFound)
      case Some(sub) =>
        for
          runtime   <- ensureRuntime(subId, sub.cursor)
          webhookId <- generateWebhookId(random, controlType = Some("terminated"))
          rawBody    = (WebhookBody.Terminated(error): WebhookBody).asJson.noSpaces.getBytes(UTF_8)
          outcome   <- deliverWithRetries(subId, runtime, webhookId, F.pure(rawBody), countHealth = false)
          _         <- store.removeById(subId).void
          _         <- if stopLiveFiber then stopRuntime(subId) else F.unit
        yield outcome
    }

  private def deliverWithRetries(
      subId: String,
      runtime: SubRuntime[F],
      webhookId: WebhookId,
      buildBody: F[Array[Byte]],
      countHealth: Boolean
  ): F[DeliveryOutcome] =
    val maxRetries = math.max(0, config.maxRetries)

    def attemptLoop(attempt: Int): F[DeliveryOutcome] =
      store.getById(subId).flatMap {
        case None => F.pure(DeliveryOutcome.SubscriptionNotFound)
        case Some(sub) =>
          waitIfSuspended(subId, runtime).flatMap {
            case false => F.pure(DeliveryOutcome.SubscriptionNotFound)
            case true =>
              WebhookUrl.parse(sub.key.url) match
                case Left(_) => F.pure(DeliveryOutcome.SubscriptionNotFound)
                case Right(url) =>
                  buildBody.flatMap { rawBody =>
                    if rawBody.length > EventsExtension.MaxWebhookBodyBytes then
                      F.pure(DeliveryOutcome.PayloadTooLarge(rawBody.length))
                    else
                      for
                        nowMs     <- currentTimeMs
                        tsSec      = nowMs / 1000L
                        secrets    = sub.activeSecrets(nowMs)
                        extraSigs <- computeAsymmetricSignature(webhookId, tsSec, rawBody)
                        sig        = WebhookSigning.signAll(secrets, webhookId, tsSec, rawBody, extraSigs)
                        headers    = webhookHeaders(webhookId, tsSec, sig, sub.id)
                        response  <- transport.post(url, headers, rawBody)
                        outcome   <- handleDeliveryResponse(subId, runtime, response, attempt, maxRetries, countHealth, attemptLoop)
                      yield outcome
                  }
          }
      }

    attemptLoop(0)

  private def waitIfSuspended(subId: String, runtime: SubRuntime[F]): F[Boolean] =
    runtime.health.get.flatMap { h =>
      if !h.suspended then F.pure(true)
      else
        runtime.resumeGate.get.flatMap(_.get) *>
          store.getById(subId).map(_.isDefined)
    }

  private def handleDeliveryResponse(
      subId: String,
      runtime: SubRuntime[F],
      response: Either[WebhookErrorCategory, WebhookHttpResponse],
      attempt: Int,
      maxRetries: Int,
      countHealth: Boolean,
      retry: Int => F[DeliveryOutcome]
  ): F[DeliveryOutcome] =
    response match
      case Right(resp) if resp.isSuccess =>
        val record =
          if countHealth then recordSuccess(subId, runtime)
          else F.unit
        record.as(DeliveryOutcome.Delivered)

      case Right(resp) if resp.status == 410 || resp.status == 413 =>
        // 410 Gone and 413 Payload Too Large are non-retryable and MUST NOT affect subscription health.
        F.pure(DeliveryOutcome.NonRetryable(resp.status))

      case Right(resp) =>
        val category     = classifyDeliveryStatus(resp.status)
        val retryAfterMs = if resp.status == 429 then parseRetryAfterMs(resp) else None
        val throttled    = if resp.status == 429 then Some(true) else None
        handleRetryableFailure(subId, runtime, category, throttled, retryAfterMs, attempt, maxRetries, countHealth, retry)

      case Left(category) =>
        handleRetryableFailure(subId, runtime, category, None, None, attempt, maxRetries, countHealth, retry)

  private def handleRetryableFailure(
      subId: String,
      runtime: SubRuntime[F],
      category: WebhookErrorCategory,
      throttled: Option[Boolean],
      retryAfterMs: Option[Long],
      attempt: Int,
      maxRetries: Int,
      countHealth: Boolean,
      retry: Int => F[DeliveryOutcome]
  ): F[DeliveryOutcome] =
    val record =
      if countHealth then recordFailure(subId, runtime, category, throttled, retryAfterMs)
      else F.pure(false)
    record.flatMap { nowSuspended =>
      if attempt >= maxRetries then F.pure(DeliveryOutcome.Abandoned(category))
      else if nowSuspended then
        // Paused while suspended; when reactivated via refresh, resume retrying from next attempt.
        waitIfSuspended(subId, runtime).flatMap {
          case true  => retry(attempt + 1)
          case false => F.pure(DeliveryOutcome.SubscriptionNotFound)
        }
      else
        val delayMs = computeBackoffMs(attempt, retryAfterMs)
        F.sleep(delayMs.millis) *> retry(attempt + 1)
    }

  private[events] def computeBackoffMs(attempt: Int, retryAfterMs: Option[Long]): Long =
    WebhookDispatcher.computeBackoffMs(config.initialBackoffMs, config.maxBackoffMs, attempt, retryAfterMs)

  private def recordSuccess(subId: String, runtime: SubRuntime[F]): F[Unit] =
    currentTimeMs.flatMap { nowMs =>
      runtime.health
        .modify(_.recordSuccess(nowMs, config.suspensionWindowMs))
        .flatMap(status => store.recordDeliveryStatus(subId, status))
    }

  private def recordFailure(
      subId: String,
      runtime: SubRuntime[F],
      category: WebhookErrorCategory,
      throttled: Option[Boolean],
      retryAfterMs: Option[Long]
  ): F[Boolean] =
    currentTimeMs.flatMap { nowMs =>
      runtime.health
        .modify(
          _.recordFailure(
            nowMs = nowMs,
            category = category,
            throttled = throttled,
            retryAfterMs = retryAfterMs,
            windowMs = config.suspensionWindowMs,
            minAttempts = config.suspensionMinAttempts,
            failureRatio = config.suspensionFailureRatio
          )
        )
        .flatMap { (status, suspended) =>
          store.recordDeliveryStatus(subId, status).as(suspended)
        }
    }

object WebhookDispatcher:

  /** Outcome of a single outbound webhook delivery attempt sequence. */
  enum DeliveryOutcome:
    case Delivered
    case NonRetryable(status: Int)
    case PayloadTooLarge(sizeBytes: Int)
    case Abandoned(lastError: WebhookErrorCategory)
    case SubscriptionNotFound

  /** Configuration for [[WebhookDispatcher]]. */
  final case class Config[F[_]](
      allowlist: WebhookUrl => Boolean,
      outOfBandVerified: (String, WebhookUrl) => F[Boolean],
      defaultTtlMs: Long,
      minTtlMs: Long,
      maxTtlMs: Option[Long],
      allowNoExpiry: Boolean,
      dualSignGraceMs: Long,
      maxRetries: Int,
      initialBackoffMs: Long,
      maxBackoffMs: Long,
      suspensionMinAttempts: Int,
      suspensionFailureRatio: Double,
      suspensionWindowMs: Long,
      maxSubscriptionsPerPrincipal: Option[Int],
      asymmetricSigner: Option[(String, Long, Array[Byte]) => F[Option[String]]],
      expirySweepIntervalMs: Long,
      verificationCacheTtlMs: Option[Long]
  )

  object Config:
    def apply[F[_]](using F: Applicative[F])(
        allowlist: WebhookUrl => Boolean = _ => false,
        outOfBandVerified: (String, WebhookUrl) => F[Boolean] = (_: String, _: WebhookUrl) => F.pure(false),
        defaultTtlMs: Long = 3600_000L,
        minTtlMs: Long = 60_000L,
        maxTtlMs: Option[Long] = None,
        allowNoExpiry: Boolean = false,
        dualSignGraceMs: Long = 300_000L,
        maxRetries: Int = 4,
        initialBackoffMs: Long = 1000L,
        maxBackoffMs: Long = 60_000L,
        suspensionMinAttempts: Int = 100,
        suspensionFailureRatio: Double = 0.95,
        suspensionWindowMs: Long = 3600_000L,
        maxSubscriptionsPerPrincipal: Option[Int] = None,
        asymmetricSigner: Option[(String, Long, Array[Byte]) => F[Option[String]]] = None,
        expirySweepIntervalMs: Long = 60_000L,
        verificationCacheTtlMs: Option[Long] = None
    ): Config[F] =
      new Config[F](
        allowlist = allowlist,
        outOfBandVerified = outOfBandVerified,
        defaultTtlMs = defaultTtlMs,
        minTtlMs = minTtlMs,
        maxTtlMs = maxTtlMs,
        allowNoExpiry = allowNoExpiry,
        dualSignGraceMs = dualSignGraceMs,
        maxRetries = maxRetries,
        initialBackoffMs = initialBackoffMs,
        maxBackoffMs = maxBackoffMs,
        suspensionMinAttempts = suspensionMinAttempts,
        suspensionFailureRatio = suspensionFailureRatio,
        suspensionWindowMs = suspensionWindowMs,
        maxSubscriptionsPerPrincipal = maxSubscriptionsPerPrincipal,
        asymmetricSigner = asymmetricSigner,
        expirySweepIntervalMs = expirySweepIntervalMs,
        verificationCacheTtlMs = verificationCacheTtlMs
      )

  /** Managed [[WebhookDispatcher]] lifecycle: starts the background expiry sweeper and cancels
    * all live subscription fibers cleanly on release.
    */
  def resource[F[_]](
      store: WebhookStore[F],
      transport: WebhookTransport[F],
      random: Random[F],
      config: Config[F]
  )(using F: Temporal[F]): Resource[F, WebhookDispatcher[F]] =
    Resource.make {
      for
        runtimesRef <- Ref.of[F, Map[String, SubRuntime[F]]](Map.empty)
        dispatcher   = new WebhookDispatcher[F](store, transport, config, random, runtimesRef)
        sweeper <-
          if config.expirySweepIntervalMs > 0L then
            val loop: F[Unit] = (F.sleep(config.expirySweepIntervalMs.millis) *> dispatcher.sweepExpired.void).foreverM
            F.start(loop).map(Some(_))
          else F.pure(None)
      yield (dispatcher, sweeper)
    } { case (dispatcher, sweeper) =>
      sweeper.traverse_(_.cancel) *>
        dispatcher.activeSubscriptionIds.flatMap(_.toList.traverse_(dispatcher.stopRuntime))
    }.map(_._1)

  /** Convenience overload using default [[Config]]. */
  def resource[F[_]: Temporal](
      store: WebhookStore[F],
      transport: WebhookTransport[F],
      random: Random[F]
  ): Resource[F, WebhookDispatcher[F]] =
    resource(store, transport, random, Config[F]())

  private[events] final case class InFlightEntry(seq: Long, cursor: Option[String], settled: Boolean)

  private[events] final case class WatermarkState(
      nextSeq: Long,
      watermark: Option[String],
      entries: Vector[InFlightEntry]
  ):
    def register(cursor: Option[String]): (WatermarkState, Long) =
      val seq = nextSeq
      (copy(nextSeq = seq + 1L, entries = entries :+ InFlightEntry(seq, cursor, settled = false)), seq)

    /** Safe cursor for event `seq`: never advances past an earlier unacknowledged, non-abandoned event. */
    def safeCursorFor(seq: Long): Option[String] =
      var cur     = watermark
      var blocked = false
      var i       = 0
      while i < entries.length && !blocked do
        val e = entries(i)
        if e.settled || e.seq == seq then
          if e.cursor.isDefined then cur = e.cursor
        else blocked = true
        i += 1
      cur

    /** Settles `seq` (acked, non-retryable 410/413, or abandoned) and advances the watermark
      * across all contiguous settled entries at the head.
      */
    def settle(seq: Long): (WatermarkState, Option[Option[String]]) =
      val updated           = entries.map(e => if e.seq == seq then e.copy(settled = true) else e)
      val (done, remaining) = updated.span(_.settled)
      val nextWatermark     = done.foldLeft(watermark)((acc, e) => e.cursor.orElse(acc))
      val changed           = Option.when(nextWatermark != watermark)(nextWatermark)
      (copy(watermark = nextWatermark, entries = remaining), changed)

    def advanceToGap(gapCursor: Option[String]): WatermarkState =
      copy(watermark = gapCursor, entries = Vector.empty)

  private[events] object WatermarkState:
    def initial(cursor: Option[String]): WatermarkState =
      WatermarkState(nextSeq = 1L, watermark = cursor, entries = Vector.empty)

  private[events] def computeBackoffMs(
      initialBackoffMs: Long,
      maxBackoffMs: Long,
      attempt: Int,
      retryAfterMs: Option[Long]
  ): Long =
    val shift    = math.min(30, math.max(0, attempt))
    val base     = math.max(0L, initialBackoffMs)
    val maxCap   = math.max(base, maxBackoffMs)
    val expDelay =
      if base == 0L then 0L
      else
        val mult = 1L << shift
        if base > maxCap / mult then maxCap else base * mult
    val withHint = retryAfterMs.fold(expDelay)(hint => math.max(expDelay, hint))
    math.min(maxCap, withHint)

  private[events] def negotiateRefreshBefore(
      nowMs: Long,
      ttl: TtlSpec,
      defaultTtlMs: Long,
      minTtlMs: Long,
      maxTtlMs: Option[Long],
      allowNoExpiry: Boolean
  ): Option[Long] =
    def clampTtl(requestedMs: Long): Long =
      val floored = math.max(requestedMs, math.max(1L, minTtlMs))
      maxTtlMs.fold(floored)(cap => math.min(floored, math.max(1L, cap)))

    ttl match
      case TtlSpec.NoExpiry if allowNoExpiry => None
      case TtlSpec.NoExpiry | TtlSpec.Default =>
        Some(nowMs + clampTtl(defaultTtlMs))
      case TtlSpec.Millis(ms) =>
        Some(nowMs + clampTtl(ms: Long))

  private[events] final case class AttemptRecord(atMs: Long, succeeded: Boolean)

  private[events] final case class HealthState(
      attempts: Vector[AttemptRecord],
      suspended: Boolean,
      lastDeliveryAtMs: Option[Long],
      lastError: Option[WebhookErrorCategory],
      failedSinceMs: Option[Long]
  ):
    def recordSuccess(nowMs: Long, windowMs: Long): (HealthState, DeliveryStatus) =
      val cutoff  = nowMs - math.max(0L, windowMs)
      val pruned  = attempts.dropWhile(_.atMs < cutoff) :+ AttemptRecord(nowMs, succeeded = true)
      val updated = HealthState(pruned, suspended = false, lastDeliveryAtMs = Some(nowMs), lastError = None, failedSinceMs = None)
      val status  = DeliveryStatus(
        active = true,
        lastError = None,
        lastDeliveryAt = Some(Iso8601Timestamp.fromEpochMillis(nowMs))
      )
      (updated, status)

    def recordFailure(
        nowMs: Long,
        category: WebhookErrorCategory,
        throttled: Option[Boolean],
        retryAfterMs: Option[Long],
        windowMs: Long,
        minAttempts: Int,
        failureRatio: Double
    ): (HealthState, (DeliveryStatus, Boolean)) =
      val cutoff   = nowMs - math.max(0L, windowMs)
      val pruned   = attempts.dropWhile(_.atMs < cutoff) :+ AttemptRecord(nowMs, succeeded = false)
      val total    = pruned.size
      val failures = pruned.count(!_.succeeded)
      val ratio    = if total == 0 then 0.0 else failures.toDouble / total.toDouble
      val shouldSuspend =
        suspended || (minAttempts > 0 && total >= minAttempts && ratio >= failureRatio)
      val firstFailure = failedSinceMs.orElse(Some(nowMs))
      val updated = HealthState(
        attempts = pruned,
        suspended = shouldSuspend,
        lastDeliveryAtMs = lastDeliveryAtMs,
        lastError = Some(category),
        failedSinceMs = firstFailure
      )
      val status = DeliveryStatus(
        active = !shouldSuspend,
        lastError = Some(category),
        lastDeliveryAt = lastDeliveryAtMs.map(Iso8601Timestamp.fromEpochMillis),
        failedSince = firstFailure.map(Iso8601Timestamp.fromEpochMillis),
        throttled = throttled,
        retryAfterMs = retryAfterMs.map(v => math.max(0L, v).assume[NonNegativeLongC])
      )
      (updated, (status, shouldSuspend))

    def reactivated: HealthState =
      copy(attempts = Vector.empty, suspended = false, failedSinceMs = None)

  private[events] object HealthState:
    val initial: HealthState = HealthState(Vector.empty, suspended = false, None, None, None)

  private final case class SubRuntime[F[_]](
      watermark: Ref[F, WatermarkState],
      health: Ref[F, HealthState],
      resumeGate: Ref[F, Deferred[F, Unit]],
      fiber: Option[Fiber[F, Throwable, Unit]]
  )

  private[events] def parseOriginAndPath(url: WebhookUrl): Either[String, (String, String)] =
    val raw = url: String
    if !raw.startsWith("https://") then Left("webhook URL must start with https://")
    else
      val rest = raw.stripPrefix("https://")
      val sepIdx =
        List(rest.indexOf('/'), rest.indexOf('?'), rest.indexOf('#')).filter(_ >= 0).minOption.getOrElse(rest.length)
      val authority = rest.substring(0, sepIdx)
      if authority.isEmpty || authority.contains("@") then Left("invalid webhook URL authority")
      else
        val afterAuth = rest.substring(sepIdx)
        val path =
          if afterAuth.startsWith("/") then
            val endPath = List(afterAuth.indexOf('?'), afterAuth.indexOf('#')).filter(_ >= 0).minOption.getOrElse(afterAuth.length)
            afterAuth.substring(0, endPath)
          else "/"
        Right((authority, path))

  private def generateWebhookId[F[_]: cats.Functor](random: Random[F], controlType: Option[String]): F[WebhookId] =
    random match
      case sr: SecureRandom[F] => WebhookSigning.generateWebhookId(sr, controlType)
      case _ =>
        random.nextBytes(16).map { bytes =>
          val token  = Base64.getUrlEncoder.withoutPadding().encodeToString(bytes)
          val prefix = controlType.fold("msg_")(kind => s"msg_${kind}_")
          (prefix + token).assume[WebhookIdC]
        }

  private def generateChallenge[F[_]: cats.Functor](random: Random[F]): F[NonEmptyString] =
    random match
      case sr: SecureRandom[F] => WebhookSigning.generateChallenge(sr)
      case _ =>
        random.nextBytes(24).map { bytes =>
          Base64.getUrlEncoder.withoutPadding().encodeToString(bytes).assume[Not[Empty]]
        }

  private def classifyDeliveryStatus(status: Int): WebhookErrorCategory =
    if status >= 400 && status < 500 then WebhookErrorCategory.Http4xx
    else WebhookErrorCategory.Http5xx

  private def classifyVerificationStatus(status: Int): WebhookErrorCategory =
    if status >= 400 && status < 500 then WebhookErrorCategory.Http4xx
    else if status >= 500 && status < 600 then WebhookErrorCategory.Http5xx
    else WebhookErrorCategory.ChallengeFailed

  private def parseRetryAfterMs(resp: WebhookHttpResponse): Option[Long] =
    resp.header("Retry-After").flatMap(_.trim.toLongOption).filter(_ >= 0L).map(_ * 1000L)

  private def sanitizedErrorMessage(category: WebhookErrorCategory): NonEmptyString =
    category match
      case WebhookErrorCategory.ConnectionRefused => "webhook callback endpoint refused connection"
      case WebhookErrorCategory.Timeout           => "webhook callback endpoint timed out"
      case WebhookErrorCategory.TlsError          => "webhook callback endpoint TLS error"
      case WebhookErrorCategory.Http4xx           => "webhook callback endpoint returned 4xx error"
      case WebhookErrorCategory.Http5xx           => "webhook callback endpoint returned 5xx error"
      case WebhookErrorCategory.ChallengeFailed   => "webhook callback endpoint failed verification challenge"
