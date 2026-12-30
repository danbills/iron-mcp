package ironmcp
package decisions

import cats.Applicative
import io.circe.Json

/** Tagless-final System-1 decision client interface.
  *
  * Implementations (such as `SystemOneHttpClient` in `iron-mcp-decisions-http`
  * or in-memory stubs for testing) carry out single-prefill requests and health
  * checks without leaking transport details into control-plane guards or routers.
  */
trait DecisionClient[F[_]]:
  def decide(request: DecisionRequest): F[Either[DecisionError, DecisionReply]]
  def health: F[Either[DecisionError, DeciderHealth]]

  /** Validates `query`, executes a single-prefill request, and decodes the reply into `A`. */
  final def run[M, A](
      modelId: String,
      state: Json,
      query: ModelQuery[M, A],
      images: List[String] = Nil,
      reuseState: Boolean = true
  )(using F: Applicative[F], brand: DecisionBrand[M]): F[Either[DecisionError, A]] =
    query.toRequest(modelId, state, images, reuseState) match
      case Left(err)  => F.pure(Left(err))
      case Right(req) => F.map(decide(req))(_.flatMap(query.decodeReply))

  /** Executes [[run]] using `brand.defaultModelId`. */
  final def runDefault[M, A](
      state: Json,
      query: ModelQuery[M, A],
      images: List[String] = Nil,
      reuseState: Boolean = true
  )(using F: Applicative[F], brand: DecisionBrand[M]): F[Either[DecisionError, A]] =
    run(brand.defaultModelId, state, query, images, reuseState)

object DecisionClient:

  /** Pure stub client for hermetic testing. */
  def stub[F[_]: Applicative](
      onDecide: DecisionRequest => Either[DecisionError, DecisionReply],
      onHealth: => Either[DecisionError, DeciderHealth] = Right(DeciderHealth("ok"))
  ): DecisionClient[F] =
    new DecisionClient[F]:
      def decide(request: DecisionRequest): F[Either[DecisionError, DecisionReply]] =
        Applicative[F].pure(onDecide(request))
      def health: F[Either[DecisionError, DeciderHealth]] =
        Applicative[F].pure(onHealth)

  /** Effectful stub client for stateful or instrumented tests. */
  def stubF[F[_]](
      onDecide: DecisionRequest => F[Either[DecisionError, DecisionReply]],
      onHealth: F[Either[DecisionError, DeciderHealth]]
  ): DecisionClient[F] =
    new DecisionClient[F]:
      def decide(request: DecisionRequest): F[Either[DecisionError, DecisionReply]] = onDecide(request)
      def health: F[Either[DecisionError, DeciderHealth]]                           = onHealth

  /** Client that always fails both `decide` and `health` with `error`. */
  def failing[F[_]: Applicative](error: DecisionError): DecisionClient[F] =
    stub(_ => Left(error), Left(error))
