package ironmcp
package decisions

import cats.Applicative
import io.circe.Json

/** Failure reason returned when a value-bound [[Checked]] verification does not clear its policy. */
enum CheckFailure[M, Tag]:
  case Flagged(confidence: ModelConfidence[M], threshold: Threshold[M, Tag])
  case UncertainVerdict(uncertain: Uncertain[M, Tag, ?])
  case DeciderFailed(error: DecisionError)

/** Sealed, value-bound witness proving that `value` itself was inspected and cleared
  * under decider model `M` and policy/task tag `Tag`.
  *
  * Invariant in both `M` and `Tag`, covariant in `+A`. The constructor is
  * `private[decisions]` and `.map` is deliberately omitted so external code cannot
  * construct, `.copy`, or map a [[Checked]] witness to substitute an unverified payload
  * (closing witness-substitution / TOCTOU bugs).
  *
  * Callers should wrap immutable values (such as case classes, `String`, `Json`,
  * [[ToolInvocation]], or `CallToolResult`) so the payload cannot be mutated after
  * verification.
  */
final case class Checked[M, Tag, +A] private[decisions] (
    value: A,
    confidence: ModelConfidence[M]
)

object Checked:

  /** Evaluates `query` against the exact serialized representation `encode(payload)`,
    * binding the resulting [[Checked]] witness to that same `payload` instance iff
    * `accept` returns `Right(confidence)`.
    *
    * Because serialization and witness construction happen atomically inside this helper,
    * callers cannot inspect one payload and bind a different payload into the witness.
    */
  def bind[F[_]: Applicative, M: DecisionBrand, Tag, A, V](
      client: DecisionClient[F],
      payload: A,
      encode: A => Json,
      query: ModelQuery[M, V]
  )(
      accept: V => Either[CheckFailure[M, Tag], ModelConfidence[M]]
  ): F[Either[CheckFailure[M, Tag], Checked[M, Tag, A]]] =
    Applicative[F].map(client.runDefault(encode(payload), query)) {
      case Left(err) => Left(CheckFailure.DeciderFailed(err))
      case Right(v)  => accept(v).map(conf => Checked[M, Tag, A](payload, conf))
    }

  /** Evaluates a binary `ModelQuery[M, BrandedNoul[M]]` against `encode(payload)` and binds
    * `payload` into `Checked[M, Tag, A]` iff the verdict is confident `false` at `threshold`.
    */
  def verifyNoulFalse[F[_]: Applicative, M: DecisionBrand, Tag, A](
      client: DecisionClient[F],
      payload: A,
      encode: A => Json,
      query: ModelQuery[M, BrandedNoul[M]],
      threshold: Threshold[M, Tag]
  ): F[Either[CheckFailure[M, Tag], Checked[M, Tag, A]]] =
    Applicative[F].map(client.runDefault(encode(payload), query)) {
      case Left(err)   => Left(CheckFailure.DeciderFailed(err))
      case Right(noul) => noul.check[Tag, A](payload, threshold, expect = false)
    }

  /** Evaluates a binary `ModelQuery[M, BrandedNoul[M]]` against `encode(payload)` and binds
    * `payload` into `Checked[M, Tag, A]` iff the verdict is confident `true` at `threshold`.
    */
  def verifyNoulTrue[F[_]: Applicative, M: DecisionBrand, Tag, A](
      client: DecisionClient[F],
      payload: A,
      encode: A => Json,
      query: ModelQuery[M, BrandedNoul[M]],
      threshold: Threshold[M, Tag]
  ): F[Either[CheckFailure[M, Tag], Checked[M, Tag, A]]] =
    Applicative[F].map(client.runDefault(encode(payload), query)) {
      case Left(err)   => Left(CheckFailure.DeciderFailed(err))
      case Right(noul) => noul.check[Tag, A](payload, threshold, expect = true)
    }

  /** Evaluates a binary `ModelQuery[M, BrandedNoul[M]]` against `encode(payload)` using an
    * asymmetric two-sided [[AsymmetricGate]], returning `BandVerdict.Allow(checked)` bound
    * to `payload` when `p <= gate.allowBelow`.
    */
  def verifyBand[F[_]: Applicative, M: DecisionBrand, Tag, A](
      client: DecisionClient[F],
      payload: A,
      encode: A => Json,
      query: ModelQuery[M, BrandedNoul[M]],
      gate: AsymmetricGate[M, Tag]
  ): F[Either[DecisionError, BandVerdict[M, Tag, A]]] =
    Applicative[F].map(client.runDefault(encode(payload), query)) {
      case Left(err)   => Left(err)
      case Right(noul) => Right(noul.evaluateBand(gate, payload))
    }
