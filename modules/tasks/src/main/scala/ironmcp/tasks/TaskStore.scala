package ironmcp
package tasks

import cats.effect.{Async, Clock, Concurrent, Deferred, Ref, Resource, Temporal}
import cats.effect.std.Queue
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import ironmcp.eventlog.EventLog
import ironmcp.protocol.{CacheTtlMsC, CallToolParams, CallToolResult, Iso8601Timestamp, JsonRpcError, PositiveLongC}
import ironmcp.tasks.TaskModels.*

/** Storage and state machine for background MCP tasks.
  *
  * A task may have an owner: the caller that started it (over HTTP with
  * authorization, its token's subject). `get`, `cancel` and `update` are
  * answered only for that same owner; for anyone else the task does not
  * exist, so a task ID alone is not enough to read or cancel someone else's
  * work. A task created without an owner is reachable by anyone holding its
  * ID.
  *
  * The store is event-sourced: every change is a [[TaskEvent]] applied to an
  * immutable [[TaskState]]. [[TaskStore.inMemory]] keeps the state only;
  * [[TaskStore.journaled]] also writes the events to a [[TaskJournal]], so the
  * tasks outlive the process.
  */
trait TaskStore[F[_]]:
  def get(taskId: String, owner: Option[String]): F[Option[GetTaskResult]]
  def cancel(taskId: String, owner: Option[String]): F[Option[CancelTaskResult]]
  def update(taskId: String, inputResponses: Map[String, Json], owner: Option[String]): F[Option[UpdateTaskResult]]

  /** A new task, `working`. `call` is kept for a task that can be resumed after a restart ([[unfinished]]). */
  def create(
      taskId: String,
      pollIntervalMs: Long,
      ttlMs: Long,
      cancelHook: F[Unit],
      owner: Option[String],
      call: Option[CallToolParams] = None
  ): F[CreateTaskResult]

  /** What cancels the fiber now running `taskId`: for a task resumed after a restart. */
  def attach(taskId: String, cancelHook: F[Unit]): F[Unit]

  def complete(taskId: String, result: CallToolResult): F[Unit]
  def fail(taskId: String, error: JsonRpcError): F[Unit]

  /** Marks a task `input_required` with what it asks, keyed as the answers
    * will come back. Nothing waits for them: see [[awaitInput]] for that.
    */
  def requireInput(taskId: String, inputRequests: Map[String, Json]): F[Unit]

  /** Marks a task `input_required` and waits for the `tasks/update` that
    * answers it, which sets it `working` again. `None` when the task is gone
    * or already over. Cancelling the task cancels the wait.
    *
    * Answers that came for these same keys while nothing waited (the server
    * restarted while the task asked) are taken at once, without asking again.
    */
  def awaitInput(taskId: String, inputRequests: Map[String, Json]): F[Option[Map[String, Json]]]

  /** The task's `statusMessage`, while it is still running. */
  def setStatusMessage(taskId: String, message: String): F[Unit]

  /** How long the task is kept once it finishes (its `ttlMs`). A non-positive one is refused: every task goes eventually. */
  def setRetention(taskId: String, ttlMs: Long): F[Unit]

  /** The recorded result of the running task's step `key`, if it finished. */
  def checkpoint(taskId: String, key: String): F[Option[Json]]

  /** Records the running task's step `key` as finished with `value`. */
  def recordCheckpoint(taskId: String, key: String, value: Json): F[Unit]

  /** Tasks still `working` or `input_required`: after a restart, ones no fiber runs. */
  def unfinished: F[List[UnfinishedTask]]

  /** Unfinished tasks that have no live fiber attached in this process, used by [[TaskServer.recover]]. */
  def unattachedUnfinished: F[List[UnfinishedTask]] = unfinished

  /** Atomically attaches `cancelHook` if `taskId` has no live fiber attached yet; returns `true` if this call attached it. */
  private[tasks] def tryAttach(taskId: String, cancelHook: F[Unit])(using cats.Functor[F]): F[Boolean] =
    attach(taskId, cancelHook).as(true)

  /** Observes live task status transitions as complete [[TaskRecord]] snapshots.
    *
    * Subscription registration completes before the resource yields the stream,
    * so no transition committed after acquiring the resource is missed.
    */
  def subscribeTransitions: Resource[F, Stream[F, TaskRecord]] =
    Resource.pure(Stream.empty)

/** A task left running, with the call that started it when it can be resumed. */
final case class UnfinishedTask(taskId: String, call: Option[CallToolParams], owner: Option[String])

object TaskStore:

  /** An in-memory task store suitable for single-node servers and testing. */
  def inMemory[F[_]: Temporal](
      defaultPollIntervalMs: Long = 1000L,
      defaultTtlMs: Long = 300000L
  ): F[TaskStore[F]] =
    (
      EventLog.inMemory[F, TaskEvent, TaskState](TaskState.empty),
      Ref.of[F, Map[String, Live[F]]](Map.empty),
      Ref.of[F, (Long, Map[Long, Queue[F, TaskRecord]])]((0L, Map.empty))
    ).mapN(Store(_, _, _, defaultPollIntervalMs, defaultTtlMs))

  /** A store whose tasks outlive the process, in the manner of LMAX ([[ironmcp.eventlog.EventLog.journaled]]): one fiber takes
    * changes in order, decides each against the state in memory, writes the batch's events to `journal` (one write
    * and sync for up to `maxBatch` changes), and only then makes the new state visible and answers. Reads go to
    * the state in memory.
    *
    * It starts from the journal's state. Tasks it holds unfinished have no fiber: [[TaskServer.recover]] runs
    * them again or fails them. Should the journal fail, the store takes no more changes ([[TaskJournalFailed]]).
    *
    * `defaultTtlMs` has no default: how long finished tasks stay on disk is a decision to make, not to inherit.
    * It applies to a task created with no TTL of its own; [[TaskContext.retain]] changes a task's.
    */
  def journaled[F[_]: Async](
      journal: TaskJournal[F],
      defaultTtlMs: Long,
      defaultPollIntervalMs: Long = 1000L,
      maxBatch: Int = 1024
  ): Resource[F, TaskStore[F]] =
    for
      _           <- Resource.eval(Async[F].raiseError[Unit](IllegalArgumentException(s"defaultTtlMs must be positive, was $defaultTtlMs")).whenA(defaultTtlMs <= 0))
      log         <- EventLog.journaled[F, TaskEvent, TaskState](journal, maxBatch)
      live        <- Resource.eval(Ref.of[F, Map[String, Live[F]]](Map.empty))
      subscribers <- Resource.eval(Ref.of[F, (Long, Map[Long, Queue[F, TaskRecord]])]((0L, Map.empty)))
    yield Store(log, live, subscribers, defaultPollIntervalMs, defaultTtlMs)

  /** A change: its events and its answer, decided against the state and the time. */
  private type Decide[A] = (TaskState, Long) => (List[TaskEvent], A)

  /** What lives only in this process: the fiber's cancel hook, and the wait of a task asking for input. */
  private final case class Live[F[_]](cancelHook: F[Unit], waiter: Option[Deferred[F, Unit]])

  private val SubscriberQueueCapacity = 256

  private def transitionRecord(after: TaskState, event: TaskEvent): Option[TaskRecord] =
    event match
      case e: TaskEvent.Created          => after.tasks.get(e.taskId)
      case e: TaskEvent.StatusMessageSet => after.tasks.get(e.taskId)
      case e: TaskEvent.InputRequested   => after.tasks.get(e.taskId)
      case e: TaskEvent.Answered         => after.tasks.get(e.taskId)
      case e: TaskEvent.Completed        => after.tasks.get(e.taskId)
      case e: TaskEvent.Failed           => after.tasks.get(e.taskId)
      case e: TaskEvent.Cancelled        => after.tasks.get(e.taskId)
      case _: TaskEvent.AnswersTaken | _: TaskEvent.Checkpointed | _: TaskEvent.RetentionSet | _: TaskEvent.Purged =>
        None

  private enum Asked:
    case Given(responses: Map[String, Json])
    case Waiting
    case Over

  private final class Store[F[_]](
      log: EventLog[F, TaskEvent, TaskState],
      live: Ref[F, Map[String, Live[F]]],
      subscribers: Ref[F, (Long, Map[Long, Queue[F, TaskRecord]])],
      defaultPollIntervalMs: Long,
      defaultTtlMs: Long
  )(using F: Concurrent[F], clock: Clock[F])
      extends TaskStore[F]:

    override def subscribeTransitions: Resource[F, Stream[F, TaskRecord]] =
      Resource
        .make(
          for
            q  <- Queue.bounded[F, TaskRecord](SubscriberQueueCapacity)
            id <- subscribers.modify { case (nextId, map) =>
                    ((nextId + 1L, map.updated(nextId, q)), nextId)
                  }
          yield (id, q)
        ) { case (id, _) =>
          subscribers.update { case (nextId, map) => (nextId, map - id) }
        }
        .map { case (_, q) => Stream.fromQueueUnterminated(q) }

    /** Decides a change, then does what its events ask of this process and notifies transition subscribers. */
    private def change[A](decide: Decide[A]): F[A] =
      log
        .submit { (s, now) =>
          val (events, a) = decide(s, now)
          val (_, transitions) = events.foldLeft((s, List.empty[TaskRecord])) { case ((cur, acc), ev) =>
            val next = cur(ev)
            val rec  = transitionRecord(next, ev)
            (next, rec.fold(acc)(acc :+ _))
          }
          (events, (a, transitions))
        }
        .flatMap { case (events, (a, transitions)) =>
          events.traverse_(react) *> transitions.traverse_(publishTransition).as(a)
        }

    private def publishTransition(record: TaskRecord): F[Unit] =
      subscribers.get.flatMap { case (_, map) =>
        map.values.toList.traverse_ { q =>
          q.tryOffer(record).flatMap {
            case true  => F.unit
            case false => q.tryTake *> q.tryOffer(record).void
          }
        }
      }

    private def react(event: TaskEvent): F[Unit] = event match
      case TaskEvent.Answered(id, _, _) =>
        live.get.flatMap(_.get(id).flatMap(_.waiter).traverse_(_.complete(()).void))
      case TaskEvent.Completed(id, _, _) => live.update(_ - id)
      case TaskEvent.Failed(id, _, _)    => live.update(_ - id)
      case TaskEvent.Cancelled(id, _)    => live.modify(m => (m - id, m.get(id))).flatMap(_.traverse_(_.cancelHook))
      case TaskEvent.Purged(ids)         => live.update(_ -- ids)
      case _                             => F.unit

    def get(taskId: String, owner: Option[String]): F[Option[GetTaskResult]] =
      (log.state, clock.realTime).mapN { (state, now) =>
        val nowMs = now.toMillis
        state.tasks.get(taskId).filter(t => t.visibleTo(owner) && !t.expired(nowMs)).map(_.toGetResult)
      }

    def create(
        taskId: String,
        pollIntervalMs: Long,
        ttlMs: Long,
        cancelHook: F[Unit],
        owner: Option[String],
        call: Option[CallToolParams]
    ): F[CreateTaskResult] =
      val poll = if pollIntervalMs > 0 then pollIntervalMs else defaultPollIntervalMs
      val ttl  = if ttlMs > 0 then ttlMs else defaultTtlMs
      for
        refinedId <- F.fromEither(
          taskId.refineEither[Not[Empty]].leftMap(e => IllegalArgumentException(s"taskId must not be empty: $e"))
        )
        _ <- live.update(_.updated(refinedId, Live(cancelHook, None)))
        createdAtMs <- change { (s, now) =>
          // Finished tasks past their TTL go, so the state cannot grow without bound.
          val expired = s.expired(now)
          val purge   = if expired.isEmpty then Nil else List(TaskEvent.Purged(expired))
          (purge :+ TaskEvent.Created(refinedId, call, owner, poll, ttl, now), now)
        }
      yield
        val ts = Iso8601Timestamp.fromEpochMillis(createdAtMs)
        CreateTaskResult(
          taskId = refinedId,
          status = TaskStatus.Working,
          createdAt = ts,
          lastUpdatedAt = ts,
          ttlMs = ttl.refineOption[CacheTtlMsC],
          pollIntervalMs = poll.refineOption[PositiveLongC]
        )

    def attach(taskId: String, cancelHook: F[Unit]): F[Unit] =
      live.update(m => m.updated(taskId, m.get(taskId).fold(Live(cancelHook, None))(_.copy(cancelHook = cancelHook))))

    def complete(taskId: String, result: CallToolResult): F[Unit] =
      whileRunning(taskId)(TaskEvent.Completed(taskId, result, _))

    def fail(taskId: String, error: JsonRpcError): F[Unit] =
      whileRunning(taskId)(TaskEvent.Failed(taskId, error, _))

    def requireInput(taskId: String, inputRequests: Map[String, Json]): F[Unit] =
      whileRunning(taskId)(TaskEvent.InputRequested(taskId, inputRequests, _))

    def setStatusMessage(taskId: String, message: String): F[Unit] =
      whileRunning(taskId)(TaskEvent.StatusMessageSet(taskId, message, _))

    def recordCheckpoint(taskId: String, key: String, value: Json): F[Unit] =
      whileRunning(taskId)(TaskEvent.Checkpointed(taskId, key, value, _))

    def setRetention(taskId: String, ttlMs: Long): F[Unit] =
      F.raiseError[Unit](IllegalArgumentException(s"retention must be positive, was $ttlMs ms")).whenA(ttlMs <= 0) *>
      change((s, now) => (s.tasks.get(taskId).map(_ => TaskEvent.RetentionSet(taskId, ttlMs, now)).toList, ()))

    def checkpoint(taskId: String, key: String): F[Option[Json]] =
      log.state.map(_.runningTask(taskId).flatMap(_.checkpoints.get(key)))

    def unfinished: F[List[UnfinishedTask]] =
      log.state.map(_.tasks.valuesIterator.filter(_.running).map(t => UnfinishedTask(t.taskId, t.call, t.owner)).toList)

    override def unattachedUnfinished: F[List[UnfinishedTask]] =
      (log.state, live.get).mapN { (state, attached) =>
        state.tasks.valuesIterator
          .filter(t => t.running && !attached.contains(t.taskId))
          .map(t => UnfinishedTask(t.taskId, t.call, t.owner))
          .toList
      }

    override private[tasks] def tryAttach(taskId: String, cancelHook: F[Unit])(using
        @annotation.unused ev: cats.Functor[F]
    ): F[Boolean] =
      live.modify { m =>
        if m.contains(taskId) then (m, false)
        else (m.updated(taskId, Live(cancelHook, None)), true)
      }

    private def whileRunning(taskId: String)(event: Long => TaskEvent): F[Unit] =
      change((s, now) => (s.runningTask(taskId).map(_ => event(now)).toList, ()))

    def awaitInput(taskId: String, inputRequests: Map[String, Json]): F[Option[Map[String, Json]]] =
      def ask(s: TaskState, now: Long): (List[TaskEvent], Asked) = s.runningTask(taskId) match
        case None => (Nil, Asked.Over)
        case Some(t) =>
          t.answers match
            case Some(a) if a.asked == inputRequests.keySet => (List(TaskEvent.AnswersTaken(taskId, now)), Asked.Given(a.responses))
            case _ if t.status == TaskStatus.InputRequired && t.inputRequests.contains(inputRequests) => (Nil, Asked.Waiting)
            case _ => (List(TaskEvent.InputRequested(taskId, inputRequests, now)), Asked.Waiting)

      val clear = live.update(_.updatedWith(taskId)(_.map(_.copy(waiter = None))))

      // The waiter is in place before asking, so an answer cannot slip in between.
      def round: F[Option[Map[String, Json]]] =
        Deferred[F, Unit].flatMap { signal =>
          live.update(m => m.updated(taskId, m.get(taskId).fold(Live(F.unit, Some(signal)))(_.copy(waiter = Some(signal))))) *>
            change(ask).flatMap {
              case Asked.Given(responses) => clear.as(Some(responses))
              case Asked.Over             => clear.as(None)
              case Asked.Waiting          => signal.get *> round
            }
        }
      round

    def cancel(taskId: String, owner: Option[String]): F[Option[CancelTaskResult]] =
      taskId.refineOption[Not[Empty]] match
        case None => F.pure(None)
        case Some(id) =>
          change { (s, now) =>
            s.tasks.get(id).filter(t => t.visibleTo(owner) && !t.expired(now)) match
              case Some(t) if t.running => (List(TaskEvent.Cancelled(id, now)), Some(CancelTaskResult()))
              case Some(_)              => (Nil, Some(CancelTaskResult()))
              case None                 => (Nil, None)
          }

    def update(taskId: String, inputResponses: Map[String, Json], owner: Option[String]): F[Option[UpdateTaskResult]] =
      taskId.refineOption[Not[Empty]] match
        case None => F.pure(None)
        case Some(id) =>
          change { (s, now) =>
            s.tasks.get(id).filter(t => t.visibleTo(owner) && !t.expired(now)) match
              case Some(t) if t.status == TaskStatus.InputRequired =>
                // Back to working; the answers wait in the task until it takes them.
                (List(TaskEvent.Answered(id, inputResponses, now)), Some(UpdateTaskResult()))
              case Some(_) => (Nil, Some(UpdateTaskResult()))
              case None    => (Nil, None)
          }
