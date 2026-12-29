package ironmcp
package tasks

import cats.{Applicative, ApplicativeThrow}
import cats.effect.{Concurrent, Deferred, Ref, Temporal}
import cats.effect.std.SecureRandom
import cats.syntax.all.*
import io.circe.*
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.{McpException, McpServer, NotificationSink, OnUnhandled, ServerHandler}
import ironmcp.tasks.TaskModels.*

/** Server wrapper implementing the Tasks Extension (SEP-2663, Handbook §7.3).
  *
  * Wraps an underlying [[ServerHandler]], advertises `io.modelcontextprotocol/tasks`
  * in capabilities, serves `tasks/get`, `tasks/cancel`, and `tasks/update`, and
  * offloads task-designated tools to background fibers when invoked by task-capable
  * clients, returning `resultType: "task"` immediately.
  *
  * A task ID is 128 bits from `random` (a [[SecureRandom]]), never the clock
  * or `scala.util.Random`. With several users, also bind tasks to the caller:
  * build the server per request with `owner` set to who is calling (over HTTP
  * with authorization, `s"${claims.iss} ${claims.sub}"`), and `tasks/get`,
  * `tasks/cancel` and `tasks/update` answer only that caller. Without an
  * owner, anyone holding an ID can read or cancel that task.
  *
  * `inputTools` run as tasks too, with a [[TaskContext]] through which they
  * ask the caller mid-flight: the task goes `input_required`, and the
  * `tasks/update` that answers resumes it where it stopped. List each one's
  * `mcpTool` in the underlying server's `ToolSet` as well.
  */
final class TaskServer[F[_]: {Temporal, ApplicativeThrow}] (
    val underlying: ServerHandler[F],
    val store: TaskStore[F],
    random: SecureRandom[F],
    val taskTools: Set[String] = Set.empty,
    val defaultPollIntervalMs: Long = 1000L,
    val defaultTtlMs: Long = 300000L,
    val owner: Option[String] = None,
    val onUnhandled: Option[OnUnhandled[F]] = None,
    val inputTools: List[TaskTool[F]] = Nil
) extends ServerHandler[F]:

  private val asking: Map[String, TaskTool[F]] = inputTools.map(t => t.name -> t).toMap

  private val hook: OnUnhandled[F] = onUnhandled.getOrElse(OnUnhandled.noop[F])

  /** Returns a lightweight per-request view bound to `newOwner`, sharing this server's
    * store, randomness, task tools, input tools, timing defaults, and unhandled hook.
    */
  def forOwner(newOwner: Option[String]): TaskServer[F] =
    new TaskServer[F](
      underlying = underlying,
      store = store,
      random = random,
      taskTools = taskTools,
      defaultPollIntervalMs = defaultPollIntervalMs,
      defaultTtlMs = defaultTtlMs,
      owner = newOwner,
      onUnhandled = onUnhandled,
      inputTools = inputTools
    )

  /** Returns a lightweight per-request view wrapping `newUnderlying` (e.g. a caller-scoped
    * `McpServer`), sharing this server's store, randomness, task tools, input tools, timing
    * defaults, owner, and unhandled hook.
    */
  def withUnderlying(newUnderlying: ServerHandler[F]): TaskServer[F] =
    new TaskServer[F](
      underlying = newUnderlying,
      store = store,
      random = random,
      taskTools = taskTools,
      defaultPollIntervalMs = defaultPollIntervalMs,
      defaultTtlMs = defaultTtlMs,
      owner = owner,
      onUnhandled = onUnhandled,
      inputTools = inputTools
    )

  def handle(message: JsonRpcMessage): F[Option[JsonRpcMessage]] =
    handleEmitting(message, _ => Applicative[F].unit)

  /** Requests the extension does not take over pass `emit` through, so their
    * progress reaches the client. A tool run as a background task has no
    * request left to report on, so it gets no sink.
    */
  override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[F]): F[Option[JsonRpcMessage]] = message match
    case req @ JsonRpcMessage.Request(id, method, params) =>
      (method: String) match
        case m if m == (TaskMethod.Get: String) =>
          handleGetTask(id, params)

        case m if m == (TaskMethod.Cancel: String) =>
          handleCancelTask(id, params)

        case m if m == (TaskMethod.Update: String) =>
          handleUpdateTask(id, params)

        case m if m == Method.SubscriptionsListen.wire =>
          handleSubscriptionsListen(req, emit)

        case "tools/call" =>
          handleToolsCall(req, emit)

        case Method.Discover.wire =>
          handleDiscover(req)

        case _ =>
          underlying.handleEmitting(req, emit)

    case other =>
      underlying.handleEmitting(other, emit)

  def handleRecovering(message: JsonRpcMessage)(using ApplicativeThrow[F]): F[Option[JsonRpcMessage]] =
    handleEmittingRecovering(message, _ => Applicative[F].unit)

  override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[F])(using
      ApplicativeThrow[F]
  ): F[Option[JsonRpcMessage]] =
    OnUnhandled.recover(message, hook)(handleEmitting(message, emit))

  private def invalidParams(id: RequestId, failure: DecodingFailure): JsonRpcMessage.Failure =
    val rawMsg = failure.getMessage
    val msg: NonEmptyString =
      if rawMsg.isEmpty then "Invalid params" else rawMsg.assume[Not[Empty]]
    JsonRpcMessage.Failure(Some(id), JsonRpcError(ErrorCode.InvalidParams, msg, Some(rawMsg.asJson)))

  private def withTaskParams[P: Decoder](id: RequestId, params: Option[Json])(
      run: P => F[Option[JsonRpcMessage]]
  ): F[Option[JsonRpcMessage]] =
    val raw = params.getOrElse(Json.obj())
    val decoded = for
      meta <- raw.hcursor.get[RequestMeta]("_meta")
      p    <- raw.as[P]
    yield (meta, p)
    decoded match
      case Left(failure) =>
        Temporal[F].pure(Some(invalidParams(id, failure)))
      case Right((meta, p)) =>
        McpServer.checkVersion(meta) match
          case Left(error) => Temporal[F].pure(Some(JsonRpcMessage.Failure(Some(id), error)))
          case Right(_) =>
            if !hasTasksCapability(params) then
              Temporal[F].pure(Some(JsonRpcMessage.Failure(Some(id), TaskServer.missingTasksCapabilityError)))
            else run(p)

  private def handleSubscriptionsListen(
      req: JsonRpcMessage.Request,
      emit: NotificationSink[F]
  ): F[Option[JsonRpcMessage]] =
    val raw = req.params.getOrElse(Json.obj())
    raw.as[SubscriptionsListenParams] match
      case Left(failure) =>
        Temporal[F].pure(Some(invalidParams(req.id, failure)))
      case Right(p) =>
        McpServer.checkVersion(p._meta) match
          case Left(err) =>
            Temporal[F].pure(Some(JsonRpcMessage.Failure(Some(req.id), err)))
          case Right(_) =>
            val requestedIds = p.notifications.taskIds.getOrElse(Nil).distinct
            if requestedIds.isEmpty then
              underlying.handleEmitting(req, emit)
            else if !hasTasksCapability(req.params) then
              Temporal[F].pure(Some(JsonRpcMessage.Failure(Some(req.id), TaskServer.missingTasksCapabilityError)))
            else
              runTaskStatusListen(req, requestedIds, emit)

  private def runTaskStatusListen(
      req: JsonRpcMessage.Request,
      requestedIds: List[NonEmptyString],
      emit: NotificationSink[F]
  ): F[Option[JsonRpcMessage]] =
    val subMeta = Some(NotificationMeta(subscriptionId = Some(req.id)))

    def taskNotification(params: TaskStatusNotificationParams): JsonRpcMessage.Notification =
      JsonRpcMessage.Notification(TaskMethod.Notification, Some(params.asJson))

    store.subscribeTransitions.use { transitions =>
      for
        // Authorize requested taskIds AFTER registering the transition subscription so no transition is missed.
        checked <- requestedIds.traverse(id => store.get(id, owner).map(_.map(id -> _)))
        authorized = checked.flatten
        ackedIds   = authorized.map(_._1)
        initialEmits = authorized.collect {
          case (_, snap) if snap.status.isTerminal || snap.status == TaskStatus.InputRequired =>
            TaskStatusNotificationParams.fromGetTaskResult(snap, subMeta)
        }
        initialSnapshots: Map[String, (TaskStatus, Iso8601Timestamp, Option[String])] = authorized.collect {
          case (id, snap) if !snap.status.isTerminal =>
            (id: String) -> (snap.status, snap.lastUpdatedAt, snap.statusMessage.map(identity[String]))
        }.toMap
        activeRef <- Ref.of[F, Map[String, (TaskStatus, Iso8601Timestamp, Option[String])]](initialSnapshots)
        ackedRef  <- Ref.of[F, Boolean](false)
        ackGate   <- Deferred[F, Unit]

        defaultAckNotif = new JsonRpcMessage.Notification(
          Method.SubscriptionsAcknowledged.wire.assume[Not[Empty]],
          Some(
            SubscriptionsAcknowledgedParams(
              notifications = SubscriptionFilter(taskIds = Option.when(ackedIds.nonEmpty)(ackedIds)),
              _meta = subMeta
            ).asJson
          )
        )

        interceptEmit: NotificationSink[F] = n =>
          if (n.method: String) == Method.SubscriptionsAcknowledged.wire then
            val augmented = n.copy(params = TaskServer.setAcknowledgedTaskIds(n.params, ackedIds))
            emit(augmented) *> ackedRef.set(true) *> ackGate.complete(()).void
          else emit(n)

        streamTaskUpdates: F[Unit] =
          ackGate.get *>
            initialEmits.traverse_(p => emit(taskNotification(p))) *>
            activeRef.get.flatMap { initialActive =>
              if initialActive.isEmpty then Temporal[F].unit
              else
                transitions
                  .evalMap { rec =>
                    if !rec.visibleTo(owner) then Temporal[F].pure((None: Option[TaskStatusNotificationParams], false))
                    else
                      val recTs  = Iso8601Timestamp.fromEpochMillis(rec.lastUpdatedAt)
                      val recMsg = rec.statusMessage.filter(_.nonEmpty)
                      activeRef.modify { active =>
                        active.get(rec.taskId) match
                          case None =>
                            (active, (None, active.isEmpty))
                          case Some((prevStatus, prevTs, prevMsg)) =>
                            val duplicate =
                              rec.status == prevStatus && recTs == prevTs && recMsg == prevMsg
                            if duplicate then (active, (None, active.isEmpty))
                            else
                              val nextActive =
                                if rec.status.isTerminal then active - rec.taskId
                                else active.updated(rec.taskId, (rec.status, recTs, recMsg))
                              (nextActive, (Some(rec.toStatusNotification(Some(req.id))), nextActive.isEmpty))
                      }
                  }
                  .evalTap { case (maybeNotif, _) =>
                    maybeNotif.traverse_(p => emit(taskNotification(p)))
                  }
                  .takeWhile { case (_, allDone) => !allDone }
                  .compile
                  .drain
            }

        result <- Temporal[F].bracketCase(Concurrent[F].start(streamTaskUpdates)) { taskFiber =>
          underlying.handleEmitting(req, interceptEmit).flatMap {
            case Some(JsonRpcMessage.Failure(_, err)) if err.code == ErrorCode.MethodNotFound =>
              // Underlying server has no SubscriptionProvider; TaskServer owns the stream.
              emit(defaultAckNotif) *>
                ackGate.complete(()).void *>
                taskFiber.joinWithNever.as(
                  Some(JsonRpcMessage.Success(req.id, SubscriptionsListenResult(req.id).asJson))
                )
            case Some(success @ JsonRpcMessage.Success(_, _)) =>
              ackedRef.get.flatMap {
                case true =>
                  // Underlying ran its own acknowledged stream and finished.
                  taskFiber.cancel.as(Some(success))
                case false =>
                  // Underlying answered immediately without emitting acknowledged.
                  emit(defaultAckNotif) *>
                    ackGate.complete(()).void *>
                    taskFiber.joinWithNever.as(Some(success))
              }
            case other =>
              taskFiber.cancel.as(other)
          }
        } { (taskFiber, _) =>
          taskFiber.cancel
        }
      yield result
    }

  private def handleGetTask(id: RequestId, params: Option[Json]): F[Option[JsonRpcMessage]] =
    withTaskParams[GetTaskParams](id, params) { p =>
      store.get(p.taskId, owner).map {
        case Some(snapshot) =>
          Some(JsonRpcMessage.Success(id, snapshot.asJson))
        case None =>
          Some(JsonRpcMessage.Failure(Some(id), JsonRpcError(ErrorCode.InvalidParams, s"Task '${p.taskId}' not found".assume[Not[Empty]])))
      }
    }

  private def handleCancelTask(id: RequestId, params: Option[Json]): F[Option[JsonRpcMessage]] =
    withTaskParams[CancelTaskParams](id, params) { p =>
      store.cancel(p.taskId, owner).map {
        case Some(res) =>
          Some(JsonRpcMessage.Success(id, res.asJson))
        case None =>
          Some(JsonRpcMessage.Failure(Some(id), JsonRpcError(ErrorCode.InvalidParams, s"Task '${p.taskId}' not found".assume[Not[Empty]])))
      }
    }

  private def handleUpdateTask(id: RequestId, params: Option[Json]): F[Option[JsonRpcMessage]] =
    withTaskParams[UpdateTaskParams](id, params) { p =>
      store.update(p.taskId, p.inputResponses, owner).map {
        case Some(res) =>
          Some(JsonRpcMessage.Success(id, res.asJson))
        case None =>
          Some(JsonRpcMessage.Failure(Some(id), JsonRpcError(ErrorCode.InvalidParams, s"Task '${p.taskId}' not found".assume[Not[Empty]])))
      }
    }

  private def handleToolsCall(req: JsonRpcMessage.Request, emit: NotificationSink[F]): F[Option[JsonRpcMessage]] =
    val toolName           = req.params.flatMap(_.hcursor.get[String]("name").toOption).getOrElse("")
    val clientAcceptsTasks = hasTasksCapability(req.params)
    val askingTool         = asking.get(toolName)
    val isTaskTool         = askingTool.isDefined || taskTools.contains(toolName)

    if clientAcceptsTasks && isTaskTool then
      req.params.getOrElse(Json.obj()).as[CallToolParams] match
        case Left(failure) =>
          Temporal[F].pure(Some(invalidParams(req.id, failure)))
        case Right(params) =>
          McpServer.checkVersion(params._meta) match
            case Left(error) =>
              Temporal[F].pure(Some(JsonRpcMessage.Failure(Some(req.id), error)))
            case Right(_) =>
              // A resumable tool's call is kept, to run it again after a restart; nothing else is.
              val kept = askingTool.collect { case tool if tool.resumable => params.copy(requestState = None, inputResponses = None) }
              inBackground(req, kept, taskId =>
                askingTool match
                  case Some(tool) => runAsking(req.id, tool, params, taskId)
                  case None       => underlying.handle(req)
              )
    else
      // Plain synchronous execution for non-task tools or non-task clients
      underlying.handleEmitting(req, emit)

  private def runAsking(id: RequestId, tool: TaskTool[F], params: CallToolParams, taskId: String): F[Option[JsonRpcMessage]] =
    TaskContext(taskId, store).flatMap(tool.run(params, _)).map(r => Some(JsonRpcMessage.Success(id, r.asJson)))

  /** Starts `run` on a fiber as a new task, answering at once with its handle. */
  private def inBackground(
      req: JsonRpcMessage.Request,
      call: Option[CallToolParams],
      run: String => F[Option[JsonRpcMessage]]
  ): F[Option[JsonRpcMessage]] =
    for
      bytes <- random.nextBytes(16)
      taskId = "task-" + bytes.map(b => f"${b & 0xff}%02x").mkString
      cancelGate <- Deferred[F, F[Unit]]
      createRes  <- store.create(taskId, defaultPollIntervalMs, defaultTtlMs, cancelGate.get.flatten, owner, call)
      _          <- supervise(req, taskId, run(taskId), cancelGate)
    yield Some(JsonRpcMessage.Success(req.id, createRes.asJson))

  /** Runs a task's work on a fiber, recording how it ends, and opens `cancelGate` onto that fiber. */
  private def supervise(
      req: JsonRpcMessage,
      taskId: String,
      work: F[Option[JsonRpcMessage]],
      cancelGate: Deferred[F, F[Unit]]
  ): F[Unit] =
    Concurrent[F].start {
      work.flatMap {
        case Some(JsonRpcMessage.Success(_, resJson)) =>
          resJson.as[CallToolResult] match
            case Right(callResult) => store.complete(taskId, callResult)
            case Left(_)           => store.fail(taskId, JsonRpcError(ErrorCode.InternalError, "Tool output malformed"))
        case Some(JsonRpcMessage.Failure(_, err)) =>
          store.fail(taskId, err)
        case _ =>
          store.fail(taskId, JsonRpcError(ErrorCode.InternalError, "Tool produced no result"))
      }.handleErrorWith {
        // As for a request: an McpException is the answer; anything else
        // goes to the hook and reaches the client as -32603, no detail.
        case McpException(rpc) => store.fail(taskId, rpc)
        case err =>
          hook(req, err).handleError(_ => ()) *>
            store.fail(taskId, JsonRpcError(ErrorCode.InternalError, "internal error"))
      }
    }.flatMap(fiber => cancelGate.complete(fiber.cancel).void)

  /** After a restart over a journaled store ([[TaskStore.journaled]]), every
    * task the store holds unfinished has no fiber. A resumable [[TaskTool]]'s
    * task runs again with the call that started it, its finished steps
    * returning their recorded results; any other fails, saying the server
    * restarted. Call it once, before serving.
    */
  def recover: F[Unit] =
    store.unattachedUnfinished.flatMap(_.traverse_ { task =>
      task.call.flatMap(call => asking.get(call.name).filter(_.resumable).map((call, _))) match
        case Some((call, tool)) =>
          val req = JsonRpcMessage.Request(RequestId.Text(s"recover-${task.taskId}".assume[Not[Empty]]), "tools/call", Some(call.asJson))
          Deferred[F, F[Unit]].flatMap { cancelGate =>
            store.tryAttach(task.taskId, cancelGate.get.flatten).flatMap {
              case true =>
                supervise(req, task.taskId, runAsking(RequestId.Text(s"recover-${task.taskId}".assume[Not[Empty]]), tool, call, task.taskId), cancelGate)
              case false =>
                Temporal[F].unit
            }
          }
        case None =>
          store.fail(task.taskId, JsonRpcError(ErrorCode.InternalError, "the server restarted while this task ran"))
    })

  private def handleDiscover(req: JsonRpcMessage.Request): F[Option[JsonRpcMessage]] =
    underlying.handle(req).map {
      case Some(JsonRpcMessage.Success(id, json)) =>
        // Add io.modelcontextprotocol/tasks to the server's extensions, creating them if it declared none.
        val updated = json.hcursor.downField("capabilities").withFocus(_.mapObject { capabilities =>
          val extensions = capabilities("extensions").flatMap(_.asObject).getOrElse(JsonObject.empty)
          capabilities.add("extensions", Json.fromJsonObject(extensions.add(CapabilityName, Json.obj())))
        }).top.getOrElse(json)
        Some(JsonRpcMessage.Success(id, updated))
      case other => other
    }

  private def hasTasksCapability(params: Option[Json]): Boolean =
    params.flatMap(_.hcursor.downField("_meta").focus).exists { meta =>
      meta.hcursor.downField("io.modelcontextprotocol/clientCapabilities").downField("extensions").downField(CapabilityName).succeeded ||
      meta.hcursor.downField("clientCapabilities").downField("extensions").downField(CapabilityName).succeeded ||
      meta.hcursor.downField(CapabilityName).succeeded
    }

object TaskServer:

  private val missingTasksCapabilityError: JsonRpcError =
    JsonRpcError(
      ErrorCode.MissingRequiredClientCapability,
      "Missing required client capability",
      Some(
        Json.obj(
          "requiredCapabilities" -> Json.obj(
            "extensions" -> Json.obj(
              (CapabilityName: String) -> Json.obj()
            )
          )
        )
      )
    )

  private def setAcknowledgedTaskIds(params: Option[Json], ackedIds: List[NonEmptyString]): Option[Json] =
    params.map { json =>
      json.hcursor
        .downField("notifications")
        .withFocus(_.mapObject { obj =>
          if ackedIds.nonEmpty then obj.add("taskIds", Json.arr(ackedIds.map(id => Json.fromString(id))*))
          else obj.remove("taskIds")
        })
        .top
        .getOrElse(json)
    }

  def apply[F[_]: {Temporal, ApplicativeThrow}](
      underlying: ServerHandler[F],
      store: TaskStore[F],
      random: SecureRandom[F],
      taskTools: Set[String] = Set.empty,
      defaultPollIntervalMs: Long = 1000L,
      defaultTtlMs: Long = 300000L,
      owner: Option[String] = None,
      onUnhandled: Option[OnUnhandled[F]] = None,
      inputTools: List[TaskTool[F]] = Nil
  ): TaskServer[F] =
    new TaskServer[F](underlying, store, random, taskTools, defaultPollIntervalMs, defaultTtlMs, owner, onUnhandled, inputTools)
