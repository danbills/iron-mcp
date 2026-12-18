package ironmcp
package tasks

import cats.effect.{Deferred, IO, Ref}
import cats.effect.std.SecureRandom
import io.circe.*
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import ironmcp.tasks.TaskModels.*
import munit.CatsEffectSuite

import scala.concurrent.duration.*

class TaskServerSuite extends CatsEffectSuite:

  final case class SlowReportArgs(seconds: Int) derives Decoder, JsonSchemaOf

  private val slowReportTool = McpTool[SlowReportArgs]("generate_report", "Generates report slowly.") { args =>
    IO.sleep(args.seconds.seconds).as(s"Report generated after ${args.seconds}s.")
  }

  private val syncEchoTool = McpTool[SlowReportArgs]("quick_echo", "Fast echo.") { args =>
    IO.pure(s"Echo: ${args.seconds}")
  }

  private val serverInfo = Implementation(name = "test-tasks-server", version = "1.0.0")

  private val baseMeta = RequestMeta(
    protocolVersion = LatestProtocolVersion,
    clientCapabilities = ClientCapabilities()
  ).asJson

  private val tasksMeta = RequestMeta(
    protocolVersion = LatestProtocolVersion,
    clientCapabilities = ClientCapabilities(
      extensions = Some(Map(CapabilityName -> JsonObject.empty))
    )
  ).asJson

  /** The result of a reply that succeeded; anything else fails the test. */
  private def resultOf(reply: Option[JsonRpcMessage]): Json = reply match
    case Some(JsonRpcMessage.Success(_, result)) => result
    case other                                    => fail(s"expected a result, got $other")

  private def taskIdOf(reply: Option[JsonRpcMessage]): String =
    resultOf(reply).hcursor.get[String]("taskId").fold(fail("the result has no taskId", _), identity)

  private def setupServer: IO[TaskServer[IO]] =
    for
      random <- SecureRandom.javaSecuritySecureRandom[IO]
      store <- TaskStore.inMemory[IO](defaultPollIntervalMs = 50L)
      baseServer = McpServer[IO](
        info = serverInfo,
        tools = Some(ToolSet.of(slowReportTool, syncEchoTool))
      )
      taskServer = TaskServer[IO](
        underlying = baseServer,
        store = store,
        random = random,
        taskTools = Set("generate_report"),
        defaultPollIntervalMs = 50L
      )
    yield taskServer

  test("server/discover advertises io.modelcontextprotocol/tasks capability"):
    for
      server <- setupServer
      req = JsonRpcMessage.Request(
        id = RequestId.Num(1L),
        method = "server/discover",
        params = Some(Json.obj("_meta" -> baseMeta))
      )
      res <- server.handle(req)
      _ = assert(res.isDefined)
      json = resultOf(res)
      extensions = json.hcursor.downField("capabilities").downField("extensions")
      _ = assert(extensions.downField("io.modelcontextprotocol/tasks").succeeded)
    yield ()

  test("plain tool call from client without tasks capability executes synchronously"):
    for
      server <- setupServer
      req = JsonRpcMessage.Request(
        id = RequestId.Num(2L),
        method = "tools/call",
        params = Some(
          Json.obj(
            "name" -> "quick_echo".asJson,
            "arguments" -> Json.obj("seconds" -> 42.asJson),
            "_meta" -> baseMeta
          )
        )
      )
      res <- server.handle(req)
      _ = assert(res.isDefined)
      json = resultOf(res)
      _ = assertEquals(json.hcursor.get[String]("resultType"), Right("complete"))
      content = json.hcursor.downField("content").downArray.get[String]("text")
      _ = assertEquals(content, Right("Echo: 42"))
    yield ()

  test("task tool call from task-capable client returns CreateTaskResult and completes in background"):
    for
      server <- setupServer
      req = JsonRpcMessage.Request(
        id = RequestId.Num(3L),
        method = "tools/call",
        params = Some(
          Json.obj(
            "name" -> "generate_report".asJson,
            "arguments" -> Json.obj("seconds" -> 0.asJson),
            "_meta" -> tasksMeta
          )
        )
      )
      res <- server.handle(req)
      _ = assert(res.isDefined)
      json = resultOf(res)
      _ = assertEquals(json.hcursor.get[String]("resultType"), Right("task"))
      taskId = json.hcursor.get[String]("taskId").fold(fail("the result has no taskId", _), identity)
      _ = assertEquals(json.hcursor.get[TaskStatus]("status"), Right(TaskStatus.Working))
      _ = assert(json.hcursor.get[Iso8601Timestamp]("createdAt").isRight)
      _ = assert(json.hcursor.get[Iso8601Timestamp]("lastUpdatedAt").isRight)

      // Wait a moment for the background fiber to complete
      _ <- IO.sleep(500.millis)

      // Poll tasks/get
      getReq = JsonRpcMessage.Request(
        id = RequestId.Num(4L),
        method = "tasks/get",
        params = Some(Json.obj("taskId" -> taskId.asJson, "_meta" -> tasksMeta))
      )
      getRes <- server.handle(getReq)
      _ = assert(getRes.isDefined)
      getJson = resultOf(getRes)
      _ = assertEquals(getJson.hcursor.get[String]("resultType"), Right("complete"))
      _ = assertEquals(getJson.hcursor.get[TaskStatus]("status"), Right(TaskStatus.Completed))
      _ = assertEquals(getJson.hcursor.get[Iso8601Timestamp]("createdAt"), json.hcursor.get[Iso8601Timestamp]("createdAt"))
      _ = assert(getJson.hcursor.get[Iso8601Timestamp]("lastUpdatedAt").isRight)
      text = getJson.hcursor.downField("result").downField("content").downArray.get[String]("text")
      _ = assertEquals(text, Right("Report generated after 0s."))
    yield ()

  test("cooperative cancellation cancels the background task"):
    for
      server <- setupServer
      req = JsonRpcMessage.Request(
        id = RequestId.Num(5L),
        method = "tools/call",
        params = Some(
          Json.obj(
            "name" -> "generate_report".asJson,
            "arguments" -> Json.obj("seconds" -> 60.asJson), // slow task (60s)
            "_meta" -> tasksMeta
          )
        )
      )
      res <- server.handle(req)
      taskId = taskIdOf(res)

      // Request cancellation
      cancelReq = JsonRpcMessage.Request(
        id = RequestId.Num(6L),
        method = "tasks/cancel",
        params = Some(Json.obj("taskId" -> taskId.asJson, "_meta" -> tasksMeta))
      )
      cancelRes <- server.handle(cancelReq)
      _ = assert(cancelRes.isDefined)
      cancelJson = resultOf(cancelRes)
      _ = assertEquals(cancelJson.asObject.map(_.keys.toSet), Some(Set("resultType")))
      _ = assertEquals(cancelJson.hcursor.get[String]("resultType"), Right("complete"))

      // Poll tasks/get to verify status is Cancelled
      getReq = JsonRpcMessage.Request(
        id = RequestId.Num(7L),
        method = "tasks/get",
        params = Some(Json.obj("taskId" -> taskId.asJson, "_meta" -> tasksMeta))
      )
      getRes <- server.handle(getReq)
      getJson = resultOf(getRes)
      _ = assertEquals(getJson.hcursor.get[String]("resultType"), Right("complete"))
      _ = assertEquals(getJson.hcursor.get[TaskStatus]("status"), Right(TaskStatus.Cancelled))
    yield ()

  test("a background task that throws goes to onUnhandled and fails with -32603, no detail"):
    // An underlying handler that throws, as a provider bug would.
    val throwing = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = IO.raiseError(RuntimeException("db password is hunter2"))
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] = handle(message)
    for
      seen   <- IO.ref(List.empty[String])
      random <- SecureRandom.javaSecuritySecureRandom[IO]
      store  <- TaskStore.inMemory[IO](defaultPollIntervalMs = 50L)
      server = TaskServer[IO](
        underlying = throwing,
        store = store,
        random = random,
        taskTools = Set("generate_report"),
        onUnhandled = Some((_, error) => seen.update(error.getMessage :: _))
      )
      res <- server.handle(
        JsonRpcMessage.Request(
          id = RequestId.Num(5L),
          method = "tools/call",
          params = Some(Json.obj("name" -> "generate_report".asJson, "arguments" -> Json.obj("seconds" -> 0.asJson), "_meta" -> tasksMeta))
        )
      )
      taskId = taskIdOf(res)
      _ <- IO.sleep(200.millis)
      getRes <- server.handle(
        JsonRpcMessage.Request(RequestId.Num(6L), "tasks/get", Some(Json.obj("taskId" -> taskId.asJson, "_meta" -> tasksMeta)))
      )
      hooked <- seen.get
    yield
      val snapshot = resultOf(getRes)
      assertEquals(snapshot.hcursor.get[TaskStatus]("status"), Right(TaskStatus.Failed))
      assertEquals(snapshot.hcursor.downField("error").get[Int]("code"), Right(-32603))
      assert(!snapshot.noSpaces.contains("hunter2"))
      assertEquals(hooked, List("db password is hunter2"))

  test("TaskServer handles invalid params, tasks/update, notifications, handleRecovering, and underlying failure shapes"):
    import cats.syntax.all.*
    import io.circe.syntax.*
    val custom = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = message match
        case JsonRpcMessage.Request(id, "initialize", _) =>
          IO.pure(Some(JsonRpcMessage.Success(id, Json.obj("capabilities" -> Json.obj("extensions" -> Json.obj("other" -> Json.obj()))))))
        case JsonRpcMessage.Request(id, "tools/call", Some(p)) =>
          p.hcursor.get[String]("name").getOrElse("") match
            case "malformed" => IO.pure(Some(JsonRpcMessage.Success(id, Json.obj("bad" -> true.asJson))))
            case "rpc_fail"  => IO.pure(Some(JsonRpcMessage.Failure(Some(id), JsonRpcError(ErrorCode.InvalidParams, "bad arg"))))
            case "empty"     => IO.pure(None)
            case "mcp_err"   => IO.raiseError(ironmcp.server.McpException.resourceNotFound("r"))
            case _           => IO.pure(Some(JsonRpcMessage.Success(id, CallToolResult(Nil).asJson)))
        case _ => IO.pure(None)
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] = handle(message)

    for
      random <- SecureRandom.javaSecuritySecureRandom[IO]
      store  <- TaskStore.inMemory[IO](defaultPollIntervalMs = 50L)
      server = TaskServer[IO](
        underlying = custom,
        store = store,
        random = random,
        taskTools = Set("malformed", "rpc_fail", "empty", "mcp_err")
      )
      badGet    <- server.handle(JsonRpcMessage.Request(RequestId.Num(1), "tasks/get", Some(Json.obj())))
      badCancel <- server.handle(JsonRpcMessage.Request(RequestId.Num(2), "tasks/cancel", Some(Json.obj())))
      missCancel<- server.handle(JsonRpcMessage.Request(RequestId.Num(3), "tasks/cancel", Some(Json.obj("taskId" -> "nope".asJson, "_meta" -> tasksMeta))))
      badUpdate <- server.handle(JsonRpcMessage.Request(RequestId.Num(4), "tasks/update", Some(Json.obj())))
      missUpdate<- server.handle(JsonRpcMessage.Request(RequestId.Num(5), "tasks/update", Some(Json.obj("taskId" -> "nope".asJson, "inputResponses" -> Json.obj(), "_meta" -> tasksMeta))))
      _         <- store.create("t-upd", 50L, 10000L, IO.unit, None)
      _         <- store.requireInput("t-upd", Map.empty)
      okUpdate  <- server.handle(JsonRpcMessage.Request(RequestId.Num(6), "tasks/update", Some(Json.obj("taskId" -> "t-upd".asJson, "inputResponses" -> Json.obj(), "_meta" -> tasksMeta))))
      disc      <- server.handleRecovering(JsonRpcMessage.Request(RequestId.Num(7), "initialize", None))
      notif     <- server.handle(JsonRpcMessage.Notification("notifications/cancelled", None))
      otherReq  <- server.handle(JsonRpcMessage.Request(RequestId.Num(8), "ping", None))
      r1 <- server.handle(JsonRpcMessage.Request(RequestId.Num(9), "tools/call", Some(Json.obj("name" -> "malformed".asJson, "_meta" -> tasksMeta))))
      r2 <- server.handle(JsonRpcMessage.Request(RequestId.Num(10), "tools/call", Some(Json.obj("name" -> "rpc_fail".asJson, "_meta" -> tasksMeta))))
      r3 <- server.handle(JsonRpcMessage.Request(RequestId.Num(11), "tools/call", Some(Json.obj("name" -> "empty".asJson, "_meta" -> tasksMeta))))
      r4 <- server.handle(JsonRpcMessage.Request(RequestId.Num(12), "tools/call", Some(Json.obj("name" -> "mcp_err".asJson, "_meta" -> tasksMeta))))
      _  <- IO.sleep(150.millis)
      tIds = List(r1, r2, r3, r4).map(taskIdOf(_))
      snaps <- tIds.traverse(id => store.get(id, None))
    yield
      assert(badGet.exists(_.isInstanceOf[JsonRpcMessage.Failure]))
      assert(badCancel.exists(_.isInstanceOf[JsonRpcMessage.Failure]))
      assert(missCancel.exists(_.isInstanceOf[JsonRpcMessage.Failure]))
      assert(badUpdate.exists(_.isInstanceOf[JsonRpcMessage.Failure]))
      assert(missUpdate.exists(_.isInstanceOf[JsonRpcMessage.Failure]))
      assert(okUpdate.exists(_.isInstanceOf[JsonRpcMessage.Success]))
      assert(resultOf(disc).hcursor.downField("capabilities").downField("extensions").downField("other").succeeded)
      assertEquals(notif, None)
      assertEquals(otherReq, None)
      assert(snaps.forall(_.exists(_.status == TaskStatus.Failed)))

  test("TaskServer defaults, discover without extensions, and discover failure passthrough"):
    val minimal = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = message match
        case JsonRpcMessage.Request(id, m, _) if (m: String) == Method.Discover.wire =>
          IO.pure(Some(JsonRpcMessage.Success(id, Json.obj("capabilities" -> Json.obj()))))
        case _ => IO.pure(None)
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] = handle(message)
    for
      random <- SecureRandom.javaSecuritySecureRandom[IO]
      store  <- TaskStore.inMemory[IO]()
      srv    = TaskServer[IO](minimal, store, random)
      d1     <- srv.handle(JsonRpcMessage.Request(RequestId.Num(1), "server/discover", None))
      d2     <- srv.handleRecovering(JsonRpcMessage.Request(RequestId.Num(2), "ping", None))
    yield
      assert(resultOf(d1).hcursor.downField("capabilities").downField("extensions").downField(CapabilityName).succeeded)
      assertEquals(d2, None)

  test("tasks/get, tasks/cancel, and tasks/update validate _meta and protocolVersion matching McpServer"):
    val oldMeta = RequestMeta(
      protocolVersion = "2025-11-25",
      clientCapabilities = ClientCapabilities(extensions = Some(Map(CapabilityName -> JsonObject.empty)))
    ).asJson

    def errorCodeOf(reply: Option[JsonRpcMessage]): Option[Int] = reply match
      case Some(JsonRpcMessage.Failure(_, err)) => Some(err.code.code)
      case _                                    => None

    for
      server <- setupServer
      _      <- server.store.create("t-meta", 50L, 60000L, IO.unit, None)
      _      <- server.store.requireInput("t-meta", Map.empty)
      // Missing _meta -> -32602
      noMetaGet    <- server.handle(JsonRpcMessage.Request(RequestId.Num(1), "tasks/get", Some(Json.obj("taskId" -> "t-meta".asJson))))
      noMetaCancel <- server.handle(JsonRpcMessage.Request(RequestId.Num(2), "tasks/cancel", Some(Json.obj("taskId" -> "t-meta".asJson))))
      noMetaUpdate <- server.handle(JsonRpcMessage.Request(RequestId.Num(3), "tasks/update", Some(Json.obj("taskId" -> "t-meta".asJson))))
      // Unsupported protocolVersion -> -32022
      badVerGet    <- server.handle(JsonRpcMessage.Request(RequestId.Num(4), "tasks/get", Some(Json.obj("taskId" -> "t-meta".asJson, "_meta" -> oldMeta))))
      badVerCancel <- server.handle(JsonRpcMessage.Request(RequestId.Num(5), "tasks/cancel", Some(Json.obj("taskId" -> "t-meta".asJson, "_meta" -> oldMeta))))
      badVerUpdate <- server.handle(JsonRpcMessage.Request(RequestId.Num(6), "tasks/update", Some(Json.obj("taskId" -> "t-meta".asJson, "_meta" -> oldMeta))))
      // Valid _meta with omitted inputResponses succeeds
      okUpdate     <- server.handle(JsonRpcMessage.Request(RequestId.Num(7), "tasks/update", Some(Json.obj("taskId" -> "t-meta".asJson, "_meta" -> tasksMeta))))
      // Empty taskId -> -32602 (InvalidParams)
      emptyGet     <- server.handle(JsonRpcMessage.Request(RequestId.Num(8), "tasks/get", Some(Json.obj("taskId" -> "".asJson, "_meta" -> tasksMeta))))
      emptyCancel  <- server.handle(JsonRpcMessage.Request(RequestId.Num(9), "tasks/cancel", Some(Json.obj("taskId" -> "".asJson, "_meta" -> tasksMeta))))
      emptyUpdate  <- server.handle(JsonRpcMessage.Request(RequestId.Num(10), "tasks/update", Some(Json.obj("taskId" -> "".asJson, "_meta" -> tasksMeta))))
    yield
      assertEquals(errorCodeOf(noMetaGet), Some(-32602))
      assertEquals(errorCodeOf(noMetaCancel), Some(-32602))
      assertEquals(errorCodeOf(noMetaUpdate), Some(-32602))
      assertEquals(errorCodeOf(emptyGet), Some(-32602))
      assertEquals(errorCodeOf(emptyCancel), Some(-32602))
      assertEquals(errorCodeOf(emptyUpdate), Some(-32602))
      assertEquals(errorCodeOf(badVerGet), Some(-32022))
      assertEquals(errorCodeOf(badVerCancel), Some(-32022))
      assertEquals(errorCodeOf(badVerUpdate), Some(-32022))
      badVerGet match
        case Some(JsonRpcMessage.Failure(_, err)) =>
          assertEquals(err.data.flatMap(_.hcursor.get[String]("requested").toOption), Some("2025-11-25"))
          assertEquals(err.data.flatMap(_.hcursor.get[List[String]]("supported").toOption), Some(List(LatestProtocolVersion: String)))
        case other => fail(s"expected Failure, got $other")
      assertEquals(resultOf(okUpdate).asObject.map(_.keys.toSet), Some(Set("resultType")))
      assertEquals(resultOf(okUpdate).hcursor.get[String]("resultType"), Right("complete"))

  test("tools/call rejects unsupported protocolVersion and invalid/missing _meta before creating background tasks for both taskTools and inputTools"):
    val oldTasksMeta = RequestMeta(
      protocolVersion = "2025-11-25",
      clientCapabilities = ClientCapabilities(extensions = Some(Map(CapabilityName -> JsonObject.empty)))
    ).asJson
    // Shorthand tasks capability in _meta but missing required protocolVersion/clientCapabilities
    val incompleteTasksMeta = Json.obj(CapabilityName -> Json.obj())

    def errorCodeOf(reply: Option[JsonRpcMessage]): Option[Int] = reply match
      case Some(JsonRpcMessage.Failure(_, err)) => Some(err.code.code)
      case _                                    => None

    val askTool = TaskTool[IO, SlowReportArgs]("ask_report", "Asks before reporting.") { (args, _) =>
      IO.pure(s"Asked: ${args.seconds}")
    }

    for
      random <- SecureRandom.javaSecuritySecureRandom[IO]
      store  <- TaskStore.inMemory[IO](defaultPollIntervalMs = 50L)
      baseServer = McpServer[IO](
        info = serverInfo,
        tools = Some(ToolSet.of(slowReportTool, askTool.mcpTool))
      )
      server = TaskServer[IO](
        underlying = baseServer,
        store = store,
        random = random,
        taskTools = Set("generate_report"),
        defaultPollIntervalMs = 50L,
        inputTools = List(askTool)
      )
      // taskTools: bad protocolVersion -> -32022, no task created
      badVerTask <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(1),
          "tools/call",
          Some(Json.obj("name" -> "generate_report".asJson, "arguments" -> Json.obj("seconds" -> 0.asJson), "_meta" -> oldTasksMeta))
        )
      )
      // taskTools: incomplete _meta declaring tasks -> -32602, no task created
      badMetaTask <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(2),
          "tools/call",
          Some(Json.obj("name" -> "generate_report".asJson, "arguments" -> Json.obj("seconds" -> 0.asJson), "_meta" -> incompleteTasksMeta))
        )
      )
      // taskTools: missing _meta -> -32602, no task created
      noMetaTask <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(3),
          "tools/call",
          Some(Json.obj("name" -> "generate_report".asJson, "arguments" -> Json.obj("seconds" -> 0.asJson)))
        )
      )
      // inputTools: bad protocolVersion -> -32022, no task created
      badVerInput <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(4),
          "tools/call",
          Some(Json.obj("name" -> "ask_report".asJson, "arguments" -> Json.obj("seconds" -> 0.asJson), "_meta" -> oldTasksMeta))
        )
      )
      // inputTools: incomplete _meta declaring tasks -> -32602, no task created
      badMetaInput <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(5),
          "tools/call",
          Some(Json.obj("name" -> "ask_report".asJson, "arguments" -> Json.obj("seconds" -> 0.asJson), "_meta" -> incompleteTasksMeta))
        )
      )
      // inputTools: missing _meta -> -32602, no task created
      noMetaInput <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(6),
          "tools/call",
          Some(Json.obj("name" -> "ask_report".asJson, "arguments" -> Json.obj("seconds" -> 0.asJson)))
        )
      )
      unfinished <- store.unfinished
    yield
      assertEquals(errorCodeOf(badVerTask), Some(-32022))
      assertEquals(errorCodeOf(badMetaTask), Some(-32602))
      assertEquals(errorCodeOf(noMetaTask), Some(-32602))
      assertEquals(errorCodeOf(badVerInput), Some(-32022))
      assertEquals(errorCodeOf(badMetaInput), Some(-32602))
      assertEquals(errorCodeOf(noMetaInput), Some(-32602))
      assertEquals(unfinished, Nil)

  test("tasks/cancel and tasks/update return -32602 for expired finished tasks"):
    def errorCodeOf(reply: Option[JsonRpcMessage]): Option[Int] = reply match
      case Some(JsonRpcMessage.Failure(_, err)) => Some(err.code.code)
      case _                                    => None

    for
      server <- setupServer
      _      <- server.store.create("t-exp", 50L, 20L, IO.unit, None)
      _      <- server.store.complete("t-exp", CallToolResult.text("done"))
      _      <- IO.sleep(50.millis)
      getExp <- server.handle(JsonRpcMessage.Request(RequestId.Num(1), "tasks/get", Some(Json.obj("taskId" -> "t-exp".asJson, "_meta" -> tasksMeta))))
      canExp <- server.handle(JsonRpcMessage.Request(RequestId.Num(2), "tasks/cancel", Some(Json.obj("taskId" -> "t-exp".asJson, "_meta" -> tasksMeta))))
      updExp <- server.handle(JsonRpcMessage.Request(RequestId.Num(3), "tasks/update", Some(Json.obj("taskId" -> "t-exp".asJson, "inputResponses" -> Json.obj(), "_meta" -> tasksMeta))))
    yield
      assertEquals(errorCodeOf(getExp), Some(-32602))
      assertEquals(errorCodeOf(canExp), Some(-32602))
      assertEquals(errorCodeOf(updExp), Some(-32602))

  test("subscriptions/listen with taskIds streams acknowledged + live notifications/tasks until all watched tasks terminate"):
    val listenReqId = RequestId.Num(42L)
    val listenMeta = RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities(extensions = Some(Map(CapabilityName -> JsonObject.empty)))
    )
    for
      server  <- setupServer
      _       <- server.store.create("task-a", 50L, 60000L, IO.unit, None)
      _       <- server.store.create("task-b", 50L, 60000L, IO.unit, None)
      emitted <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      ackSeen <- Deferred[IO, Unit]
      emit: NotificationSink[IO] = n =>
        emitted.update(_ :+ n) *>
          (if (n.method: String) == Method.SubscriptionsAcknowledged.wire then ackSeen.complete(()).void else IO.unit)
      listenReq = JsonRpcMessage.Request(
        id = listenReqId,
        method = Method.SubscriptionsListen.wire.assume[Not[Empty]],
        params = Some(
          SubscriptionsListenParams(
            notifications = SubscriptionFilter(taskIds = Some(List("task-a", "task-b", "task-a"))),
            _meta = listenMeta
          ).asJson
        )
      )
      listenFiber <- server.handleEmitting(listenReq, emit).start
      _           <- ackSeen.get.timeout(2.seconds)
      _           <- server.store.setStatusMessage("task-a", "processing")
      _           <- server.store.requireInput("task-a", Map("confirm" -> Json.obj("method" -> "elicitation/create".asJson)))
      _           <- server.store.update("task-a", Map("confirm" -> Json.obj("action" -> "accept".asJson)), None)
      _           <- server.store.complete("task-a", CallToolResult.text("done-a"))
      _           <- server.store.cancel("task-b", None)
      reply       <- listenFiber.joinWithNever.timeout(2.seconds)
      notifs      <- emitted.get
    yield
      val res = resultOf(reply).as[SubscriptionsListenResult].fold(fail("SubscriptionsListenResult decode failed", _), identity)
      assertEquals(res.subscriptionId, listenReqId)

      assert(notifs.nonEmpty, "expected ack + task notifications")
      assertEquals(notifs.head.method: String, Method.SubscriptionsAcknowledged.wire)
      val ack = notifs.head.params
        .getOrElse(fail("missing ack params"))
        .as[SubscriptionsAcknowledgedParams]
        .fold(fail("ack decode failed", _), identity)
      assertEquals(ack.notifications.taskIds.map(_.map(identity[String])), Some(List("task-a", "task-b")))
      assertEquals(ack._meta.flatMap(_.subscriptionId), Some(listenReqId))

      val taskNotifs = notifs.tail
      assert(taskNotifs.forall(n => (n.method: String) == (TaskMethod.Notification: String)))
      // Verify no resultType on notifications/tasks wire JSON
      taskNotifs.foreach { n =>
        val pJson = n.params.getOrElse(fail("missing notification params"))
        assertEquals(pJson.hcursor.downField("resultType").focus, None)
      }
      val decoded = taskNotifs.map(n =>
        n.params
          .getOrElse(fail("missing notification params"))
          .as[TaskStatusNotificationParams]
          .fold(fail("TaskStatusNotificationParams decode failed", _), identity)
      )
      assert(decoded.forall(_._meta.flatMap(_.subscriptionId).contains(listenReqId)))
      assertEquals(
        decoded.map(p => (p.taskId: String, p.status, p.statusMessage.map(identity[String]))),
        List(
          ("task-a", TaskStatus.Working, Some("processing")),
          ("task-a", TaskStatus.InputRequired, Some("processing")),
          ("task-a", TaskStatus.Working, Some("processing")),
          ("task-a", TaskStatus.Completed, Some("processing")),
          ("task-b", TaskStatus.Cancelled, None)
        )
      )
      val completedText = decoded(3).result.flatMap(_.content.headOption).collect { case ContentBlock.Text(t, _, _) => t: String }
      assertEquals(completedText, Some("done-a"))

  test("subscriptions/listen emits initial state for already-terminal and already-input_required tasks without hanging"):
    val listenMeta = RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities(extensions = Some(Map(CapabilityName -> JsonObject.empty)))
    )
    for
      server <- setupServer
      _      <- server.store.create("t-done", 50L, 60000L, IO.unit, None)
      _      <- server.store.complete("t-done", CallToolResult.text("already finished"))
      _      <- server.store.create("t-ask", 50L, 60000L, IO.unit, None)
      _      <- server.store.requireInput("t-ask", Map("k" -> Json.obj()))

      // Already-terminal task finishes immediately after ack + single notification
      termNotifs <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      termReply <- server
        .handleEmitting(
          JsonRpcMessage.Request(
            RequestId.Text("sub-done"),
            Method.SubscriptionsListen.wire.assume[Not[Empty]],
            Some(SubscriptionsListenParams(SubscriptionFilter(taskIds = Some(List("t-done"))), listenMeta).asJson)
          ),
          n => termNotifs.update(_ :+ n)
        )
        .timeout(2.seconds)
      gotTerm <- termNotifs.get

      // Already-input_required task emits current input_required, then streams completion
      askNotifs <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      gotAskNotif <- Deferred[IO, Unit]
      askFiber <- server
        .handleEmitting(
          JsonRpcMessage.Request(
            RequestId.Text("sub-ask"),
            Method.SubscriptionsListen.wire.assume[Not[Empty]],
            Some(SubscriptionsListenParams(SubscriptionFilter(taskIds = Some(List("t-ask"))), listenMeta).asJson)
          ),
          n =>
            askNotifs.update(_ :+ n) *>
              (if (n.method: String) == (TaskMethod.Notification: String) then gotAskNotif.complete(()).void else IO.unit)
        )
        .start
      _        <- gotAskNotif.get.timeout(2.seconds)
      _        <- server.store.update("t-ask", Map("k" -> Json.True), None)
      _        <- server.store.complete("t-ask", CallToolResult.text("answered"))
      _        <- askFiber.joinWithNever.timeout(2.seconds)
      gotAsk   <- askNotifs.get
    yield
      assert(resultOf(termReply).as[SubscriptionsListenResult].isRight)
      assertEquals(gotTerm.map(_.method: String), List(Method.SubscriptionsAcknowledged.wire, TaskMethod.Notification: String))
      val termParam = gotTerm(1).params.getOrElse(fail("missing")).as[TaskStatusNotificationParams].fold(fail("decode", _), identity)
      assertEquals(termParam.status, TaskStatus.Completed)
      assertEquals(termParam._meta.flatMap(_.subscriptionId), Some(RequestId.Text("sub-done")))

      val askStatuses = gotAsk.tail.map(
        _.params.getOrElse(fail("missing")).as[TaskStatusNotificationParams].fold(fail("decode", _), identity).status
      )
      assertEquals(askStatuses, List(TaskStatus.InputRequired, TaskStatus.Working, TaskStatus.Completed))

  test("subscriptions/listen enforces owner isolation and never leaks another owner's task updates"):
    val listenMeta = RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities(extensions = Some(Map(CapabilityName -> JsonObject.empty)))
    )
    for
      base   <- setupServer
      alice   = base.forOwner(Some("alice"))
      bob     = base.forOwner(Some("bob"))
      _      <- base.store.create("task-alice", 50L, 60000L, IO.unit, Some("alice"))
      _      <- base.store.create("task-bob", 50L, 60000L, IO.unit, Some("bob"))
      emitted <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      ackSeen <- Deferred[IO, Unit]
      listenReq = JsonRpcMessage.Request(
        RequestId.Num(100L),
        Method.SubscriptionsListen.wire.assume[Not[Empty]],
        Some(
          SubscriptionsListenParams(
            notifications = SubscriptionFilter(taskIds = Some(List("task-alice", "task-bob", "task-missing"))),
            _meta = listenMeta
          ).asJson
        )
      )
      fiber <- alice
        .handleEmitting(
          listenReq,
          n =>
            emitted.update(_ :+ n) *>
              (if (n.method: String) == Method.SubscriptionsAcknowledged.wire then ackSeen.complete(()).void else IO.unit)
        )
        .start
      _ <- ackSeen.get.timeout(2.seconds)
      // Bob's task transitions while Alice is subscribed: Alice must NEVER see them
      _ <- base.store.setStatusMessage("task-bob", "bob secret")
      _ <- base.store.complete("task-bob", CallToolResult.text("bob result"))
      // Alice's task completes
      _ <- base.store.complete("task-alice", CallToolResult.text("alice result"))
      _ <- fiber.joinWithNever.timeout(2.seconds)
      aliceNotifs <- emitted.get

      // Bob subscribing to only Alice's task gets an ack with no taskIds and finishes immediately
      bobNotifs <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      bobReply <- bob
        .handleEmitting(
          JsonRpcMessage.Request(
            RequestId.Num(101L),
            Method.SubscriptionsListen.wire.assume[Not[Empty]],
            Some(SubscriptionsListenParams(SubscriptionFilter(taskIds = Some(List("task-alice"))), listenMeta).asJson)
          ),
          n => bobNotifs.update(_ :+ n)
        )
        .timeout(2.seconds)
      gotBob <- bobNotifs.get
    yield
      val aliceAck = aliceNotifs.head.params
        .getOrElse(fail("missing"))
        .as[SubscriptionsAcknowledgedParams]
        .fold(fail("decode", _), identity)
      assertEquals(aliceAck.notifications.taskIds.map(_.map(identity[String])), Some(List("task-alice")))

      val aliceUpdates = aliceNotifs.tail.map(
        _.params.getOrElse(fail("missing")).as[TaskStatusNotificationParams].fold(fail("decode", _), identity)
      )
      assertEquals(aliceUpdates.map(_.taskId: String), List("task-alice"))
      assertEquals(aliceUpdates.map(_.status), List(TaskStatus.Completed))
      assert(!aliceNotifs.map(n => (n: JsonRpcMessage).asJson).asJson.noSpaces.contains("bob secret"))

      assert(resultOf(bobReply).as[SubscriptionsListenResult].isRight)
      assertEquals(gotBob.map(_.method: String), List(Method.SubscriptionsAcknowledged.wire))
      val bobAck = gotBob.head.params
        .getOrElse(fail("missing"))
        .as[SubscriptionsAcknowledgedParams]
        .fold(fail("decode", _), identity)
      assertEquals(bobAck.notifications.taskIds, None)

  test("subscriptions/listen and tasks/* require io.modelcontextprotocol/tasks (-32021) and non-task listen delegates cleanly"):
    val plainMeta = RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities()
    )
    def errorOf(reply: Option[JsonRpcMessage]): JsonRpcError = reply match
      case Some(JsonRpcMessage.Failure(_, err)) => err
      case other                                => fail(s"expected Failure, got $other")

    val subProvider = new SubscriptionProvider[IO]:
      def listen(params: SubscriptionsListenParams): IO[SubscriptionsListenResult] =
        IO.pure(SubscriptionsListenResult(RequestId.Text("underlying-sub")))

    for
      random <- SecureRandom.javaSecuritySecureRandom[IO]
      store  <- TaskStore.inMemory[IO]()
      _      <- store.create("t-cap", 50L, 60000L, IO.unit, None)
      base = McpServer[IO](info = serverInfo, subscriptions = Some(subProvider))
      server = TaskServer[IO](base, store, random)

      // subscriptions/listen WITH taskIds without tasks capability -> -32021
      noCapListen <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(1L),
          Method.SubscriptionsListen.wire.assume[Not[Empty]],
          Some(SubscriptionsListenParams(SubscriptionFilter(taskIds = Some(List("t-cap"))), plainMeta).asJson)
        )
      )
      // subscriptions/listen WITHOUT taskIds (or empty taskIds) -> delegates to underlying without requiring tasks capability
      plainListen <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(2L),
          Method.SubscriptionsListen.wire.assume[Not[Empty]],
          Some(SubscriptionsListenParams(SubscriptionFilter(toolsListChanged = Some(true)), plainMeta).asJson)
        )
      )
      emptyTaskIdsListen <- server.handle(
        JsonRpcMessage.Request(
          RequestId.Num(3L),
          Method.SubscriptionsListen.wire.assume[Not[Empty]],
          Some(SubscriptionsListenParams(SubscriptionFilter(taskIds = Some(Nil)), plainMeta).asJson)
        )
      )
      // tasks/get, tasks/cancel, tasks/update without tasks capability -> -32021
      noCapGet <- server.handle(
        JsonRpcMessage.Request(RequestId.Num(4L), TaskMethod.Get, Some(Json.obj("taskId" -> "t-cap".asJson, "_meta" -> baseMeta)))
      )
      noCapCancel <- server.handle(
        JsonRpcMessage.Request(RequestId.Num(5L), TaskMethod.Cancel, Some(Json.obj("taskId" -> "t-cap".asJson, "_meta" -> baseMeta)))
      )
      noCapUpdate <- server.handle(
        JsonRpcMessage.Request(RequestId.Num(6L), TaskMethod.Update, Some(Json.obj("taskId" -> "t-cap".asJson, "_meta" -> baseMeta)))
      )
    yield
      val listenErr = errorOf(noCapListen)
      assertEquals(listenErr.code, ErrorCode.MissingRequiredClientCapability)
      assert(
        listenErr.data.exists(
          _.hcursor.downField("requiredCapabilities").downField("extensions").downField(CapabilityName).succeeded
        )
      )
      assertEquals(
        resultOf(plainListen).as[SubscriptionsListenResult].map(_.subscriptionId),
        Right(RequestId.Text("underlying-sub"))
      )
      assertEquals(
        resultOf(emptyTaskIdsListen).as[SubscriptionsListenResult].map(_.subscriptionId),
        Right(RequestId.Text("underlying-sub"))
      )
      assertEquals(errorOf(noCapGet).code, ErrorCode.MissingRequiredClientCapability)
      assertEquals(errorOf(noCapCancel).code, ErrorCode.MissingRequiredClientCapability)
      assertEquals(errorOf(noCapUpdate).code, ErrorCode.MissingRequiredClientCapability)

  test("subscriptions/listen composes with an underlying streaming handler and augments its acknowledged notification"):
    val listenMeta = RequestMeta(
      protocolVersion = LatestProtocolVersion,
      clientCapabilities = ClientCapabilities(extensions = Some(Map(CapabilityName -> JsonObject.empty)))
    )
    for
      random      <- SecureRandom.javaSecuritySecureRandom[IO]
      store       <- TaskStore.inMemory[IO]()
      _           <- store.create("t-comp", 50L, 60000L, IO.unit, None)
      doneGate    <- Deferred[IO, Unit]
      ackReceived <- Deferred[IO, Unit]
      taskDone    <- Deferred[IO, Unit]
      underlyingStreaming = new ServerHandler[IO]:
        def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] = IO.pure(None)
        override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
          message match
            case JsonRpcMessage.Request(id, m, _) if (m: String) == Method.SubscriptionsListen.wire =>
              val ack = new JsonRpcMessage.Notification(
                Method.SubscriptionsAcknowledged.wire.assume[Not[Empty]],
                Some(SubscriptionsAcknowledgedParams(SubscriptionFilter(toolsListChanged = Some(true))).asJson)
              )
              emit(ack) *> doneGate.get.as(Some(JsonRpcMessage.Success(id, SubscriptionsListenResult(id).asJson)))
            case _ => IO.pure(None)
        def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] = handle(message)

      server  = TaskServer[IO](underlyingStreaming, store, random)
      emitted <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
      fiber <- server
        .handleEmitting(
          JsonRpcMessage.Request(
            RequestId.Num(77L),
            Method.SubscriptionsListen.wire.assume[Not[Empty]],
            Some(
              SubscriptionsListenParams(
                SubscriptionFilter(toolsListChanged = Some(true), taskIds = Some(List("t-comp"))),
                listenMeta
              ).asJson
            )
          ),
          n =>
            emitted.update(_ :+ n) *>
              (if (n.method: String) == Method.SubscriptionsAcknowledged.wire then ackReceived.complete(()).void
               else if (n.method: String) == (TaskMethod.Notification: String) then taskDone.complete(()).void
               else IO.unit)
        )
        .start
      _      <- ackReceived.get.timeout(2.seconds)
      _      <- store.complete("t-comp", CallToolResult.text("composed"))
      _      <- taskDone.get.timeout(2.seconds)
      _      <- doneGate.complete(())
      reply  <- fiber.joinWithNever.timeout(2.seconds)
      notifs <- emitted.get
    yield
      assert(resultOf(reply).as[SubscriptionsListenResult].isRight)
      assertEquals(notifs.map(_.method: String), List(Method.SubscriptionsAcknowledged.wire, TaskMethod.Notification: String))
      val ack = notifs.head.params.getOrElse(fail("missing")).as[SubscriptionsAcknowledgedParams].fold(fail("decode", _), identity)
      assertEquals(ack.notifications.toolsListChanged, Some(true))
      assertEquals(ack.notifications.taskIds.map(_.map(identity[String])), Some(List("t-comp")))

  test("TaskServer.forOwner and TaskServer.withUnderlying share store and configuration cleanly"):
    val scopedTool = McpTool[SlowReportArgs]("scoped_only", "Only on scoped underlying.") { args =>
      IO.pure(s"Scoped: ${args.seconds}")
    }
    for
      base <- setupServer
      scopedUnderlying = McpServer[IO](
        info = Implementation("scoped-server", "2.0.0"),
        tools = Some(ToolSet.of(slowReportTool, scopedTool))
      )
      aliceServer = base.forOwner(Some("alice")).withUnderlying(scopedUnderlying)
      bobServer   = base.forOwner(Some("bob"))

      // Configuration & store are shared
      _ = assert(aliceServer.store eq base.store)
      _ = assert(bobServer.store eq base.store)
      _ = assertEquals(aliceServer.taskTools, base.taskTools)
      _ = assertEquals(aliceServer.defaultPollIntervalMs, base.defaultPollIntervalMs)
      _ = assertEquals(aliceServer.defaultTtlMs, base.defaultTtlMs)
      _ = assertEquals(aliceServer.owner, Some("alice"))
      _ = assertEquals(bobServer.owner, Some("bob"))

      // Underlying was replaced on aliceServer (serves scoped_only), while bobServer keeps original underlying
      aliceToolsRes <- aliceServer.handle(
        JsonRpcMessage.Request(RequestId.Num(1L), Method.ToolsList.wire.assume[Not[Empty]], Some(Json.obj("_meta" -> baseMeta)))
      )
      bobToolsRes <- bobServer.handle(
        JsonRpcMessage.Request(RequestId.Num(2L), Method.ToolsList.wire.assume[Not[Empty]], Some(Json.obj("_meta" -> baseMeta)))
      )

      // Task created by aliceServer is owned by alice, visible to aliceServer, invisible to bobServer
      createRes <- aliceServer.handle(
        JsonRpcMessage.Request(
          RequestId.Num(3L),
          "tools/call",
          Some(Json.obj("name" -> "generate_report".asJson, "arguments" -> Json.obj("seconds" -> 0.asJson), "_meta" -> tasksMeta))
        )
      )
      taskId = taskIdOf(createRes)
      aliceGet <- aliceServer.handle(
        JsonRpcMessage.Request(RequestId.Num(4L), TaskMethod.Get, Some(Json.obj("taskId" -> taskId.asJson, "_meta" -> tasksMeta)))
      )
      bobGet <- bobServer.handle(
        JsonRpcMessage.Request(RequestId.Num(5L), TaskMethod.Get, Some(Json.obj("taskId" -> taskId.asJson, "_meta" -> tasksMeta)))
      )
    yield
      val aliceToolNames = resultOf(aliceToolsRes).as[ListToolsResult].fold(fail("decode", _), _.tools.map(_.name: String))
      val bobToolNames   = resultOf(bobToolsRes).as[ListToolsResult].fold(fail("decode", _), _.tools.map(_.name: String))
      assert(aliceToolNames.contains("scoped_only"))
      assert(!bobToolNames.contains("scoped_only"))
      assert(aliceGet.exists(_.isInstanceOf[JsonRpcMessage.Success]))
      assert(bobGet.exists(_.isInstanceOf[JsonRpcMessage.Failure]))
