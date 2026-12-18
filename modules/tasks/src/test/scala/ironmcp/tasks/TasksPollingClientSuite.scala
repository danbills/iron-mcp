package ironmcp
package tasks

import cats.effect.IO
import cats.effect.std.SecureRandom
import cats.syntax.all.*
import io.circe.*
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.client.{ClientTransport, McpClient, McpClientError}
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import ironmcp.tasks.TaskModels.*
import munit.CatsEffectSuite

import scala.concurrent.duration.*

class TasksPollingClientSuite extends CatsEffectSuite:

  private val sampleTs: Iso8601Timestamp = "2026-10-22T14:03:07Z"

  final case class SlowArgs(delayMs: Int, message: String) derives Decoder, JsonSchemaOf

  private val slowTool = McpTool[SlowArgs]("slow_work", "Does work with simulated delay.") { args =>
    IO.sleep(args.delayMs.millis).as(s"Processed: ${args.message}")
  }

  private val failingTool = McpTool[SlowArgs]("failing_work", "Always fails after delay.") { args =>
    IO.sleep(args.delayMs.millis) *> IO.raiseError[String](new RuntimeException(s"Failure: ${args.message}"))
  }

  private val syncTool = McpTool[SlowArgs]("sync_work", "Synchronous instant work.") { args =>
    IO.pure(s"Instant: ${args.message}")
  }

  private def setupClientAndServer(): IO[(TasksClient[IO], TaskServer[IO])] =
    for
      random <- SecureRandom.javaSecuritySecureRandom[IO]
      store <- TaskStore.inMemory[IO](defaultPollIntervalMs = 20L)
      baseServer = McpServer[IO](
        info = Implementation(name = "test-tasks-server", version = "1.0.0"),
        tools = Some(ToolSet.of(slowTool, failingTool, syncTool))
      )
      taskServer = TaskServer[IO](
        underlying = baseServer,
        store = store,
        random = random,
        taskTools = Set("slow_work", "failing_work"),
        defaultPollIntervalMs = 20L
      )
      transport = ClientTransport.inProcess[IO](taskServer)
      client <- TasksClient[IO](transport)
    yield (client, taskServer)

  test("callToolAsTask returns CreateTaskResult and getTask polls to completion"):
    for
      (client, _) <- setupClientAndServer()
      res <- client.callToolAsTask(
        "slow_work",
        JsonObject("delayMs" -> 50.asJson, "message" -> "hello async".asJson)
      )
      created = res match
        case c: CreateTaskResult => c
        case other               => fail(s"Expected CreateTaskResult, got $other")
      _ = assertEquals(created.status, TaskStatus.Working)

      // Poll until completed
      finalSnap <- IO.sleep(100.millis) *> client.getTask(created.taskId)
      _ = assertEquals(finalSnap.status, TaskStatus.Completed)
      text = finalSnap.result.flatMap(_.content.headOption).collect { case ContentBlock.Text(t, _, _) => t }
      _ = assertEquals(text, Some("Processed: hello async".assume[Not[Empty]]))
    yield ()

  test("callToolWithPolling hides the polling loop behind transparent execution"):
    for
      (client, _) <- setupClientAndServer()
      result <- client.callToolWithPolling(
        "slow_work",
        JsonObject("delayMs" -> 40.asJson, "message" -> "transparent poll".asJson),
        defaultPollInterval = 20.millis
      )
      text = result.content.headOption.map(_.asInstanceOf[ContentBlock.Text].text)
      _ = assertEquals(text, Some("Processed: transparent poll".assume[Not[Empty]]))
    yield ()

  test("callToolWithPolling on synchronous non-task tool returns immediately"):
    for
      (client, _) <- setupClientAndServer()
      result <- client.callToolWithPolling(
        "sync_work",
        JsonObject("delayMs" -> 0.asJson, "message" -> "sync value".asJson)
      )
      text = result.content.headOption.map(_.asInstanceOf[ContentBlock.Text].text)
      _ = assertEquals(text, Some("Instant: sync value".assume[Not[Empty]]))
    yield ()

  test("cancelTask cooperatively cancels the background fiber"):
    for
      (client, _) <- setupClientAndServer()
      res <- client.callToolAsTask(
        "slow_work",
        JsonObject("delayMs" -> 5000.asJson, "message" -> "will be cancelled".asJson)
      )
      created = res.asInstanceOf[CreateTaskResult]

      // Cancel it
      cancelRes <- client.cancelTask(created.taskId)
      _ = assertEquals(cancelRes, CancelTaskResult())

      // getTask reflects Cancelled state
      snap <- client.getTask(created.taskId)
      _ = assertEquals(snap.status, TaskStatus.Cancelled)
      _ = assertEquals(snap.resultType, ResultType.Complete)
    yield ()

  test("callToolWithPolling on a failing tool returns CallToolResult with isError = true"):
    for
      (client, _) <- setupClientAndServer()
      result <- client.callToolWithPolling(
        "failing_work",
        JsonObject("delayMs" -> 20.asJson, "message" -> "boom".asJson),
        defaultPollInterval = 10.millis
      )
      _ = assertEquals(result.isError, Some(true))
      text = result.content.headOption.map(_.asInstanceOf[ContentBlock.Text].text)
      _ = assert(text.exists(_.contains("boom")))
    yield ()

  test("getTask on non-existent taskId raises McpClientError.Rpc with InvalidParams"):
    for
      (client, _) <- setupClientAndServer()
      attempt <- client.getTask("no-such-task").attempt
      _ = attempt match
        case Left(McpClientError.Rpc(err)) => assertEquals(err.code, ErrorCode.InvalidParams)
        case other                         => fail(s"Expected McpClientError.Rpc, got $other")
    yield ()

  test("task IDs are 128 random bits, not a timestamp"):
    for
      (client, _) <- setupClientAndServer()
      handles <- List.fill(20)(client.callToolAsTask("slow_work", JsonObject("delayMs" -> 5000.asJson, "message" -> "id".asJson))).sequence
      ids = handles.collect { case c: CreateTaskResult => c.taskId }
      _ <- ids.traverse_(client.cancelTask)
    yield
      assertEquals(ids.size, 20)
      ids.foreach(id => assert(id.matches("task-[0-9a-f]{32}"), id))
      assertEquals(ids.distinct.size, 20)

  test("TasksClient handles updateTask, RetryBudgetExhausted, Failed, Cancelled, and Malformed cases"):
    import io.circe.syntax.*
    for
      (client, server) <- setupClientAndServer()
      _ <- server.store.create("t-inp", 10L, 10000L, IO.unit, None)
      _ <- server.store.requireInput("t-inp", Map.empty)
      upd <- client.updateTask("t-inp", Map("k" -> "v".asJson))
      _ = assertEquals(upd, UpdateTaskResult())
      afterUpd <- client.getTask("t-inp")
      _ = assertEquals(afterUpd.status, TaskStatus.Working)

      emptyMethod <- client.request[Json]("").attempt
      _ = assert(emptyMethod.left.exists(_.isInstanceOf[McpClientError.Malformed]))

      // Budget exhausted
      exhausted <- client.callToolWithPolling("slow_work", JsonObject("delayMs" -> 5000.asJson, "message" -> "x".asJson), defaultPollInterval = 1.millis, maxPolls = 0).attempt
      _ = assertEquals(exhausted, Left(McpClientError.RetryBudgetExhausted(0)))
      exhausted2 <- client.callToolWithPolling("slow_work", JsonObject("delayMs" -> 5000.asJson, "message" -> "x".asJson), defaultPollInterval = 1.millis, maxPolls = 2).attempt
      _ = assertEquals(exhausted2, Left(McpClientError.RetryBudgetExhausted(2)))

      // Cancelled & Failed & Completed-without-result via mock transport
      mockTransport = new ironmcp.client.ClientTransport[IO]:
        def request(req: JsonRpcMessage.Request): IO[JsonRpcMessage] = (req.method: String) match
          case "tools/call" =>
            IO.pure(JsonRpcMessage.Success(req.id, CreateTaskResult(taskId = "t-mock", createdAt = sampleTs, lastUpdatedAt = sampleTs, pollIntervalMs = Some(1L)).asJson))
          case "tasks/get" =>
            val tid = req.params.flatMap(_.hcursor.get[String]("taskId").toOption).getOrElse("")
            val snap = tid match
              case "t-mock" => GetTaskResult("t-mock", TaskStatus.Cancelled, sampleTs, sampleTs)
              case "t-fail" => GetTaskResult("t-fail", TaskStatus.Failed, sampleTs, sampleTs)
              case _        => GetTaskResult("t-nores", TaskStatus.Completed, sampleTs, sampleTs, result = None)
            IO.pure(JsonRpcMessage.Success(req.id, snap.asJson))
          case "bad/notif" =>
            IO.pure(JsonRpcMessage.Notification("x", None))
          case _ =>
            IO.pure(JsonRpcMessage.Success(req.id, Json.obj("resultType" -> "task".asJson)))
        def notify(notification: JsonRpcMessage.Notification): IO[Unit] = IO.unit
      mc <- TasksClient[IO](mockTransport)
      cErr <- mc.callToolWithPolling("anything", maxPolls = 2).attempt
      _ = assert(cErr.left.exists(_.isInstanceOf[TaskCancelledException]))
      badNotif <- mc.request[Json]("bad/notif").attempt
      _ = assert(badNotif.left.exists(_.isInstanceOf[McpClientError.Malformed]))
      // Update with default empty map against non-complete resultType fails as Malformed
      updDef <- mc.updateTask("t-mock").attempt
      _ = assert(updDef.left.exists(_.isInstanceOf[McpClientError.Malformed]), updDef)
      // A task handle with no taskId is malformed
      malformedTransport = new ironmcp.client.ClientTransport[IO]:
        def request(req: JsonRpcMessage.Request): IO[JsonRpcMessage] =
          IO.pure(JsonRpcMessage.Success(req.id, Json.obj("resultType" -> "task".asJson)))
        def notify(notification: JsonRpcMessage.Notification): IO[Unit] = IO.unit
      bc <- TasksClient[IO](malformedTransport)
      badCall <- bc.callToolAsTask("anything").attempt
      _ = assert(badCall.left.exists(_.isInstanceOf[McpClientError.Malformed]), badCall)
      // Test Failed and Completed-without-result in pollUntilTerminal
      failTransport = new ironmcp.client.ClientTransport[IO]:
        def request(req: JsonRpcMessage.Request): IO[JsonRpcMessage] = (req.method: String) match
          case "tools/call" =>
            val tid: NonEmptyString = req.params.flatMap(_.hcursor.get[NonEmptyString]("name").toOption).getOrElse("t-fail")
            IO.pure(JsonRpcMessage.Success(req.id, CreateTaskResult(taskId = tid, createdAt = sampleTs, lastUpdatedAt = sampleTs, pollIntervalMs = Some(1L)).asJson))
          case "tasks/get" =>
            val tid = req.params.flatMap(_.hcursor.get[String]("taskId").toOption).getOrElse("")
            val snap = if tid == "t-fail" then GetTaskResult("t-fail", TaskStatus.Failed, sampleTs, sampleTs) else GetTaskResult("t-nores", TaskStatus.Completed, sampleTs, sampleTs, result = None)
            IO.pure(JsonRpcMessage.Success(req.id, snap.asJson))
          case _ => IO.pure(JsonRpcMessage.Success(req.id, Json.fromString("not-an-object")))
        def notify(notification: JsonRpcMessage.Notification): IO[Unit] = IO.unit
      fc <- TasksClient[IO](failTransport)
      fErr <- fc.callToolWithPolling("t-fail", maxPolls = 2).attempt
      nErr <- fc.callToolWithPolling("t-nores", maxPolls = 2).attempt
      dErr <- fc.request[Int]("other").attempt
      _ = assert(fErr.left.exists(_.isInstanceOf[McpClientError.Rpc]))
      _ = assert(nErr.left.exists(_.isInstanceOf[McpClientError.Malformed]))
      _ = assert(dErr.left.exists(_.isInstanceOf[McpClientError.Malformed]))
    yield ()

  test("TasksClient does not inject resultType into non-tools/call responses and uses distinct request IDs"):
    for
      seenIds <- IO.ref(List.empty[RequestId])
      transport = new ClientTransport[IO]:
        def request(req: JsonRpcMessage.Request): IO[JsonRpcMessage] =
          seenIds.update(_ :+ req.id) *> ((req.method: String) match
            case "tools/call" =>
              // Older server omitting resultType on an immediate CallToolResult
              IO.pure(JsonRpcMessage.Success(req.id, Json.obj("content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> "ok".asJson)))))
            case "tools/list" =>
              IO.pure(JsonRpcMessage.Success(req.id, Json.obj("tools" -> Json.arr(), "ttlMs" -> 1000.asJson, "cacheScope" -> "public".asJson)))
            case _ =>
              IO.pure(JsonRpcMessage.Success(req.id, Json.obj("taskId" -> "t1".asJson, "status" -> "working".asJson)))
          )
        def notify(notification: JsonRpcMessage.Notification): IO[Unit] = IO.unit
      tc      <- TasksClient[IO](transport)
      rawJson <- tc.request[Json]("tasks/get", JsonObject("taskId" -> "t1".asJson))
      toolRes <- tc.callToolAsTask("legacy_tool")
      _       <- tc.client.listTools()
      ids     <- seenIds.get
    yield
      assert(rawJson.hcursor.downField("resultType").failed, s"unexpected resultType in $rawJson")
      assert(toolRes.isInstanceOf[CallToolResult], s"expected CallToolResult, got $toolRes")
      assertEquals(ids.size, 3)
      assertEquals(ids.distinct.size, 3)
      assert(ids.head.isInstanceOf[RequestId.Text], s"expected Text ID for TasksClient, got ${ids.head}")
      assert(ids.last.isInstanceOf[RequestId.Num], s"expected Num ID for McpClient, got ${ids.last}")

  test("callToolWithPolling rejects non-positive wire pollIntervalMs and uses defaultPollInterval when omitted"):
    for
      zeroCreateTransport <- IO.pure(new ClientTransport[IO]:
        def request(req: JsonRpcMessage.Request): IO[JsonRpcMessage] =
          IO.pure(JsonRpcMessage.Success(req.id, Json.obj("resultType" -> "task".asJson, "taskId" -> "t-zero".asJson, "status" -> "working".asJson, "createdAt" -> sampleTs.asJson, "lastUpdatedAt" -> sampleTs.asJson, "ttlMs" -> Json.Null, "pollIntervalMs" -> 0.asJson)))
        def notify(notification: JsonRpcMessage.Notification): IO[Unit] = IO.unit
      )
      tcZero   <- TasksClient[IO](zeroCreateTransport)
      badCreate <- tcZero.callToolWithPolling("zero_poll", defaultPollInterval = 10.millis, maxPolls = 5).attempt

      negGetTransport <- IO.pure(new ClientTransport[IO]:
        def request(req: JsonRpcMessage.Request): IO[JsonRpcMessage] = (req.method: String) match
          case "tools/call" =>
            IO.pure(JsonRpcMessage.Success(req.id, CreateTaskResult(taskId = "t-neg", createdAt = sampleTs, lastUpdatedAt = sampleTs, pollIntervalMs = Some(1L)).asJson))
          case "tasks/get" =>
            IO.pure(JsonRpcMessage.Success(req.id, Json.obj("resultType" -> "complete".asJson, "taskId" -> "t-neg".asJson, "status" -> "working".asJson, "createdAt" -> sampleTs.asJson, "lastUpdatedAt" -> sampleTs.asJson, "ttlMs" -> Json.Null, "pollIntervalMs" -> (-50).asJson)))
          case _ => IO.raiseError(new RuntimeException(s"unexpected ${req.method}"))
        def notify(notification: JsonRpcMessage.Notification): IO[Unit] = IO.unit
      )
      tcNeg  <- TasksClient[IO](negGetTransport)
      badGet <- tcNeg.callToolWithPolling("neg_poll", defaultPollInterval = 10.millis, maxPolls = 5).attempt

      polls <- IO.ref(0)
      omittedTransport = new ClientTransport[IO]:
        def request(req: JsonRpcMessage.Request): IO[JsonRpcMessage] = (req.method: String) match
          case "tools/call" =>
            IO.pure(JsonRpcMessage.Success(req.id, CreateTaskResult(taskId = "t-omit", createdAt = sampleTs, lastUpdatedAt = sampleTs).asJson))
          case "tasks/get" =>
            polls.updateAndGet(_ + 1).map {
              case 1 => JsonRpcMessage.Success(req.id, GetTaskResult("t-omit", TaskStatus.Working, sampleTs, sampleTs).asJson)
              case _ => JsonRpcMessage.Success(req.id, GetTaskResult("t-omit", TaskStatus.Completed, sampleTs, sampleTs, result = Some(CallToolResult.text("done"))).asJson)
            }
          case _ => IO.raiseError(new RuntimeException(s"unexpected ${req.method}"))
        def notify(notification: JsonRpcMessage.Notification): IO[Unit] = IO.unit
      tcOmit  <- TasksClient[IO](omittedTransport)
      start   <- IO.monotonic
      result  <- tcOmit.callToolWithPolling("omit_poll", defaultPollInterval = 25.millis, maxPolls = 5)
      elapsed <- IO.monotonic.map(_ - start)
    yield
      assert(badCreate.left.exists(_.isInstanceOf[McpClientError.Malformed]), badCreate)
      assert(badGet.left.exists(_.isInstanceOf[McpClientError.Malformed]), badGet)
      assertEquals(result.content.collect { case ContentBlock.Text(t, _, _) => t: String }, List("done"))
      // Two polls each using 25ms defaultPollInterval -> >= 40ms elapsed
      assert(elapsed >= 40.millis, s"expected poll sleeps >= 40ms, got $elapsed")

  test("TasksClient composes cleanly with McpClient.withExtensions without overwriting other extensions"):
    val eventsExt = "io.modelcontextprotocol/events"
    val customExt = "example.com/custom"
    val extraExt  = "example.com/extra"
    val customCfg = JsonObject("version" -> 1.asJson)
    val extraCfg  = JsonObject("enabled" -> true.asJson)

    def wireExtensions(req: JsonRpcMessage.Request): Option[Map[String, JsonObject]] =
      req.params
        .flatMap(_.hcursor.downField("_meta").as[RequestMeta].toOption)
        .flatMap(_.clientCapabilities.extensions)

    for
      sent <- IO.ref(List.empty[JsonRpcMessage.Request])
      transport = new ClientTransport[IO]:
        def request(req: JsonRpcMessage.Request): IO[JsonRpcMessage] =
          sent.update(_ :+ req) *> ((req.method: String) match
            case "tools/list" =>
              IO.pure(JsonRpcMessage.Success(req.id, ListToolsResult(Nil, ttlMs = 1000L, cacheScope = CacheScope.`public`).asJson))
            case "tools/call" =>
              IO.pure(JsonRpcMessage.Success(req.id, CallToolResult.text("ok").asJson))
            case "tasks/get" =>
              IO.pure(JsonRpcMessage.Success(req.id, GetTaskResult("t1", TaskStatus.Working, sampleTs, sampleTs).asJson))
            case _ =>
              IO.pure(JsonRpcMessage.Success(req.id, Json.obj()))
          )
        def notify(notification: JsonRpcMessage.Notification): IO[Unit] = IO.unit

      // 1. Existing McpClient with events + custom extension wrapped via TasksClient.fromClient
      baseClient <- McpClient[IO](transport).map(
        _.withExtensions(Map(eventsExt -> JsonObject.empty, customExt -> customCfg))
      )
      fromExisting <- TasksClient.fromClient(baseClient, transport)
      _            <- baseClient.listTools()
      _            <- fromExisting.client.listTools()
      _            <- fromExisting.callToolAsTask("t")
      _            <- fromExisting.getTask("t1")

      // 2. TasksClient.apply with extra extensions + TasksClient#withExtensions
      created  <- TasksClient[IO](transport, extensions = Map(eventsExt -> JsonObject.empty))
      extended  = created.withExtensions(Map(extraExt -> extraCfg))
      _        <- extended.getTask("t1")
      _        <- extended.client.listTools()
      requests <- sent.get
    yield
      val expectedFromExisting = Map(
        eventsExt               -> JsonObject.empty,
        customExt               -> customCfg,
        (CapabilityName: String) -> JsonObject.empty
      )
      assertEquals(fromExisting.capabilities.extensions, Some(expectedFromExisting))
      assertEquals(fromExisting.client.extensions, expectedFromExisting)

      val expectedExtended = Map(
        eventsExt               -> JsonObject.empty,
        extraExt                -> extraCfg,
        (CapabilityName: String) -> JsonObject.empty
      )
      assertEquals(extended.capabilities.extensions, Some(expectedExtended))
      assertEquals(extended.client.extensions, expectedExtended)

      // Wire _meta checks across all 6 requests
      assertEquals(requests.size, 6)
      assertEquals(wireExtensions(requests(0)), Some(Map(eventsExt -> JsonObject.empty, customExt -> customCfg)))
      assertEquals(wireExtensions(requests(1)), Some(expectedFromExisting))
      assertEquals(wireExtensions(requests(2)), Some(expectedFromExisting))
      assertEquals(wireExtensions(requests(3)), Some(expectedFromExisting))
      assertEquals(wireExtensions(requests(4)), Some(expectedExtended))
      assertEquals(wireExtensions(requests(5)), Some(expectedExtended))
      // baseClient and fromExisting.client share one request-id counter
      assertEquals(requests(0).id, RequestId.Num(1L))
      assertEquals(requests(1).id, RequestId.Num(2L))
