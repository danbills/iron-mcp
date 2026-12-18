package ironmcp
package tasks

import cats.effect.IO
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
