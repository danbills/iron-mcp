package ironmcp
package tasks

import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.{
  CallToolParams,
  CallToolResult,
  ClientCapabilities,
  ContentBlock,
  ErrorCode,
  Implementation,
  Iso8601Timestamp,
  JsonRpcError,
  LatestProtocolVersion,
  NotificationMeta,
  RequestId,
  RequestMeta,
  ResultMeta,
  ResultType
}
import ironmcp.tasks.TaskModels.*
import munit.FunSuite

class TaskModelsSuite extends FunSuite:

  private val ts1: Iso8601Timestamp = "2026-10-22T14:03:07Z"
  private val ts2: Iso8601Timestamp = "2026-10-22T14:03:09.250Z"

  test("TaskStatus roundtrip serialization in lowercase"):
    assertEquals(TaskStatus.Working.asJson.asString, Some("working"))
    assertEquals(TaskStatus.InputRequired.asJson.asString, Some("input_required"))
    assertEquals(TaskStatus.Completed.asJson.asString, Some("completed"))
    assertEquals(TaskStatus.Failed.asJson.asString, Some("failed"))
    assertEquals(TaskStatus.Cancelled.asJson.asString, Some("cancelled"))

    assertEquals(parse("\"working\"").flatMap(_.as[TaskStatus]), Right(TaskStatus.Working))
    assertEquals(parse("\"completed\"").flatMap(_.as[TaskStatus]), Right(TaskStatus.Completed))
    assertEquals(parse("\"cancelled\"").flatMap(_.as[TaskStatus]), Right(TaskStatus.Cancelled))

  test("CreateTaskResult roundtrip serialization"):
    val created = CreateTaskResult(
      resultType = "task",
      taskId = "task-1234",
      status = TaskStatus.Working,
      createdAt = ts1,
      lastUpdatedAt = ts1,
      ttlMs = Some(60000L),
      pollIntervalMs = Some(1500L)
    )
    val json = created.asJson
    assertEquals(json.hcursor.get[String]("resultType"), Right("task"))
    assertEquals(json.hcursor.get[String]("taskId"), Right("task-1234"))
    assertEquals(json.hcursor.get[TaskStatus]("status"), Right(TaskStatus.Working))
    assertEquals(json.hcursor.get[Long]("pollIntervalMs"), Right(1500L))
    assertEquals(json.hcursor.get[Long]("ttlMs"), Right(60000L))
    assertEquals(json.hcursor.get[String]("createdAt"), Right("2026-10-22T14:03:07Z"))
    assertEquals(json.hcursor.get[String]("lastUpdatedAt"), Right("2026-10-22T14:03:07Z"))

    assertEquals(json.as[CreateTaskResult], Right(created))

  test("GetTaskResult with inlined CallToolResult includes resultType complete and explicit ttlMs null when unlimited"):
    val callResult = CallToolResult(content = List(ContentBlock.Text("Report generated successfully.")))
    val snapshot = GetTaskResult(
      taskId = "task-5678",
      status = TaskStatus.Completed,
      createdAt = ts1,
      lastUpdatedAt = ts2,
      pollIntervalMs = Some(1000L),
      result = Some(callResult)
    )
    val json = snapshot.asJson
    assertEquals(json.hcursor.get[String]("resultType"), Right("complete"))
    assertEquals(json.hcursor.get[TaskStatus]("status"), Right(TaskStatus.Completed))
    assertEquals(json.hcursor.get[String]("createdAt"), Right("2026-10-22T14:03:07Z"))
    assertEquals(json.hcursor.get[String]("lastUpdatedAt"), Right("2026-10-22T14:03:09.250Z"))
    assertEquals(json.hcursor.downField("ttlMs").focus, Some(Json.Null))

    val decoded = json.as[GetTaskResult].fold(fail("GetTaskResult did not decode", _), identity)
    assertEquals(decoded, snapshot)
    assertEquals(decoded.resultType, ResultType.Complete)
    val inlinedText = decoded.result.flatMap(_.content.headOption).collect { case ContentBlock.Text(t, _, _) => t: String }
    assertEquals(inlinedText, Some("Report generated successfully."))

  test("CreateTaskResult and GetTaskResult encode explicit ttlMs: null when None and decode null or absent ttlMs"):
    val createdUnlimited = CreateTaskResult(taskId = "t-unlim", createdAt = ts1, lastUpdatedAt = ts1, ttlMs = None)
    val createdJson      = createdUnlimited.asJson
    assertEquals(createdJson.asObject.map(_.keys.toSet), Some(Set("resultType", "taskId", "status", "createdAt", "lastUpdatedAt", "ttlMs")))
    assertEquals(createdJson.hcursor.downField("ttlMs").focus, Some(Json.Null))
    assertEquals(createdJson.as[CreateTaskResult], Right(createdUnlimited))

    val getUnlimited = GetTaskResult(taskId = "t-unlim", status = TaskStatus.Working, createdAt = ts1, lastUpdatedAt = ts2, ttlMs = None)
    val getJson      = getUnlimited.asJson
    assertEquals(getJson.asObject.map(_.keys.toSet), Some(Set("resultType", "taskId", "status", "createdAt", "lastUpdatedAt", "ttlMs")))
    assertEquals(getJson.hcursor.downField("ttlMs").focus, Some(Json.Null))
    assertEquals(getJson.as[GetTaskResult], Right(getUnlimited))

    // Graceful decoding when ttlMs is omitted or explicitly null
    val omittedCreate = parse(s"""{"resultType":"task","taskId":"t-unlim","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""")
      .flatMap(_.as[CreateTaskResult])
    assertEquals(omittedCreate, Right(createdUnlimited))

    val omittedGet = parse(s"""{"resultType":"complete","taskId":"t-unlim","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts2"}""")
      .flatMap(_.as[GetTaskResult])
    assertEquals(omittedGet, Right(getUnlimited))

  test("CreateTaskResult and GetTaskResult require createdAt and lastUpdatedAt and reject numeric or malformed timestamps"):
    val missingCreateAt = s"""{"resultType":"task","taskId":"t1","status":"working","lastUpdatedAt":"$ts1","ttlMs":null}"""
    val missingUpdateAt = s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","ttlMs":null}"""
    val missingGetCreate = s"""{"resultType":"complete","taskId":"t1","status":"working","lastUpdatedAt":"$ts1","ttlMs":null}"""
    val missingGetUpdate = s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","ttlMs":null}"""
    val numericGet    = s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":1730847000,"lastUpdatedAt":"$ts1","ttlMs":null}"""
    val malformedGet  = s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"not-a-timestamp","ttlMs":null}"""
    val numericCreate = s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":1730847000,"lastUpdatedAt":"$ts1","ttlMs":null}"""
    val badCreate     = s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"2026-10-22","ttlMs":null}"""
    assert(parse(missingCreateAt).flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(missingUpdateAt).flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(missingGetCreate).flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse(missingGetUpdate).flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse(numericGet).flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse(malformedGet).flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse(numericCreate).flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(badCreate).flatMap(_.as[CreateTaskResult]).isLeft)

  test("CancelTaskResult and UpdateTaskResult encode empty ack with resultType complete and optional _meta"):
    val cancelAck = CancelTaskResult()
    val cancelJson = cancelAck.asJson
    assertEquals(cancelJson.asObject.map(_.keys.toSet), Some(Set("resultType")))
    assertEquals(cancelJson.hcursor.get[String]("resultType"), Right("complete"))
    assertEquals(cancelJson.as[CancelTaskResult], Right(cancelAck))

    val updateAck = UpdateTaskResult()
    val updateJson = updateAck.asJson
    assertEquals(updateJson.asObject.map(_.keys.toSet), Some(Set("resultType")))
    assertEquals(updateJson.hcursor.get[String]("resultType"), Right("complete"))
    assertEquals(updateJson.as[UpdateTaskResult], Right(updateAck))

    val meta = ResultMeta(serverInfo = Some(Implementation("srv", "1.0.0")))
    val cancelWithMeta = CancelTaskResult(_meta = Some(meta))
    assertEquals(cancelWithMeta.asJson.asObject.map(_.keys.toSet), Some(Set("resultType", "_meta")))
    assertEquals(cancelWithMeta.asJson.as[CancelTaskResult], Right(cancelWithMeta))

    val updateWithMeta = UpdateTaskResult(_meta = Some(meta))
    assertEquals(updateWithMeta.asJson.asObject.map(_.keys.toSet), Some(Set("resultType", "_meta")))
    assertEquals(updateWithMeta.asJson.as[UpdateTaskResult], Right(updateWithMeta))

    // Empty object defaults resultType to complete; non-complete resultType is rejected
    assertEquals(parse("{}").flatMap(_.as[CancelTaskResult]), Right(CancelTaskResult()))
    assertEquals(parse("{}").flatMap(_.as[UpdateTaskResult]), Right(UpdateTaskResult()))
    assert(parse("""{"resultType":"task"}""").flatMap(_.as[CancelTaskResult]).isLeft)
    assert(parse("""{"resultType":"input_required"}""").flatMap(_.as[UpdateTaskResult]).isLeft)
    assert(parse("""{"resultType":"other"}""").flatMap(_.as[CancelTaskResult]).isLeft)

  test("TaskStatus input_required and unknown status, plus default case class fields"):
    assertEquals((TaskStatus.InputRequired: TaskStatus).asJson.noSpaces, "\"input_required\"")
    assertEquals(io.circe.parser.decode[TaskStatus]("\"input_required\""), Right(TaskStatus.InputRequired))
    assert(io.circe.parser.decode[TaskStatus]("\"bogus\"").isLeft)
    val c = CreateTaskResult(taskId = "t1", createdAt = ts1, lastUpdatedAt = ts1)
    val g = GetTaskResult(taskId = "t1", status = TaskStatus.Working, createdAt = ts1, lastUpdatedAt = ts1)
    val x = CancelTaskResult()
    val y = UpdateTaskResult()
    val u = UpdateTaskParams(taskId = "t1")
    assertEquals(
      (c.resultType: String, c.status, g.result, g.resultType, x.resultType, y.resultType, u.inputResponses),
      ("task", TaskStatus.Working, None, ResultType.Complete, ResultType.Complete, ResultType.Complete, Map.empty)
    )

  test("UpdateTaskParams allows omitted inputResponses and defaults to Map.empty"):
    assertEquals(parse("""{"taskId":"t1"}""").flatMap(_.as[UpdateTaskParams]), Right(UpdateTaskParams("t1", Map.empty)))
    assertEquals(parse("""{"taskId":"t1","inputResponses":null}""").flatMap(_.as[UpdateTaskParams]), Right(UpdateTaskParams("t1", Map.empty)))
    assert(parse("""{"taskId":"t1","inputResponses":"bad"}""").flatMap(_.as[UpdateTaskParams]).isLeft)

  test("CreateTaskResult defaults omitted resultType and status, and rejects resultType other than task"):
    assert(parse(s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(s"""{"resultType":"other","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assertEquals(
      parse(s"""{"taskId":"t1","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[CreateTaskResult]),
      Right(CreateTaskResult(resultType = "task", taskId = "t1", status = TaskStatus.Working, createdAt = ts1, lastUpdatedAt = ts1))
    )
    assertEquals(
      parse(s"""{"taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[CreateTaskResult]),
      Right(CreateTaskResult(resultType = "task", taskId = "t1", status = TaskStatus.Working, createdAt = ts1, lastUpdatedAt = ts1))
    )
    assertEquals(
      parse(s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[CreateTaskResult]).map(_.taskId: String),
      Right("t1")
    )

  test("TaskModels omit optional None fields on encode, emit ttlMs: null when None, and preserve intentional nested nulls"):
    val createdJson = CreateTaskResult(taskId = "t1", createdAt = ts1, lastUpdatedAt = ts1).asJson
    assertEquals(createdJson.asObject.map(_.keys.toSet), Some(Set("resultType", "taskId", "status", "createdAt", "lastUpdatedAt", "ttlMs")))
    assertEquals(createdJson.hcursor.downField("ttlMs").focus, Some(Json.Null))

    val nestedNullObj = JsonObject("note" -> Json.Null, "ok" -> true.asJson)
    val nestedNull    = Json.fromJsonObject(nestedNullObj)
    val getRes = GetTaskResult(
      taskId = "t1",
      status = TaskStatus.Completed,
      createdAt = ts1,
      lastUpdatedAt = ts2,
      result = Some(CallToolResult(content = Nil, structuredContent = Some(nestedNullObj))),
      inputRequests = Some(Map("ask" -> nestedNull, "blank" -> Json.Null))
    )
    val getJson = getRes.asJson
    val getKeys = getJson.asObject.map(_.keys.toSet)
    assertEquals(getKeys, Some(Set("resultType", "taskId", "status", "createdAt", "lastUpdatedAt", "ttlMs", "result", "inputRequests")))
    assertEquals(getJson.hcursor.downField("ttlMs").focus, Some(Json.Null))
    assertEquals(getJson.hcursor.downField("resultType").as[String], Right("complete"))
    assertEquals(getJson.hcursor.downField("inputRequests").downField("ask").downField("note").focus, Some(Json.Null))
    assertEquals(getJson.hcursor.downField("inputRequests").downField("blank").focus, Some(Json.Null))
    assertEquals(getJson.hcursor.downField("result").downField("structuredContent").downField("note").focus, Some(Json.Null))
    assertEquals(getJson.as[GetTaskResult], Right(getRes))

    val upd = UpdateTaskParams("t1", Map("confirm" -> nestedNull, "empty" -> Json.Null))
    val updJson = upd.asJson
    assertEquals(updJson.hcursor.downField("inputResponses").downField("confirm").downField("note").focus, Some(Json.Null))
    assertEquals(updJson.hcursor.downField("inputResponses").downField("empty").focus, Some(Json.Null))
    assertEquals(updJson.as[UpdateTaskParams], Right(upd))

  test("TaskRecord, TaskEvent, and TaskState omit None fields while preserving nested nulls and legacy journal compatibility"):
    val nestedNull = Json.obj("x" -> Json.Null)
    val record = TaskRecord(
      taskId = "t1",
      call = None,
      owner = None,
      status = TaskStatus.Working,
      pollIntervalMs = 100L,
      ttlMs = 60000L,
      createdAt = 10L,
      lastUpdatedAt = 20L,
      answers = Some(Answers(Set("a"), Map("a" -> nestedNull, "b" -> Json.Null))),
      checkpoints = Map("step1" -> Json.Null, "step2" -> nestedNull)
    )
    val recJson = record.asJson
    val recKeys = recJson.asObject.map(_.keys.toSet).getOrElse(fail("TaskRecord is not an object"))
    assert(!recKeys.contains("call") && !recKeys.contains("owner") && !recKeys.contains("result") && !recKeys.contains("error"))
    assert(!recKeys.contains("inputRequests") && !recKeys.contains("statusMessage"))
    assertEquals(recJson.hcursor.downField("checkpoints").downField("step1").focus, Some(Json.Null))
    assertEquals(recJson.hcursor.downField("checkpoints").downField("step2").downField("x").focus, Some(Json.Null))
    assertEquals(recJson.hcursor.downField("answers").downField("responses").downField("b").focus, Some(Json.Null))
    assertEquals(recJson.as[TaskRecord], Right(record))

    // Legacy snapshot with explicit nulls and omitted checkpoints decodes cleanly
    val legacySnapshot = parse(
      """{"taskId":"t1","call":null,"owner":null,"status":"working","pollIntervalMs":100,"ttlMs":60000,"createdAt":10,"lastUpdatedAt":20,"result":null,"error":null}"""
    ).flatMap(_.as[TaskRecord])
    assertEquals(legacySnapshot.map(r => (r.call, r.owner, r.checkpoints)), Right((None, None, Map.empty)))

    // TaskEvent.Created drops None call/owner, preserves nested null in call arguments, and decodes legacy explicit nulls
    val createdEv: TaskEvent = TaskEvent.Created("t1", None, None, 100L, 60000L, 10L)
    val createdEvJson = createdEv.asJson
    val createdObj = createdEvJson.hcursor.downField("Created").focus.flatMap(_.asObject).getOrElse(fail("missing Created"))
    assert(!createdObj.contains("call") && !createdObj.contains("owner"))
    assertEquals(createdEvJson.as[TaskEvent], Right(createdEv))

    val callWithNullArg = CallToolParams(
      name = "tool_a",
      _meta = RequestMeta(LatestProtocolVersion, ClientCapabilities()),
      arguments = Some(JsonObject("nullable" -> Json.Null))
    )
    val createdWithCall: TaskEvent = TaskEvent.Created("t2", Some(callWithNullArg), None, 100L, 60000L, 10L)
    val createdWithCallJson        = createdWithCall.asJson
    assertEquals(
      createdWithCallJson.hcursor.downField("Created").downField("call").downField("arguments").downField("nullable").focus,
      Some(Json.Null)
    )
    assertEquals(createdWithCallJson.as[TaskEvent], Right(createdWithCall))

    val legacyCreated = parse(
      """{"Created":{"taskId":"t1","call":null,"owner":null,"pollIntervalMs":100,"ttlMs":60000,"at":10}}"""
    ).flatMap(_.as[TaskEvent])
    assertEquals(legacyCreated, Right(createdEv))

    // TaskEvent.Checkpointed preserves Json.Null value!
    val cpEv: TaskEvent = TaskEvent.Checkpointed("t1", "k", Json.Null, 15L)
    val cpJson = cpEv.asJson
    assertEquals(cpJson.hcursor.downField("Checkpointed").downField("value").focus, Some(Json.Null))
    assertEquals(cpJson.as[TaskEvent], Right(cpEv))

    val state = TaskState(Map("t1" -> record))
    assertEquals(state.asJson.as[TaskState], Right(state))

  test("TaskModels reject empty taskId, non-positive pollIntervalMs, negative ttlMs, empty statusMessage, and wrong resultType"):
    // Empty taskId rejected on every wire model carrying taskId
    assert(parse(s"""{"resultType":"task","taskId":"","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse("""{"taskId":""}""").flatMap(_.as[GetTaskParams]).isLeft)
    assert(parse(s"""{"resultType":"complete","taskId":"","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse("""{"taskId":""}""").flatMap(_.as[CancelTaskParams]).isLeft)
    assert(parse("""{"taskId":"","inputResponses":{}}""").flatMap(_.as[UpdateTaskParams]).isLeft)

    // Non-positive pollIntervalMs rejected on CreateTaskResult and GetTaskResult
    assert(parse(s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","pollIntervalMs":0}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","pollIntervalMs":-1}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","pollIntervalMs":0}""").flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse(s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","pollIntervalMs":-1}""").flatMap(_.as[GetTaskResult]).isLeft)

    // Negative ttlMs rejected; zero ttlMs accepted (CacheTtlMs >= 0)
    assert(parse(s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","ttlMs":-5}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","ttlMs":-5}""").flatMap(_.as[GetTaskResult]).isLeft)
    assertEquals(
      parse(s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","ttlMs":0}""").flatMap(_.as[CreateTaskResult]).map(_.ttlMs: Option[Long]),
      Right(Some(0L))
    )
    assertEquals(
      parse(s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","ttlMs":0}""").flatMap(_.as[GetTaskResult]).map(_.ttlMs: Option[Long]),
      Right(Some(0L))
    )

    // Empty statusMessage rejected on GetTaskResult and CreateTaskResult
    assert(parse(s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","statusMessage":""}""").flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse(s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","statusMessage":""}""").flatMap(_.as[CreateTaskResult]).isLeft)

    // Wrong resultType rejected on CreateTaskResult, GetTaskResult, CancelTaskResult, UpdateTaskResult
    assert(parse(s"""{"resultType":"complete","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(s"""{"resultType":"task","taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse("""{"resultType":"task"}""").flatMap(_.as[CancelTaskResult]).isLeft)
    assert(parse("""{"resultType":"task"}""").flatMap(_.as[UpdateTaskResult]).isLeft)

  test("CreateTaskResult, GetTaskResult, and TaskStatusNotificationParams preserve unknown top-level extension fields (ext-tasks PR #32)"):
    val createdWire =
      s"""{"resultType":"task","taskId":"t-ext","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","ttlMs":null,"vendor/trace":{"hop":1},"vendor/null":null,"extensions":"literal-value"}"""
    val created = parse(createdWire).flatMap(_.as[CreateTaskResult]).fold(fail("CreateTaskResult decode failed", _), identity)
    assertEquals(
      created.extensions,
      Map(
        "vendor/trace" -> Json.obj("hop" -> 1.asJson),
        "vendor/null"  -> Json.Null,
        "extensions"   -> Json.fromString("literal-value")
      )
    )
    val createdRoundTrip = created.asJson
    assertEquals(createdRoundTrip.hcursor.downField("vendor/trace").get[Int]("hop"), Right(1))
    assertEquals(createdRoundTrip.hcursor.downField("vendor/null").focus, Some(Json.Null))
    assertEquals(createdRoundTrip.hcursor.get[String]("extensions"), Right("literal-value"))
    assertEquals(createdRoundTrip.as[CreateTaskResult], Right(created))

    val getWire =
      s"""{"resultType":"complete","taskId":"t-ext","status":"completed","createdAt":"$ts1","lastUpdatedAt":"$ts2","ttlMs":60000,"result":{"content":[{"type":"text","text":"ok"}]},"vendor/trace":{"hop":2},"vendor/flag":true}"""
    val fetched = parse(getWire).flatMap(_.as[GetTaskResult]).fold(fail("GetTaskResult decode failed", _), identity)
    assertEquals(
      fetched.extensions,
      Map(
        "vendor/trace" -> Json.obj("hop" -> 2.asJson),
        "vendor/flag"  -> Json.True
      )
    )
    val getRoundTrip = fetched.asJson
    assertEquals(getRoundTrip.hcursor.downField("vendor/trace").get[Int]("hop"), Right(2))
    assertEquals(getRoundTrip.hcursor.get[Boolean]("vendor/flag"), Right(true))
    assertEquals(getRoundTrip.hcursor.downField("extensions").focus, None)
    assertEquals(getRoundTrip.as[GetTaskResult], Right(fetched))

    val notifWire =
      s"""{"taskId":"t-ext","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts2","ttlMs":null,"vendor/trace":{"hop":3},"_meta":{"io.modelcontextprotocol/subscriptionId":42}}"""
    val notif = parse(notifWire).flatMap(_.as[TaskStatusNotificationParams]).fold(fail("TaskStatusNotificationParams decode failed", _), identity)
    assertEquals(notif.extensions, Map("vendor/trace" -> Json.obj("hop" -> 3.asJson)))
    assertEquals(notif._meta.flatMap(_.subscriptionId), Some(RequestId.Num(42L)))
    val notifRoundTrip = notif.asJson
    assertEquals(notifRoundTrip.hcursor.downField("resultType").focus, None)
    assertEquals(notifRoundTrip.hcursor.downField("vendor/trace").get[Int]("hop"), Right(3))
    assertEquals(notifRoundTrip.as[TaskStatusNotificationParams], Right(notif))

    // Known fields always win over colliding keys in extensions on encode
    val colliding = CreateTaskResult(
      taskId = "t-safe",
      status = TaskStatus.Working,
      createdAt = ts1,
      lastUpdatedAt = ts1,
      extensions = Map("status" -> Json.fromString("completed"), "vendor/ok" -> Json.fromInt(7))
    )
    val collidingJson = colliding.asJson
    assertEquals(collidingJson.hcursor.get[String]("status"), Right("working"))
    assertEquals(collidingJson.hcursor.get[Int]("vendor/ok"), Right(7))

  test("TaskMethod constants and TaskStatusNotificationParams match ext-tasks 2026-07-28 wire shape"):
    assertEquals(TaskMethod.Get: String, "tasks/get")
    assertEquals(TaskMethod.Cancel: String, "tasks/cancel")
    assertEquals(TaskMethod.Update: String, "tasks/update")
    assertEquals(TaskMethod.Notification: String, "notifications/tasks")

    val err = JsonRpcError(ErrorCode.InternalError, "boom")
    val snap = GetTaskResult(
      taskId = "task-notif-1",
      status = TaskStatus.Failed,
      createdAt = ts1,
      lastUpdatedAt = ts2,
      pollIntervalMs = Some(500L),
      error = Some(err),
      statusMessage = Some("failed hard"),
      extensions = Map("vendor/code" -> Json.fromString("E1"))
    )
    val subMeta = Some(NotificationMeta(subscriptionId = Some(RequestId.Text("sub-1"))))
    val notif   = TaskStatusNotificationParams.fromGetTaskResult(snap, subMeta)
    val json    = notif.asJson
    assertEquals(
      json.asObject.map(_.keys.toSet),
      Some(Set("taskId", "status", "createdAt", "lastUpdatedAt", "ttlMs", "pollIntervalMs", "error", "statusMessage", "_meta", "vendor/code"))
    )
    assertEquals(json.hcursor.downField("resultType").focus, None)
    assertEquals(json.hcursor.downField("ttlMs").focus, Some(Json.Null))
    assertEquals(
      json.hcursor.downField("_meta").get[RequestId]("io.modelcontextprotocol/subscriptionId"),
      Right(RequestId.Text("sub-1"))
    )
    assertEquals(json.as[TaskStatusNotificationParams], Right(notif))

    // Rejects invalid fields identically to GetTaskResult
    assert(parse(s"""{"taskId":"","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1"}""").flatMap(_.as[TaskStatusNotificationParams]).isLeft)
    assert(parse(s"""{"taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","pollIntervalMs":0}""").flatMap(_.as[TaskStatusNotificationParams]).isLeft)
    assert(parse(s"""{"taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","ttlMs":-1}""").flatMap(_.as[TaskStatusNotificationParams]).isLeft)
    assert(parse(s"""{"taskId":"t1","status":"working","createdAt":"$ts1","lastUpdatedAt":"$ts1","statusMessage":""}""").flatMap(_.as[TaskStatusNotificationParams]).isLeft)
    assert(parse("123").flatMap(_.as[TaskStatusNotificationParams]).isLeft)
