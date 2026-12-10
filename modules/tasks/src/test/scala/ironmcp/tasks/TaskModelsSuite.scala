package ironmcp
package tasks

import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.{CallToolResult, ContentBlock, Iso8601Timestamp}
import ironmcp.tasks.TaskModels.*
import munit.FunSuite

class TaskModelsSuite extends FunSuite:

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
    val ts: Iso8601Timestamp = "2026-10-22T14:03:07Z"
    val created = CreateTaskResult(
      resultType = "task",
      taskId = "task-1234",
      status = TaskStatus.Working,
      pollIntervalMs = Some(1500L),
      ttlMs = Some(60000L),
      createdAt = Some(ts),
      lastUpdatedAt = Some(ts)
    )
    val json = created.asJson
    assertEquals(json.hcursor.get[String]("resultType"), Right("task"))
    assertEquals(json.hcursor.get[String]("taskId"), Right("task-1234"))
    assertEquals(json.hcursor.get[TaskStatus]("status"), Right(TaskStatus.Working))
    assertEquals(json.hcursor.get[Long]("pollIntervalMs"), Right(1500L))
    assertEquals(json.hcursor.get[String]("createdAt"), Right("2026-10-22T14:03:07Z"))
    assertEquals(json.hcursor.get[String]("lastUpdatedAt"), Right("2026-10-22T14:03:07Z"))

    assertEquals(json.as[CreateTaskResult], Right(created))

  test("GetTaskResult with inlined CallToolResult"):
    val callResult = CallToolResult(content = List(ContentBlock.Text("Report generated successfully.")))
    val createdAt: Iso8601Timestamp = "2026-10-22T14:03:07Z"
    val updatedAt: Iso8601Timestamp = "2026-10-22T14:03:09.250Z"
    val snapshot = GetTaskResult(
      taskId = "task-5678",
      status = TaskStatus.Completed,
      pollIntervalMs = Some(1000L),
      createdAt = Some(createdAt),
      lastUpdatedAt = Some(updatedAt),
      result = Some(callResult)
    )
    val json = snapshot.asJson
    assertEquals(json.hcursor.get[TaskStatus]("status"), Right(TaskStatus.Completed))
    assertEquals(json.hcursor.get[String]("createdAt"), Right("2026-10-22T14:03:07Z"))
    assertEquals(json.hcursor.get[String]("lastUpdatedAt"), Right("2026-10-22T14:03:09.250Z"))

    val decoded = json.as[GetTaskResult].fold(fail("GetTaskResult did not decode", _), identity)
    assertEquals(decoded, snapshot)
    val inlinedText = decoded.result.flatMap(_.content.headOption).collect { case ContentBlock.Text(t, _, _) => t: String }
    assertEquals(inlinedText, Some("Report generated successfully."))

  test("CreateTaskResult and GetTaskResult reject numeric or malformed timestamps"):
    val numericGet    = """{"taskId":"t1","status":"working","createdAt":1730847000}"""
    val malformedGet  = """{"taskId":"t1","status":"working","lastUpdatedAt":"not-a-timestamp"}"""
    val numericCreate = """{"resultType":"task","taskId":"t1","status":"working","createdAt":1730847000}"""
    val badCreate     = """{"resultType":"task","taskId":"t1","status":"working","lastUpdatedAt":"2026-10-22"}"""
    assert(parse(numericGet).flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse(malformedGet).flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse(numericCreate).flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse(badCreate).flatMap(_.as[CreateTaskResult]).isLeft)

  test("TaskStatus input_required and unknown status, plus default case class fields"):
    assertEquals((TaskStatus.InputRequired: TaskStatus).asJson.noSpaces, "\"input_required\"")
    assertEquals(io.circe.parser.decode[TaskStatus]("\"input_required\""), Right(TaskStatus.InputRequired))
    assert(io.circe.parser.decode[TaskStatus]("\"bogus\"").isLeft)
    val c = CreateTaskResult(taskId = "t1")
    val g = GetTaskResult(taskId = "t1", status = TaskStatus.Working)
    val x = CancelTaskResult(taskId = "t1")
    val u = UpdateTaskParams(taskId = "t1")
    assertEquals((c.resultType: String, c.status, g.result, x.status, u.inputResponses), ("task", TaskStatus.Working, None, TaskStatus.Cancelled, Map.empty))

  test("UpdateTaskParams allows omitted inputResponses and defaults to Map.empty"):
    assertEquals(parse("""{"taskId":"t1"}""").flatMap(_.as[UpdateTaskParams]), Right(UpdateTaskParams("t1", Map.empty)))
    assertEquals(parse("""{"taskId":"t1","inputResponses":null}""").flatMap(_.as[UpdateTaskParams]), Right(UpdateTaskParams("t1", Map.empty)))
    assert(parse("""{"taskId":"t1","inputResponses":"bad"}""").flatMap(_.as[UpdateTaskParams]).isLeft)

  test("CreateTaskResult defaults omitted resultType and status, and rejects resultType other than task"):
    assert(parse("""{"resultType":"complete","taskId":"t1","status":"working"}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse("""{"resultType":"other","taskId":"t1","status":"working"}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assertEquals(
      parse("""{"taskId":"t1"}""").flatMap(_.as[CreateTaskResult]),
      Right(CreateTaskResult(resultType = "task", taskId = "t1", status = TaskStatus.Working))
    )
    assertEquals(
      parse("""{"taskId":"t1","status":"working"}""").flatMap(_.as[CreateTaskResult]),
      Right(CreateTaskResult(resultType = "task", taskId = "t1", status = TaskStatus.Working))
    )
    assertEquals(
      parse("""{"resultType":"task","taskId":"t1","status":"working"}""").flatMap(_.as[CreateTaskResult]).map(_.taskId: String),
      Right("t1")
    )

  test("CancelTaskResult defaults omitted status to Cancelled"):
    assertEquals(
      parse("""{"taskId":"t1"}""").flatMap(_.as[CancelTaskResult]),
      Right(CancelTaskResult("t1", TaskStatus.Cancelled))
    )

  test("TaskModels omit None fields on encode and preserve intentional nested nulls"):
    val createdJson = CreateTaskResult(taskId = "t1").asJson
    assertEquals(createdJson.asObject.map(_.keys.toSet), Some(Set("resultType", "taskId", "status")))

    val nestedNullObj = JsonObject("note" -> Json.Null, "ok" -> true.asJson)
    val nestedNull    = Json.fromJsonObject(nestedNullObj)
    val getRes = GetTaskResult(
      taskId = "t1",
      status = TaskStatus.Completed,
      result = Some(CallToolResult(content = Nil, structuredContent = Some(nestedNullObj))),
      inputRequests = Some(Map("ask" -> nestedNull, "blank" -> Json.Null))
    )
    val getJson = getRes.asJson
    val getKeys = getJson.asObject.map(_.keys.toSet)
    assertEquals(getKeys, Some(Set("taskId", "status", "result", "inputRequests")))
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

    // TaskEvent.Created drops None call/owner, while legacy JSONL with explicit nulls still decodes
    val createdEv: TaskEvent = TaskEvent.Created("t1", None, None, 100L, 60000L, 10L)
    val createdEvJson = createdEv.asJson
    val createdObj = createdEvJson.hcursor.downField("Created").focus.flatMap(_.asObject).getOrElse(fail("missing Created"))
    assert(!createdObj.contains("call") && !createdObj.contains("owner"))
    assertEquals(createdEvJson.as[TaskEvent], Right(createdEv))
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
    // Empty taskId rejected on every wire model
    assert(parse("""{"resultType":"task","taskId":"","status":"working"}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse("""{"taskId":""}""").flatMap(_.as[GetTaskParams]).isLeft)
    assert(parse("""{"taskId":"","status":"working"}""").flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse("""{"taskId":""}""").flatMap(_.as[CancelTaskParams]).isLeft)
    assert(parse("""{"taskId":"","status":"cancelled"}""").flatMap(_.as[CancelTaskResult]).isLeft)
    assert(parse("""{"taskId":"","inputResponses":{}}""").flatMap(_.as[UpdateTaskParams]).isLeft)
    assert(parse("""{"taskId":"","status":"working"}""").flatMap(_.as[UpdateTaskResult]).isLeft)

    // Non-positive pollIntervalMs rejected on CreateTaskResult and GetTaskResult
    assert(parse("""{"resultType":"task","taskId":"t1","status":"working","pollIntervalMs":0}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse("""{"resultType":"task","taskId":"t1","status":"working","pollIntervalMs":-1}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse("""{"taskId":"t1","status":"working","pollIntervalMs":0}""").flatMap(_.as[GetTaskResult]).isLeft)
    assert(parse("""{"taskId":"t1","status":"working","pollIntervalMs":-1}""").flatMap(_.as[GetTaskResult]).isLeft)

    // Negative ttlMs rejected; zero ttlMs accepted (CacheTtlMs >= 0)
    assert(parse("""{"resultType":"task","taskId":"t1","status":"working","ttlMs":-5}""").flatMap(_.as[CreateTaskResult]).isLeft)
    assert(parse("""{"taskId":"t1","status":"working","ttlMs":-5}""").flatMap(_.as[GetTaskResult]).isLeft)
    assertEquals(
      parse("""{"resultType":"task","taskId":"t1","status":"working","ttlMs":0}""").flatMap(_.as[CreateTaskResult]).map(_.ttlMs: Option[Long]),
      Right(Some(0L))
    )
    assertEquals(
      parse("""{"taskId":"t1","status":"working","ttlMs":0}""").flatMap(_.as[GetTaskResult]).map(_.ttlMs: Option[Long]),
      Right(Some(0L))
    )

    // Empty statusMessage rejected on GetTaskResult
    assert(parse("""{"taskId":"t1","status":"working","statusMessage":""}""").flatMap(_.as[GetTaskResult]).isLeft)

    // Wrong resultType rejected on CreateTaskResult
    assert(parse("""{"resultType":"complete","taskId":"t1","status":"working"}""").flatMap(_.as[CreateTaskResult]).isLeft)
