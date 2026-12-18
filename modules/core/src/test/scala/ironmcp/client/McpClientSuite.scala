package ironmcp
package client

import cats.effect.IO
import io.circe.syntax.*
import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*
import munit.CatsEffectSuite

/** McpClient against a transport that answers whatever the test says: the replies a well-behaved server never
  * sends, and the calls ClientSuite makes only with arguments.
  */
class McpClientSuite extends CatsEffectSuite:

  /** Records each request and answers it with `reply`. */
  private def scripted(
      reply: JsonRpcMessage.Request => JsonRpcMessage,
      handlers: InputHandlers[IO] = InputHandlers.none[IO]
  ): IO[(McpClient[IO], IO[List[JsonRpcMessage.Request]])] =
    for
      sent <- IO.ref(List.empty[JsonRpcMessage.Request])
      transport = new ClientTransport[IO]:
                    def request(message: JsonRpcMessage.Request)     = sent.update(_ :+ message).as(reply(message))
                    def notify(message: JsonRpcMessage.Notification) = IO.unit
      client <- McpClient[IO](transport, handlers = handlers)
    yield (client, sent.get)

  private def ok(result: Json): JsonRpcMessage.Request => JsonRpcMessage = r => JsonRpcMessage.Success(r.id, result)

  private def params(r: JsonRpcMessage.Request): JsonObject = r.params.flatMap(_.asObject).getOrElse(JsonObject.empty)

  test("an empty method name is refused before anything is sent"):
    for
      (client, sent) <- scripted(ok(Json.obj()))
      error          <- client.request[Json]("").attempt
      none           <- sent
    yield
      assertEquals(error.left.map(_.getClass), Left(classOf[McpClientError.Malformed]))
      assertEquals(none, Nil)

  test("a result that doesn't decode as the answer is Malformed, naming the method"):
    scripted(ok(Json.obj("tools" -> Json.fromString("not a list")))).flatMap((client, _) => client.listTools().attempt).map {
      case Left(McpClientError.Malformed(reason)) => assert(reason.startsWith("tools/list:"), reason)
      case other                                  => fail(s"$other")
    }

  test("a reply that is neither a success nor a failure is Malformed"):
    scripted(_ => JsonRpcMessage.Notification("x", None)).flatMap((client, _) => client.discover.attempt).map {
      case Left(McpClientError.Malformed(reason)) => assert(reason.contains("unexpected"), reason)
      case other                                  => fail(s"$other")
    }

  test("the listing calls send no cursor when given none, and getPrompt no arguments"):
    val empty = Json.obj("ttlMs" -> 0.asJson, "cacheScope" -> "private".asJson)
    for
      (client, sent) <- scripted {
                          case r if (r.method: String) == "prompts/get" => JsonRpcMessage.Success(r.id, Json.obj("messages" -> Json.arr()))
                          case r if (r.method: String) == "resources/list" => JsonRpcMessage.Success(r.id, empty.deepMerge(Json.obj("resources" -> Json.arr())))
                          case r => JsonRpcMessage.Success(r.id, empty.deepMerge(Json.obj("resourceTemplates" -> Json.arr())))
                        }
      _              <- client.listResources()
      _              <- client.listResourceTemplates()
      _              <- client.getPrompt("summarize")
      requests       <- sent
    yield
      assertEquals(requests.map(_.method: String), List("resources/list", "resources/templates/list", "prompts/get"))
      assert(requests.take(2).forall(r => !params(r).contains("cursor")))
      assertEquals(params(requests(2))("arguments"), Some(Json.obj()))

  test("complete sends context arguments only when there are some"):
    for
      (client, sent) <- scripted(ok(Json.obj("completion" -> Json.obj("values" -> Json.arr()))))
      _              <- client.complete(CompletionReference.ForPrompt("p"), "city", "Pa", Map("country" -> "FR"))
      _              <- client.complete(CompletionReference.ForPrompt("p"), "city", "Pa")
      requests       <- sent
    yield
      assertEquals(params(requests(0))("context"), Some(Json.obj("arguments" -> Json.obj("country" -> "FR".asJson))))
      assertEquals(params(requests(1))("context"), None)

  test("callToolGathering retries an input_required that asks nothing, then returns the result"):
    for
      (client, sent) <- scripted { r =>
                          if params(r).contains("requestState") then JsonRpcMessage.Success(r.id, CallToolResult.text("done").asJson)
                          else JsonRpcMessage.Success(r.id, InputRequiredResult(requestState = Some("s1")).asJson)
                        }
      result         <- client.callToolGathering("t")
      requests       <- sent
    yield
      assertEquals(result.content, List(ContentBlock.Text("done")))
      assertEquals(params(requests(1))("requestState"), Some("s1".asJson))

  test("answer: an undecodable request, bad params, an unknown method and a missing handler each fail clearly"):
    for
      (client, _) <- scripted(ok(Json.obj()))
      notARequest <- client.answer("k", Json.fromString("x")).attempt
      (eliciting, _) <- scripted(ok(Json.obj()), InputHandlers.elicitation[IO](_ => IO.pure(ElicitResult(ElicitAction.Cancel))))
      badParams   <- eliciting.answer("k", InputRequest(InputRequest.ElicitMethod, Some(Json.fromString("x"))).asJson).attempt
      noParams    <- eliciting.answer("k", InputRequest(InputRequest.ElicitMethod).asJson).attempt
      unknown     <- client.answer("k", InputRequest("tasks/get", Some(Json.obj())).asJson).attempt
      noHandler   <- client.answer("k", InputRequest.listRoots.asJson).attempt
      (rooting, _) <- scripted(ok(Json.obj()), InputHandlers.roots[IO](IO.pure(Nil)))
      rootsBare   <- rooting.answer("k", Json.obj("method" -> "roots/list".asJson))
    yield
      assert(notARequest.left.exists(_.isInstanceOf[McpClientError.Malformed]), notARequest.toString)
      assert(badParams.left.exists(_.isInstanceOf[McpClientError.Malformed]), badParams.toString)
      assert(noParams.left.exists(_.isInstanceOf[McpClientError.Malformed]), noParams.toString)
      assertEquals(unknown.left.toOption, Some(McpClientError.UnsupportedInputRequest("k", "tasks/get")))
      assertEquals(noHandler.left.toOption, Some(McpClientError.UnsupportedInputRequest("k", "roots/list")))
      assertEquals(rootsBare, ListRootsResult(Nil).asJson)

  test("an HTTP error's message names the status, and the challenge when there is one"):
    assertEquals(McpClientError.Http(401, List("Bearer realm=\"x\""), "").getMessage, "HTTP 401 (Bearer realm=\"x\")")
    assertEquals(McpClientError.Http(503, Nil, "busy").getMessage, "HTTP 503")

  test("extensions default to absent and can be declared via apply and merged via withExtensions"):
    val tasksExt  = "io.modelcontextprotocol/tasks"
    val eventsExt = "io.modelcontextprotocol/events"
    val customExt = "example.com/custom"
    val customV1  = JsonObject("version" -> 1.asJson)
    val customV2  = JsonObject("version" -> 2.asJson)

    def wireExtensions(r: JsonRpcMessage.Request): Option[Map[String, JsonObject]] =
      params(r)("_meta")
        .flatMap(_.as[RequestMeta].toOption)
        .flatMap(_.clientCapabilities.extensions)

    for
      sent <- IO.ref(List.empty[JsonRpcMessage.Request])
      transport = new ClientTransport[IO]:
                    def request(message: JsonRpcMessage.Request) =
                      sent.update(_ :+ message).as(JsonRpcMessage.Success(message.id, Json.obj()))
                    def notify(message: JsonRpcMessage.Notification) = IO.unit
      base <- McpClient[IO](transport, handlers = InputHandlers.roots[IO](IO.pure(Nil)))
      stillEmpty = base.withExtensions(Map.empty)
      withTasks <- McpClient[IO](transport, extensions = Map(tasksExt -> JsonObject.empty, customExt -> customV1))
      composed = withTasks.withExtensions(Map(eventsExt -> JsonObject.empty, customExt -> customV2))
      fromBase = base.withExtensions(Map(tasksExt -> JsonObject.empty, eventsExt -> JsonObject.empty))
      _        <- base.request[Json]("ping")
      _        <- stillEmpty.request[Json]("ping")
      _        <- withTasks.request[Json]("ping")
      _        <- composed.request[Json]("ping")
      _        <- fromBase.request[Json]("ping")
      requests <- sent.get
    yield
      assertEquals(base.extensions, Map.empty[String, JsonObject])
      assertEquals(base.capabilities.extensions, None)
      assertEquals(stillEmpty.capabilities.extensions, None)
      assertEquals(withTasks.extensions, Map(tasksExt -> JsonObject.empty, customExt -> customV1))
      assertEquals(withTasks.capabilities.extensions, Some(Map(tasksExt -> JsonObject.empty, customExt -> customV1)))
      assertEquals(
        composed.extensions,
        Map(tasksExt -> JsonObject.empty, eventsExt -> JsonObject.empty, customExt -> customV2)
      )
      assertEquals(
        composed.capabilities.extensions,
        Some(Map(tasksExt -> JsonObject.empty, eventsExt -> JsonObject.empty, customExt -> customV2))
      )
      assert(fromBase.capabilities.roots.isDefined)
      assertEquals(fromBase.capabilities.extensions, Some(Map(tasksExt -> JsonObject.empty, eventsExt -> JsonObject.empty)))
      // base, stillEmpty, and fromBase share one request-id counter
      assertEquals(requests(0).id, RequestId.Num(1L))
      assertEquals(requests(1).id, RequestId.Num(2L))
      assertEquals(requests(4).id, RequestId.Num(3L))
      // withTasks and composed share a separate request-id counter
      assertEquals(requests(2).id, RequestId.Num(1L))
      assertEquals(requests(3).id, RequestId.Num(2L))
      // Verify exact wire _meta.io.modelcontextprotocol/clientCapabilities.extensions
      assertEquals(wireExtensions(requests(0)), None)
      assertEquals(
        params(requests(0))("_meta").flatMap(_.hcursor.downField("io.modelcontextprotocol/clientCapabilities").downField("extensions").focus),
        None
      )
      assertEquals(wireExtensions(requests(1)), None)
      assertEquals(wireExtensions(requests(2)), Some(Map(tasksExt -> JsonObject.empty, customExt -> customV1)))
      assertEquals(
        wireExtensions(requests(3)),
        Some(Map(tasksExt -> JsonObject.empty, eventsExt -> JsonObject.empty, customExt -> customV2))
      )
      assertEquals(wireExtensions(requests(4)), Some(Map(tasksExt -> JsonObject.empty, eventsExt -> JsonObject.empty)))
