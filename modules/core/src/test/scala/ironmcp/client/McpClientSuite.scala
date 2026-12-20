package ironmcp
package client

import cats.effect.IO
import io.circe.syntax.*
import io.circe.{Json, JsonObject}
import io.github.iltotore.iron.*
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

  test("default client info version is 0.15.0"):
    scripted(ok(Json.obj())).map { (client, _) =>
      assertEquals(client.info.version: String, "0.15.0")
    }

  test("InputHandlers declares form and url elicitation capabilities independently and merges both"):
    val formOnly = InputHandlers.elicitation[IO](_ => IO.pure(ElicitResult(ElicitAction.Decline)))
    val urlOnly  = InputHandlers.elicitUrl[IO](_ => IO.pure(ElicitResult(ElicitAction.Accept)))
    val urlAlt   = InputHandlers.elicitUrl[IO](_ => IO.pure(ElicitResult(ElicitAction.Cancel)))
    val both     = formOnly ++ urlOnly
    val replaced = urlOnly ++ urlAlt

    assertEquals(InputHandlers.none[IO].capabilities.elicitation, None)
    assertEquals(formOnly.capabilities.elicitation, Some(ElicitationCapability(form = Some(JsonObject.empty), url = None)))
    assertEquals(urlOnly.capabilities.elicitation, Some(ElicitationCapability(form = None, url = Some(JsonObject.empty))))
    assertEquals(
      both.capabilities.elicitation,
      Some(ElicitationCapability(form = Some(JsonObject.empty), url = Some(JsonObject.empty)))
    )
    val urlReq = InputRequest.elicitUrl(ElicitUrlParams("Sign in", "https://example.com/auth", "e-1")).asJson
    for
      (client, _) <- scripted(ok(Json.obj()), replaced)
      ans         <- client.answer("k", urlReq)
    yield assertEquals(ans.as[ElicitResult], Right(ElicitResult(ElicitAction.Cancel)))

  test("answer dispatches elicitation/create by mode for url and form requests"):
    val urlParams  = ElicitUrlParams("Sign in", "https://example.com/login", "elicit-1")
    val formParams = ElicitFormParams("Enter name", ObjectSchema.empty, mode = Some("form"))
    val formNoMode = Json.obj(
      "method" -> (InputRequest.ElicitMethod: String).asJson,
      "params" -> Json.obj("message" -> "Enter name".asJson, "requestedSchema" -> ObjectSchema.empty.asJson)
    )
    val badUrlParams = Json.obj(
      "method" -> (InputRequest.ElicitMethod: String).asJson,
      "params" -> Json.obj("mode" -> "url".asJson, "message" -> "Sign in".asJson)
    )
    val badMode = Json.obj(
      "method" -> (InputRequest.ElicitMethod: String).asJson,
      "params" -> Json.obj("mode" -> "sms".asJson, "message" -> "hi".asJson, "requestedSchema" -> ObjectSchema.empty.asJson)
    )
    val formHandler = InputHandlers.elicitation[IO](p => IO.pure(ElicitResult(ElicitAction.Accept, Some(JsonObject("msg" -> (p.message: String).asJson)))))
    val urlHandler  = InputHandlers.elicitUrl[IO](p => IO.pure(ElicitResult(ElicitAction.Accept, Some(JsonObject("id" -> (p.elicitationId: String).asJson)))))
    for
      (formOnly, _)  <- scripted(ok(Json.obj()), formHandler)
      (urlOnly, _)   <- scripted(ok(Json.obj()), urlHandler)
      (both, _)      <- scripted(ok(Json.obj()), formHandler ++ urlHandler)
      urlOk          <- urlOnly.answer("u", InputRequest.elicitUrl(urlParams).asJson)
      urlBothOk      <- both.answer("u", InputRequest.elicitUrl(urlParams).asJson)
      urlMissing     <- formOnly.answer("u", InputRequest.elicitUrl(urlParams).asJson).attempt
      urlMalformed   <- urlOnly.answer("u", badUrlParams).attempt
      formOk         <- formOnly.answer("f", InputRequest.elicit(formParams).asJson)
      formNoModeOk   <- formOnly.answer("f", formNoMode)
      formMissing    <- urlOnly.answer("f", InputRequest.elicit(formParams).asJson).attempt
      formBadMode    <- formOnly.answer("f", badMode).attempt
    yield
      assertEquals(urlOk.as[ElicitResult], Right(ElicitResult(ElicitAction.Accept, Some(JsonObject("id" -> "elicit-1".asJson)))))
      assertEquals(urlBothOk.as[ElicitResult], Right(ElicitResult(ElicitAction.Accept, Some(JsonObject("id" -> "elicit-1".asJson)))))
      assertEquals(urlMissing.left.toOption, Some(McpClientError.UnsupportedInputRequest("u", "elicitation/create")))
      assert(urlMalformed.left.exists(_.isInstanceOf[McpClientError.Malformed]), urlMalformed.toString)
      assertEquals(formOk.as[ElicitResult], Right(ElicitResult(ElicitAction.Accept, Some(JsonObject("msg" -> "Enter name".asJson)))))
      assertEquals(formNoModeOk.as[ElicitResult], Right(ElicitResult(ElicitAction.Accept, Some(JsonObject("msg" -> "Enter name".asJson)))))
      assertEquals(formMissing.left.toOption, Some(McpClientError.UnsupportedInputRequest("f", "elicitation/create")))
      assert(formBadMode.left.exists(_.isInstanceOf[McpClientError.Malformed]), formBadMode.toString)

  test("allTools stops on repeated nextCursor instead of looping forever"):
    def toolPage(name: String, next: String): Json =
      Json.obj(
        "tools"      -> Json.arr(Tool(name = name.assume, inputSchema = ObjectSchema.empty).asJson),
        "ttlMs"      -> 0.asJson,
        "cacheScope" -> "private".asJson,
        "nextCursor" -> next.asJson
      )
    for
      (selfLoop, selfSent) <- scripted(r => JsonRpcMessage.Success(r.id, toolPage("t", "c1")))
      selfTools            <- selfLoop.allTools
      selfRequests         <- selfSent
      (cycle, cycleSent)   <- scripted { r =>
                                params(r)("cursor").flatMap(_.asString) match
                                  case None       => JsonRpcMessage.Success(r.id, toolPage("t0", "c1"))
                                  case Some("c1") => JsonRpcMessage.Success(r.id, toolPage("t1", "c2"))
                                  case Some(_)    => JsonRpcMessage.Success(r.id, toolPage("t2", "c1"))
                              }
      cycleTools           <- cycle.allTools
      cycleRequests        <- cycleSent
    yield
      assertEquals(selfTools.map(_.name: String), List("t", "t"))
      assertEquals(selfRequests.size, 2)
      assertEquals(cycleTools.map(_.name: String), List("t0", "t1", "t2"))
      assertEquals(cycleRequests.size, 3)
