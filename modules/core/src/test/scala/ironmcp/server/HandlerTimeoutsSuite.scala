package ironmcp
package server

import cats.effect.{Deferred, IO}
import io.circe.{Decoder, Json}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import munit.CatsEffectSuite

import scala.concurrent.duration.*

/** Per-request deadlines around a [[ServerHandler]]: which limit applies, what
  * a request that runs out of time gets back, and that it is cancelled.
  */
class HandlerTimeoutsSuite extends CatsEffectSuite:

  final case class NoArgs() derives Decoder, JsonSchemaOf

  private val meta = RequestMeta(LatestProtocolVersion, ClientCapabilities.none)

  private def request(method: String, params: Option[Json] = None): JsonRpcMessage.Request =
    JsonRpcMessage.Request(RequestId.Num(7), method.refineUnsafe, params)

  private def call(tool: String): JsonRpcMessage.Request =
    request("tools/call", Some(Json.obj("_meta" -> meta.asJson, "name" -> tool.asJson, "arguments" -> Json.obj())))

  private def server(onCancel: IO[Unit] = IO.unit) = McpServer[IO](
    info = Implementation(name = "timeouts-suite", version = "0.1.0"),
    tools = Some(
      ToolSet.of(
        McpTool[NoArgs]("slow", "Never finishes.")(_ => IO.never[String].onCancel(onCancel)),
        McpTool[NoArgs]("quick", "Answers at once.")(_ => IO.pure("done"))
      )
    ),
    customHandlers = Map(
      "x/slow" -> (_ => IO.never[Either[JsonRpcError, Json]].onCancel(onCancel)),
      "x/fast" -> (_ => IO.pure(Right(Json.fromString("fast"))))
    )
  )

  private def toolResult(reply: Option[JsonRpcMessage]): CallToolResult = reply match
    case Some(JsonRpcMessage.Success(RequestId.Num(7), result)) =>
      result.as[CallToolResult].fold(e => fail("not a CallToolResult", e), identity)
    case other => fail(s"not a success: $other")

  private def failure(reply: Option[JsonRpcMessage]): JsonRpcError = reply match
    case Some(JsonRpcMessage.Failure(Some(RequestId.Num(7)), error)) => error
    case other                                                      => fail(s"not a failure: $other")

  test("limitFor: the tool's limit, then the method's, then the default, then none"):
    val timeouts = HandlerTimeouts(
      default = Some(30.seconds),
      methods = Map("tools/call" -> 10.seconds, "x/slow" -> 5.seconds),
      tools = Map("slow" -> 1.second)
    )
    def params(name: String) = Some(Json.obj("name" -> name.asJson))
    assertEquals(timeouts.limitFor("tools/call", params("slow")), Some(1.second))
    assertEquals(timeouts.limitFor("tools/call", params("quick")), Some(10.seconds))
    assertEquals(timeouts.limitFor("tools/call", None), Some(10.seconds))
    assertEquals(timeouts.limitFor("x/slow", params("slow")), Some(5.seconds))
    assertEquals(timeouts.limitFor("resources/read", None), Some(30.seconds))
    assertEquals(HandlerTimeouts().limitFor("resources/read", None), None)
    assertEquals(HandlerTimeouts(2.seconds).limitFor("anything", None), Some(2.seconds))

  test("default leaves long-lived streams alone; an explicit method entry still bounds them"):
    val timeouts = HandlerTimeouts(default = Some(1.second), methods = Map("events/stream" -> 1.minute))
    assertEquals(timeouts.limitFor("subscriptions/listen", None), None)
    assertEquals(timeouts.limitFor("events/stream", None), Some(1.minute))
    assertEquals(timeouts.copy(longLived = Set.empty).limitFor("subscriptions/listen", None), Some(1.second))

  test("a handler that will not cancel is still answered on time"):
    val stubborn = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage) = IO.uncancelable(_ => IO.sleep(5.seconds)).as(None)
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]) = handle(message)
    stubborn.withTimeouts(HandlerTimeouts(30.millis)).handle(request("x/stuck")).timeout(2.seconds).map { reply =>
      assertEquals(failure(reply).message: String, "x/stuck timed out after 30 milliseconds")
    }

  test("a handler's own error passes through a limit untouched"):
    val boom = new ServerHandler[IO]:
      def handle(message: JsonRpcMessage) = IO.raiseError(new RuntimeException("boom"))
      def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]) = handle(message)
    boom.withTimeouts(HandlerTimeouts(1.second)).handle(request("x/boom")).attempt.map { result =>
      assertEquals(result.left.map(_.getMessage), Left("boom"))
    }

  test("a limit must be positive"):
    intercept[IllegalArgumentException](HandlerTimeouts(Duration.Zero))
    intercept[IllegalArgumentException](HandlerTimeouts(methods = Map("x/slow" -> (-1).second)))
    intercept[IllegalArgumentException](HandlerTimeouts(tools = Map("slow" -> Duration.Zero)))

  test("a tool that runs out of time is an isError result, and its fiber is cancelled"):
    for
      cancelled <- Deferred[IO, Unit]
      handler    = server(cancelled.complete(()).void).withTimeouts(HandlerTimeouts(tools = Map("slow" -> 50.millis)))
      reply     <- handler.handle(call("slow"))
      _         <- cancelled.get.timeout(1.second)
    yield
      val result = toolResult(reply)
      assertEquals(result.isError, Some(true))
      assertEquals(result.content, List(ContentBlock.Text("Tool 'slow' timed out after 50 milliseconds.")))

  test("a tool under its limit answers normally"):
    server().withTimeouts(HandlerTimeouts(50.millis)).handle(call("quick")).map { reply =>
      assertEquals(toolResult(reply).content, List(ContentBlock.Text("done")))
    }

  test("a tools/call without a name still times out, under the method's limit"):
    val handler = HandlerTimeouts.wrap(
      new ServerHandler[IO]:
        def handle(message: JsonRpcMessage) = IO.never
        def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]) = IO.never
      ,
      HandlerTimeouts(methods = Map("tools/call" -> 20.millis))
    )
    handler.handle(request("tools/call")).map { reply =>
      assertEquals(toolResult(reply).content, List(ContentBlock.Text("Tool '' timed out after 20 milliseconds.")))
    }

  test("any other method that runs out of time is -32603 with data.timeoutMs"):
    for
      cancelled <- Deferred[IO, Unit]
      handler    = server(cancelled.complete(()).void).withTimeouts(HandlerTimeouts(methods = Map("x/slow" -> 40.millis)))
      reply     <- handler.handleRecovering(request("x/slow"))
      _         <- cancelled.get.timeout(1.second)
    yield
      val error = failure(reply)
      assertEquals(error.code, ErrorCode.InternalError)
      assertEquals(error.message: String, "x/slow timed out after 40 milliseconds")
      assertEquals(error.data, Some(Json.obj("timeoutMs" -> Json.fromLong(40))))

  test("every entry point is bounded: handle, handleRecovering, and both emitting forms"):
    val handler = server().withTimeouts(HandlerTimeouts(30.millis))
    val sink    = NotificationSink.discard[IO]
    for
      a <- handler.handle(request("x/slow"))
      b <- handler.handleRecovering(request("x/slow"))
      c <- handler.handleEmitting(request("x/slow"), sink)
      d <- handler.handleEmittingRecovering(request("x/slow"), sink)
    yield List(a, b, c, d).foreach(r => assertEquals(failure(r).code, ErrorCode.InternalError))

  test("requests without a limit, and notifications, pass straight through"):
    val handler = server().withTimeouts(HandlerTimeouts(methods = Map("x/slow" -> 30.millis)))
    for
      fast   <- handler.handleEmitting(request("x/fast"), NotificationSink.discard[IO])
      notice <- handler.handle(JsonRpcMessage.Notification("notifications/cancelled", None))
    yield
      assertEquals(fast, Some(JsonRpcMessage.Success(RequestId.Num(7), Json.fromString("fast"))))
      assertEquals(notice, None)
