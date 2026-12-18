package ironmcp
package http

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Queue
import cats.syntax.all.*
import com.comcast.ip4s.{ipv4, port}
import fs2.Stream
import io.circe.{Decoder, Json, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.client.{ClientTransport, McpClient}
import ironmcp.protocol.*
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.*
import munit.CatsEffectSuite
import org.http4s.{Headers, HttpRoutes, Uri}
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.log4cats.noop.NoOpLogger

import scala.concurrent.duration.*

/** Offline loopback tests for [[McpHttpClient.ember]] against a real
  * [[McpHttp.routes]] + Ember server on an ephemeral `127.0.0.1:0` port.
  */
class HttpEmberSuite extends CatsEffectSuite:

  final case class Steps(steps: Int :| GreaterEqual[1]) derives Decoder, JsonSchemaOf

  private val metaJson = Json.obj(
    ReservedMeta.ProtocolVersion    -> Json.fromString(LatestProtocolVersion),
    ReservedMeta.ClientCapabilities -> Json.obj()
  )

  private def customServer(
      onRequest: (JsonRpcMessage.Request, NotificationSink[IO]) => IO[Option[JsonRpcMessage]]
  ): ServerHandler[IO] = new ServerHandler[IO]:
    def handle(message: JsonRpcMessage): IO[Option[JsonRpcMessage]] =
      handleEmitting(message, NotificationSink.discard[IO])

    override def handleEmitting(message: JsonRpcMessage, emit: NotificationSink[IO]): IO[Option[JsonRpcMessage]] =
      message match
        case req: JsonRpcMessage.Request => onRequest(req, emit)
        case _                           => IO.pure(None)

    def handleRecovering(message: JsonRpcMessage)(using cats.ApplicativeThrow[IO]): IO[Option[JsonRpcMessage]] =
      handle(message)

    override def handleEmittingRecovering(message: JsonRpcMessage, emit: NotificationSink[IO])(using
        cats.ApplicativeThrow[IO]
    ): IO[Option[JsonRpcMessage]] =
      handleEmitting(message, emit)

  private def withLoopbackServer[A](routes: HttpRoutes[IO])(use: Uri => IO[A]): IO[A] =
    EmberServerBuilder
      .default[IO]
      .withLogger(NoOpLogger[IO])
      .withHost(ipv4"127.0.0.1")
      .withPort(port"0")
      .withHttpApp(routes.orNotFound)
      .withShutdownTimeout(100.millis)
      .build
      .use { srv =>
        val boundPort = srv.address.getPort
        val uri       = Uri.unsafeFromString(s"http://127.0.0.1:$boundPort/mcp")
        use(uri)
      }

  test("McpHttpClient.ember delivers SSE progress notifications to onNotification and returns final reply"):
    val countdown = McpTool.reporting[IO, Steps]("countdown", "Counts down with progress.") { (args, emit) =>
      val n = args.steps: Int
      (1 to n).toList.traverse_(i => emit.progress(i.toDouble, Some(n.toDouble), Some(s"step $i"))).as(s"Done $n")
    }
    val server = McpServer[IO](
      info = Implementation("ember-progress-test", "0.1.0"),
      tools = Some(ToolSet.of(countdown))
    )

    withLoopbackServer(McpHttp.routes(server)) { endpoint =>
      for
        seen <- Ref.of[IO, List[JsonRpcMessage.Notification]](Nil)
        result <- McpHttpClient
                    .ember[IO](
                      endpoint = endpoint,
                      onNotification = Some(n => seen.update(_ :+ n))
                    )
                    .use { transport =>
                      McpClient[IO](transport).flatMap(
                        _.callTool("countdown", JsonObject("steps" -> 3.asJson), progressToken = Some(ProgressToken.Num(42)))
                      )
                    }
        notifs <- seen.get
      yield
        assertEquals(notifs.map(_.method: String), List("notifications/progress", "notifications/progress", "notifications/progress"))
        result match
          case r: CallToolResult =>
            val text = r.content.collectFirst { case ContentBlock.Text(t, _, _) => t }.getOrElse("")
            assertEquals(text, "Done 3")
          case other => fail(s"expected CallToolResult, got $other")
    }

  test("McpHttpClient.ember streams incremental events/stream SSE notifications via onNotification and handles cancellation"):
    val streamReq = new JsonRpcMessage.Request(
      RequestId.Num(10),
      "events/stream",
      Some(Json.obj("name" -> Json.fromString("alerts"), "_meta" -> metaJson))
    )
    val activeNotif = new JsonRpcMessage.Notification(
      "notifications/events/active",
      Some(Json.obj("cursor" -> Json.fromString("c0"), "truncated" -> Json.False, "heartbeatMs" -> Json.fromInt(30000)))
    )
    val eventNotif = new JsonRpcMessage.Notification(
      "notifications/events/event",
      Some(
        Json.obj(
          "eventId"   -> Json.fromString("e1"),
          "name"      -> Json.fromString("alerts"),
          "timestamp" -> Json.fromString("2026-12-18T00:00:00Z"),
          "data"      -> Json.obj("level" -> Json.fromString("high")),
          "cursor"    -> Json.fromString("c1")
        )
      )
    )
    val heartbeatNotif = new JsonRpcMessage.Notification(
      "notifications/events/heartbeat",
      Some(Json.obj("cursor" -> Json.fromString("c1")))
    )

    for
      serverPush     <- Queue.unbounded[IO, JsonRpcMessage.Notification]
      clientReceived <- Queue.unbounded[IO, JsonRpcMessage.Notification]
      server = customServer { (_, emit) =>
                 emit(activeNotif) *>
                   Stream.fromQueueUnterminated(serverPush).evalMap(emit).compile.drain.as(None)
               }
      _ <- withLoopbackServer(McpHttp.routes(server)) { endpoint =>
             McpHttpClient
               .ember[IO](
                 endpoint = endpoint,
                 onNotification = Some(n => clientReceived.offer(n)),
                 idleConnectionTime = Some(Duration.Inf)
               )
               .use { transport =>
                 for
                   fiber <- transport.request(streamReq).start
                   // Active arrives immediately before any further event is pushed
                   gotActive <- clientReceived.take.timeout(5.seconds)
                   _          = assertEquals(gotActive.method: String, "notifications/events/active")
                   _         <- serverPush.offer(eventNotif)
                   gotEvent  <- clientReceived.take.timeout(5.seconds)
                   _          = assertEquals(gotEvent.method: String, "notifications/events/event")
                   _         <- serverPush.offer(heartbeatNotif)
                   gotHb     <- clientReceived.take.timeout(5.seconds)
                   _          = assertEquals(gotHb.method: String, "notifications/events/heartbeat")
                   _         <- fiber.cancel.timeout(5.seconds)
                 yield ()
               }
           }
    yield ()

  test("McpHttpClient.ember defaults preserve source compatibility for existing callers"):
    val server = customServer { (req, emit) =>
      val note = new JsonRpcMessage.Notification("notifications/progress", Some(Json.obj("progress" -> Json.fromInt(1))))
      emit(note) *> IO.pure(Some(JsonRpcMessage.Success(req.id, Json.obj("ok" -> Json.True))))
    }
    val req = new JsonRpcMessage.Request(RequestId.Num(1), "ping", Some(Json.obj("_meta" -> metaJson)))

    withLoopbackServer(McpHttp.routes(server)) { endpoint =>
      // Inferred F[_] with single argument and default onNotification/headers/logger/paramHeaders/timeouts
      val inferred: Resource[IO, ClientTransport[IO]] = McpHttpClient.ember(endpoint)
      val withNamed: Resource[IO, ClientTransport[IO]] = McpHttpClient.ember[IO](
        endpoint,
        headers = Some(IO.pure(Headers.empty)),
        paramHeaders = (_, _) => Map.empty
      )
      for
        r1 <- inferred.use(_.request(req))
        r2 <- withNamed.use(_.request(req))
      yield
        assertEquals(r1, JsonRpcMessage.Success(req.id, Json.obj("ok" -> Json.True)))
        assertEquals(r2, JsonRpcMessage.Success(req.id, Json.obj("ok" -> Json.True)))
    }

  test("McpHttpClient.ember idleConnectionTime and timeout control quiet SSE streams and slow headers"):
    val req    = new JsonRpcMessage.Request(RequestId.Num(7), "events/stream", Some(Json.obj("name" -> Json.fromString("alerts"), "_meta" -> metaJson)))
    val active = new JsonRpcMessage.Notification("notifications/events/active", Some(Json.obj("cursor" -> Json.Null)))
    val second = new JsonRpcMessage.Notification("notifications/events/heartbeat", Some(Json.obj("cursor" -> Json.Null)))

    val quietSseServer = customServer { (r, emit) =>
      emit(active) *> IO.sleep(300.millis) *> emit(second) *> IO.pure(Some(JsonRpcMessage.Success(r.id, Json.obj("resultType" -> Json.fromString("complete")))))
    }

    val slowHeaderServer = customServer { (r, _) =>
      IO.sleep(300.millis) *> IO.pure(Some(JsonRpcMessage.Success(r.id, Json.obj("ok" -> Json.True))))
    }

    for
      // 1) Short idleConnectionTime aborts a quiet SSE stream before the second event arrives
      shortIdleOutcome <- withLoopbackServer(McpHttp.routes(quietSseServer)) { endpoint =>
                            McpHttpClient
                              .ember[IO](
                                endpoint = endpoint,
                                onNotification = Some(_ => IO.unit),
                                timeout = Some(100.millis),
                                idleConnectionTime = Some(120.millis)
                              )
                              .use(_.request(req).attempt)
                          }
      // 2) Infinite idleConnectionTime lets the quiet SSE stream complete and deliver both notifications
      seen <- Ref.of[IO, List[String]](Nil)
      infIdleOutcome <- withLoopbackServer(McpHttp.routes(quietSseServer)) { endpoint =>
                          McpHttpClient
                            .ember[IO](
                              endpoint = endpoint,
                              onNotification = Some(n => seen.update(_ :+ (n.method: String))),
                              idleConnectionTime = Some(Duration.Inf)
                            )
                            .use(_.request(req))
                        }
      got <- seen.get
      // 3) Short header timeout aborts a server that delays headers past timeout
      slowHeaderOutcome <- withLoopbackServer(McpHttp.routes(slowHeaderServer)) { endpoint =>
                             McpHttpClient
                               .ember[IO](
                                 endpoint = endpoint,
                                 timeout = Some(100.millis),
                                 idleConnectionTime = Some(Duration.Inf)
                               )
                               .use(_.request(new JsonRpcMessage.Request(RequestId.Num(8), "ping", Some(Json.obj("_meta" -> metaJson)))).attempt)
                           }
    yield
      assert(shortIdleOutcome.isLeft, s"expected short idleConnectionTime to fail, got $shortIdleOutcome")
      assertEquals(got, List("notifications/events/active", "notifications/events/heartbeat"))
      assert(infIdleOutcome.isInstanceOf[JsonRpcMessage.Success])
      assert(slowHeaderOutcome.isLeft, s"expected short timeout to fail, got $slowHeaderOutcome")
