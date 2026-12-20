package ironmcp
package events

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO}
import io.circe.{Decoder, Encoder, JsonObject}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.schema.JsonSchemaOf
import munit.CatsEffectSuite

import scala.concurrent.duration.*

class EventDefinitionSuite extends CatsEffectSuite:

  type RepoSlug = String :| (Match["^[a-z0-9-]+/[a-z0-9-]+$"] DescribedAs "owner/repo slug")
  type Priority = Int :| (Interval.Closed[1, 5] DescribedAs "priority 1..5")

  final case class IssueFilter(repo: RepoSlug, minPriority: Option[Priority] = None) derives Decoder, JsonSchemaOf
  final case class IssuePayload(number: Int, title: String) derives Encoder.AsObject, JsonSchemaOf

  test("McpEvent derives inputSchema and payloadSchema from Iron types and merges x-mcp-header"):
    val builder = McpEvent[IssueFilter, IssuePayload](
      name = "github.issue.opened",
      description = "Emitted when a new issue is opened.",
      delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push),
      title = Some("Issue Opened"),
      headerParams = Map("repo" -> "Repo")
    )
    val event = builder.build[IO]()

    assertEquals(event.definition.name: String, "github.issue.opened")
    assertEquals(event.definition.title.map(t => t: String), Some("Issue Opened"))
    assert(event.supports(EventDeliveryMode.Poll))
    assert(event.supports(EventDeliveryMode.Push))
    assert(!event.supports(EventDeliveryMode.Webhook))

    val repoProp = event.definition.inputSchema.properties.getOrElse("repo", fail("missing repo property"))
    assertEquals(repoProp.hcursor.get[String]("type"), Right("string"))
    assertEquals(repoProp.hcursor.get[String]("x-mcp-header"), Right("Repo"))
    assertEquals(event.headerParams, Map("repo" -> "Repo"))
    assertEquals(event.definition.inputSchema.required, List("repo"))

    assertEquals(event.definition.payloadSchema("type"), Some("object".asJson))
    assert(event.validateArgs(JsonObject("repo" -> "acme/app".asJson, "minPriority" -> 3.asJson)).isRight)
    assert(event.validateArgs(JsonObject("repo" -> "INVALID".asJson)).isLeft)
    assert(event.validateArgs(JsonObject("repo" -> "acme/app".asJson, "minPriority" -> 9.asJson)).isLeft)

    intercept[IllegalArgumentException] {
      event.withHeaderParams(Map("doesNotExist" -> "X")): Unit
    }: Unit

  test("McpEvent.fromBuffer wires poll and push cleanly to a ReplayBuffer"):
    for
      buf <- ReplayBuffer.inMemory[IO]()
      builder = McpEvent[IssueFilter, IssuePayload](
        name = "github.issue.opened",
        description = "New issues",
        delivery = NonEmptyList.of(EventDeliveryMode.Poll, EventDeliveryMode.Push)
      )
      event = builder.fromBuffer[IO](_ => IO.pure(buf))
      _    <- buf.publish(builder.occurrence("e1", "2026-12-17T10:00:00Z", IssuePayload(1, "Bug")))
      poll <- event.pollHandler.getOrElse(fail("missing pollHandler"))(None, JsonObject("repo" -> "acme/app".asJson), Some("0"), None, None)
    yield
      assertEquals(poll.events.size, 1)
      assertEquals(poll.events.head.eventId: String, "e1")
      assertEquals(poll.events.head.data("number"), Some(1.asJson))
      assertEquals(poll.events.head.cursor, None)
      assertEquals(poll.cursor, Some("1"))

  test("EventSet paginates deterministically and DynamicEventSet emits listChanged notifications"):
    val e1 = McpEvent[IssueFilter, IssuePayload]("e.1", "first", NonEmptyList.one(EventDeliveryMode.Poll)).build[IO]()
    val e2 = McpEvent[IssueFilter, IssuePayload]("e.2", "second", NonEmptyList.one(EventDeliveryMode.Poll)).build[IO]()
    val e3 = McpEvent[IssueFilter, IssuePayload]("e.3", "third", NonEmptyList.one(EventDeliveryMode.Poll)).build[IO]()

    val staticSet = new EventSet[IO](List(e1, e2, e3), pageSize = 2)
    for
      page1 <- staticSet.list(None)
      page2 <- staticSet.list(page1.nextCursor)
      found <- staticSet.find("e.2")
      dyn   <- EventSet.dynamic[IO](List(e1))
      seen  <- Deferred[IO, Unit]
      _     <- dyn.subscribeListChanged.use { updates =>
                 for
                   sub <- updates.take(1).evalTap(_ => seen.complete(()).void).compile.drain.start
                   _   <- dyn.register(e2)
                   _   <- seen.get
                   _   <- sub.joinWithNever
                 yield ()
               }
      all   <- dyn.allEvents
      rem   <- dyn.remove("e.1")
      rem2  <- dyn.remove("e.missing")
      after <- dyn.allEvents
    yield
      assertEquals(page1.events.map(_.name: String), List("e.1", "e.2"))
      assertEquals(page1.nextCursor.map(c => c: String), Some("e.2"))
      assertEquals(page2.events.map(_.name: String), List("e.3"))
      assertEquals(page2.nextCursor, None)
      assertEquals(found.map(_.name: String), Some("e.2"))
      assert(dyn.supportsListChanged)
      assertEquals(all.map(_.name: String), List("e.1", "e.2"))
      assert(rem)
      assert(!rem2)
      assertEquals(after.map(_.name: String), List("e.2"))

  test("a subscriber that does not read never delays catalog changes"):
    val e1 = McpEvent[IssueFilter, IssuePayload]("e.1", "first", NonEmptyList.one(EventDeliveryMode.Poll)).build[IO]()
    for
      dyn <- EventSet.dynamic[IO]()
      n <- dyn.subscribeListChanged.use { updates =>
             (1 to 500).toList.foldLeft(IO.unit)((acc, _) => acc *> dyn.register(e1)).timeout(5.seconds) *>
               updates.take(1).compile.count.timeout(5.seconds)
           }
    yield assertEquals(n, 1L)
