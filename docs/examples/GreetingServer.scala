//> using scala "3.10.1"
//> using nativeVersion "0.5.12"
//> using dep "io.github.danbills:iron-mcp-core_native0.5_3:0.13.0"

import cats.effect.{IO, IOApp}
import io.circe.{Decoder, Encoder}
import io.github.iltotore.iron.*
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.Implementation
import ironmcp.schema.JsonSchemaOf
import ironmcp.server.{McpServer, McpTool, ToolSet}
import ironmcp.transport.Stdio

type Name = String :| (Not[Empty] DescribedAs "Who to greet")
type Times = Int :| Interval.Closed[1, 10]

case class Greet(name: Name, times: Times) derives Decoder, JsonSchemaOf
case class Greeting(message: String) derives Encoder.AsObject, JsonSchemaOf

object GreetingServer extends IOApp.Simple:
  val greet = McpTool[Greet]("greet", "Greet someone one to ten times.") { args =>
    IO.pure(Greeting(List.fill(args.times)(s"Hello, ${args.name}!").mkString(" ")))
  }

  val run: IO[Unit] = Stdio.serve(
    McpServer[IO](Implementation("greeting", "1.0.0"), tools = Some(ToolSet.of(greet)))
  )
