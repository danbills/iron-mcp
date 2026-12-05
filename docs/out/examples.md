# A telescope, a weather station, and a Free program

An MCP tool can take you from a date to a nebula, or from two coordinates to a forecast. The lovely bit is that the same program can tell a test exactly which operations it needs, with no network at all.

![PlantUML diagram showing a Free tool program interpreted either by live HTTP or by an offline fixture](../images/free-interpreters.svg)

## NASA's Astronomy Picture of the Day

Start the [NASA example](https://github.com/danbills/iron-mcp/tree/main/modules/nasa) with `NASA_API_KEY` in its environment and `sbt "nasa/run"`. Connect a compatible MCP host and ask it to use `get_apod` with:

```json
{"date":"2024-04-08"}
```

Try asking for the object's story and the media URL. With no date, the tool asks for today's entry. The result includes the date, media type, explanation, and credit when NASA supplies one. The date refinement requires the `YYYY-MM-DD` shape. NASA remains responsible for deciding which dates have entries.

`GetApod` is the typed input. `ApodOp.PictureOf` describes the operation. `ApodTools.apod` maps the result into `ApodResult`. `ApodHttp4s` is where the HTTP request happens.

## A forecast for the next observing session

Run the [weather example](https://github.com/danbills/iron-mcp/tree/main/modules/weather) with `sbt "weather/run"`. The National Weather Service example needs no API key and covers locations served by NWS. Try Boston:

```json
{"latitude":42.3601,"longitude":-71.0589}
```

Call `get_forecast` to see the next forecast periods, `get_conditions` for a nearby observing station, or `get_alerts` for active alerts. The forecast program first resolves the coordinate pair to a forecast endpoint. Conditions finds a station and combines its latest observation with recent history for a pressure trend when available. Those dependent steps fit naturally in a Scala `for` comprehension.

## What Cats Free buys you

The operation algebra is a Scala 3 enum indexed by its result type. A smart constructor lifts an operation into `Free[G, A]`, where `G` can also contain operations from another algebra via Cats' `InjectK`. The `for` comprehension builds a program. `foldMap` runs it using a natural transformation `G ~> F`.

Here is a tiny APOD-shaped program you can execute entirely offline. The real APOD tool follows this pattern and returns a richer model.

```scala
import cats.~>
import cats.free.Free

enum SkyOp[A]:
  case TitleOn(date: String) extends SkyOp[String]

val testSky = new (SkyOp ~> cats.Id):
  def apply[A](op: SkyOp[A]): A = op match
    case SkyOp.TitleOn(_) => "A total solar eclipse"
// testSky: FunctionK[[A >: Nothing <: Any] =>> SkyOp[A], Id] = repl.MdocSession$MdocApp$$anon$1@467fce24

val title = Free.liftF(SkyOp.TitleOn("2024-04-08"))
// title: Free[SkyOp, String] = Suspend(TitleOn("2024-04-08"))
val caption = title.map(value => s"Tonight's sky story: $value")
// caption: Free[SkyOp, String] = FlatMapped(
//   c = Suspend(TitleOn("2024-04-08")),
//   f = cats.free.Free$$Lambda/0x000000002d89e300@22bf2a0d
// )
val offlineResult = caption.foldMap(testSky)
// offlineResult: String = "Tonight's sky story: A total solar eclipse"
```

The interpreter controls how operations run. The weather and NASA examples supply HTTP interpreters for real calls and substitute canned answers for tests. Core tool handlers are effect-polymorphic and can also use Cats Effect directly when a Free program adds no value.

## More to play with

- Give a server a reusable operating manual with [Skills over MCP](mcp-skills.md). The Skills guide shows a second Free example, this time composing typed manifest lookups.
- Pair a tool with an interactive UI using [MCP Apps](mcp-apps.md). Scala.js can share the wire model with the server.
- Turn long-running work into a durable [Task](tasks-extension.md). Tasks can checkpoint work and ask the caller for input along the way.
