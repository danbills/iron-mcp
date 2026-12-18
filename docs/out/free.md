# Tool programs with Cats Free

Describe the domain operations your tool needs, then choose where and how to run them. The [NASA and weather examples](examples.md) use the same typed program with HTTP in production and canned responses in tests.

![PlantUML diagram showing a Free tool program interpreted either by live HTTP or by an offline fixture](../images/free-interpreters.svg)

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
// testSky: FunctionK[[A >: Nothing <: Any] =>> SkyOp[A], Id] = repl.MdocSession$MdocApp$$anon$1@24f890d8

val title = Free.liftF(SkyOp.TitleOn("2024-04-08"))
// title: Free[SkyOp, String] = Suspend(TitleOn("2024-04-08"))
val caption = title.map(value => s"Tonight's sky story: $value")
// caption: Free[SkyOp, String] = FlatMapped(
//   c = Suspend(TitleOn("2024-04-08")),
//   f = cats.free.Free$$Lambda/0x000000006cdd39d0@69b7d41f
// )
val offlineResult = caption.foldMap(testSky)
// offlineResult: String = "Tonight's sky story: A total solar eclipse"
```

The interpreter controls how operations run. The weather and NASA examples supply HTTP interpreters for real calls and substitute canned answers for tests. Core tool handlers are effect-polymorphic and can also use Cats Effect directly when a Free program adds no value.

## Read the example implementations

`GetApod` is the typed input. `ApodOp.PictureOf` describes the operation. `ApodTools.apod` maps the result into `ApodResult`. `ApodHttp4s` is where the HTTP request happens.

In the weather example, `NwsOp` describes the individual NWS requests. The forecast program first resolves the coordinates and then uses that result to fetch the forecast. Cats Free sequences those dependent operations in an ordinary Scala `for` comprehension.

## Compose skill lookups

`SkillOp` operations can also be lifted into a larger Free program and
interpreted using the same catalog.

```scala
import cats.InjectK
import cats.effect.IO
import cats.free.Free
import ironmcp.protocol.Uri
import ironmcp.skills.*

def lookup[G[_]](uri: Uri)(using InjectK[SkillOp, G]): Free[G, Option[Skill]] =
  Free.liftInject[G](SkillOp.Get(uri))

def run(catalog: SkillCatalog, uri: Uri): IO[Option[Skill]] =
  lookup[SkillOp](uri).foldMap(catalog.interpreter[IO])
```
