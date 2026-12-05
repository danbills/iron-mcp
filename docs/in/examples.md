# A telescope and a weather station

An MCP tool can take you from a date to a nebula, or from two coordinates to a forecast.

## NASA's Astronomy Picture of the Day

Start the [NASA example](https://github.com/danbills/iron-mcp/tree/main/modules/nasa) with `NASA_API_KEY` in its environment and `sbt "nasa/run"`. Connect a compatible MCP host and ask it to use `get_apod` with:

```json
{"date":"2024-04-08"}
```

Try asking for the object's story and the media URL. With no date, the tool asks for today's entry. The result includes the date, media type, explanation, and credit when NASA supplies one. The date refinement requires the `YYYY-MM-DD` shape. NASA remains responsible for deciding which dates have entries.

## A forecast for the next observing session

Run the [weather example](https://github.com/danbills/iron-mcp/tree/main/modules/weather) with `sbt "weather/run"`. The National Weather Service example needs no API key and covers locations served by NWS. Try Boston:

```json
{"latitude":42.3601,"longitude":-71.0589}
```

Call `get_forecast` to see the next forecast periods, `get_conditions` for a nearby observing station, or `get_alerts` for active alerts. The forecast program first resolves the coordinate pair to a forecast endpoint. Conditions finds a station and combines its latest observation with recent history for a pressure trend when available.

## More to play with

- Give a server a reusable operating manual with [Skills over MCP](mcp-skills.md).
- Pair a tool with an interactive UI using [MCP Apps](mcp-apps.md). Scala.js can share the wire model with the server.
- Turn long-running work into a durable [Task](tasks-extension.md). Tasks can checkpoint work and ask the caller for input along the way.

[Read the developer guide to tool programs and offline interpreters](free.md).
