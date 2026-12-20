package com.danbills.ironmcp.web

/** Content, explanations, schemas, and interactive data for the Iron MCP Workshop. */
object Content:

  final case class SuperTool(
      id: String,
      emoji: String,
      name: String,
      description: String,
      scalaType: String,
      jsonSchema: String,
      sampleInput: String,
      sampleOutput: String
  )

  final case class ConstraintComparison(
      ironType: String,
      meaning: String,
      generatedSchema: String,
      emoji: String
  )

  final case class ProtocolDiff(
      feature: String,
      legacy2025: String,
      modern2026: String,
      whyItWins: String
  )

  final case class Quest(
      id: String,
      emoji: String,
      title: String,
      description: String
  )

  val superTools: List[SuperTool] = List(
    SuperTool(
      "greet",
      "👋",
      "greet",
      "Greet a demigod or mortal, between 1 and 10 times.",
      "case class Greet(\n  name: String :| (Not[Empty] DescribedAs \"Who to greet\"),\n  times: Int :| (Interval.Closed[1, 10] DescribedAs \"How many times\")\n) derives Decoder, JsonSchemaOf",
      "{\n  \"type\": \"object\",\n  \"properties\": {\n    \"name\": {\"type\": \"string\", \"minLength\": 1, \"description\": \"Who to greet\"},\n    \"times\": {\"type\": \"integer\", \"minimum\": 1, \"maximum\": 10, \"description\": \"How many times\"}\n  },\n  \"required\": [\"name\", \"times\"]\n}",
      "{\"name\": \"Percy\", \"times\": 3}",
      "Hello, Percy! Hello, Percy! Hello, Percy!"
    ),
    SuperTool(
      "spell",
      "⚡",
      "cast_spell",
      "Channel celestial powers with bounded mana.",
      "case class CastSpell(\n  element: String :| Match[\"^(lightning|water|fire)$\"],\n  mana: Int :| Interval.Closed[10, 100]\n) derives Decoder, JsonSchemaOf",
      "{\n  \"type\": \"object\",\n  \"properties\": {\n    \"element\": {\"type\": \"string\", \"pattern\": \"^(lightning|water|fire)$\"},\n    \"mana\": {\"type\": \"integer\", \"minimum\": 10, \"maximum\": 100}\n  },\n  \"required\": [\"element\", \"mana\"]\n}",
      "{\"element\": \"lightning\", \"mana\": 75}",
      "⚡ ZZZZAP! You summon a 75-mana Zeus thunderbolt from the sky!"
    ),
    SuperTool(
      "mob",
      "🐉",
      "summon_creature",
      "Spawn a mythological creature at Camp Half-Blood.",
      "case class SummonCreature(\n  species: String :| Not[Empty],\n  count: Int :| Interval.Closed[1, 5]\n) derives Decoder, JsonSchemaOf",
      "{\n  \"type\": \"object\",\n  \"properties\": {\n    \"species\": {\"type\": \"string\", \"minLength\": 1},\n    \"count\": {\"type\": \"integer\", \"minimum\": 1, \"maximum\": 5}\n  },\n  \"required\": [\"species\", \"count\"]\n}",
      "{\"species\": \"Pegasus\", \"count\": 2}",
      "🐴 Whinny! 2 winged pegasi touch down gracefully in the arena!"
    )
  )

  val constraintComparisons: List[ConstraintComparison] = List(
    ConstraintComparison(
      "Not[Empty]",
      "String must have at least one character",
      "\"minLength\": 1",
      "✍️"
    ),
    ConstraintComparison(
      "Interval.Closed[1, 10]",
      "Integer must be between 1 and 10 inclusive",
      "\"minimum\": 1, \"maximum\": 10",
      "📏"
    ),
    ConstraintComparison(
      "Greater[0]",
      "Must be strictly positive",
      "\"exclusiveMinimum\": 0",
      "📈"
    ),
    ConstraintComparison(
      "Match[\"^[A-Z]{3}$\"]",
      "Exact 3 uppercase letters (like cabin tags)",
      "\"pattern\": \"^[A-Z]{3}$\"",
      "🏷️"
    ),
    ConstraintComparison(
      "MinLength[2] & MaxLength[12]",
      "Name length between 2 and 12 characters",
      "\"minLength\": 2, \"maxLength\": 12",
      "🔒"
    ),
    ConstraintComparison(
      "Option[A]",
      "Optional parameter",
      "Omitted from \"required\" array",
      "❓"
    )
  )

  val protocolDiffs: List[ProtocolDiff] = List(
    ProtocolDiff(
      "Lifecycle",
      "initialize handshake, then notifications/initialized",
      "server/discover (stateless & cacheable!)",
      "Instant connection! No awkward multi-step handshake dance."
    ),
    ProtocolDiff(
      "Version Negotiation",
      "Checked once in handshake",
      "Required _meta envelope on EVERY request",
      "Stateless by construction: any worker node can answer any call."
    ),
    ProtocolDiff(
      "Streaming",
      "Clunky SSE sessions",
      "subscriptions/listen with a clean subscription id",
      "Lightweight, predictable, no socket leaking."
    ),
    ProtocolDiff(
      "Rich Errors",
      "Generic JSON-RPC 5 errors",
      "Specific codes: -32020 (header mismatch), -32021 (missing capability), -32022 (bad version)",
      "Pinpoint accuracy when debugging client mistakes!"
    )
  )

  val quests: List[Quest] = List(
    Quest("m-what", "🦾", "Master the MCP Concept", "Understand why AI brains need the Model Context Protocol to manipulate the real world."),
    Quest("m-iron", "🛡️", "Forge an Iron Constraint", "Explore how Scala 3 compile-time macros turn Iron types directly into JSON Schema."),
    Quest("m-native", "⚡", "Inspect Scala Native Speed", "See why zero reflection and native machine code leaves bulky Java runtimes in the dust."),
    Quest("m-spec", "🛰️", "Study Protocol 2026-07-28", "Learn why stateless 'server/discover' and '_meta' envelopes are the future of AI tools."),
    Quest("m-tool", "🛠️", "Test the Live Tool Forge", "Execute simulated MCP tools in the interactive browser forge!")
  )
