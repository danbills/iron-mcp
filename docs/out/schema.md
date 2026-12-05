# Let Scala 3 derive the contract

The exciting part of `JsonSchemaOf` is what it saves you from keeping in sync. A bounded number, a non-empty name, or an optional field belongs in your Scala model. The model gives Circe a decoding target and gives iron-mcp a schema to advertise.

![PlantUML component diagram showing Scala 3 mirrors and Iron constraints feeding JSON Schema, alongside Circe validation](../images/schema-pipeline.svg)

## See the compiler's work

```scala
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import ironmcp.schema.JsonSchemaOf

type Aperture = Int :| (Interval.Closed[1, 12] DescribedAs "Aperture setting")
type Target = String :| (Not[Empty] DescribedAs "Object to observe")

final case class Observe(target: Target, aperture: Aperture, note: Option[String])
    derives JsonSchemaOf

val schema = summon[JsonSchemaOf[Observe]].schema
```

The generated JSON Schema:

```json
{
  "type" : "object",
  "properties" : {
    "target" : {
      "description" : "Object to observe",
      "minLength" : 1,
      "type" : "string"
    },
    "aperture" : {
      "description" : "Aperture setting",
      "minimum" : 1,
      "maximum" : 12,
      "type" : "integer"
    },
    "note" : {
      "type" : "string"
    }
  },
  "required" : [
    "target",
    "aperture"
  ]
}
```

The schema describes an object. `target` has `minLength: 1`, `aperture` has inclusive bounds 1 and 12, and `note` stays out of the `required` array. The descriptions travel with the refined types wherever you reuse them. Try changing the upper bound and rerunning `sbt docs/run`.

## Where the information comes from

- **Scala 3 mirrors** expose product field names and types, or sum cases. Inline derivation summons a schema for each field and assembles the object shape.
- **Iron refinements** carry constraints in the type. A quoted macro inspects the constraint's type at compilation and extracts the literals behind schema keywords such as `minimum`, `maxLength`, and `pattern`.
- **Circe** independently decodes the incoming JSON into the same Scala type. An Iron decoder checks values at the boundary. The tool body receives an already refined value.
- **MCP** advertises the generated input schema through `tools/list`. Typed outputs can derive a schema too, and the tool returns their JSON in `structuredContent`.

Derivation runs at compile time without runtime reflection. The generated Scala code builds the JSON representation, which can travel over stdio or HTTP.

## Choose the shape your codec writes

A Scala enum with cases containing fields can use the default tagged Circe codec and `JsonSchemaOf`. For a configured discriminator or field naming policy, use the matching `ConfiguredJsonSchemaOf` derivation. For a string enum, use `ConfiguredEnumJsonSchemaOf` with the matching enum codec. Schema and codec must agree about the wire representation.

A JSON Schema can describe a tool call but still has the expressive limits of its vocabulary. For custom domain checks, keep validation in the decoder or handler as appropriate. For an object shape suitable for OpenAI strict structured outputs, `JsonSchemaOf.strict` applies the library's strict-schema transformation.

[Read the inline derivation](https://github.com/danbills/iron-mcp/blob/main/modules/protocol/src/main/scala/ironmcp/schema/JsonSchemaOf.scala) · [Read the quoted constraint macro](https://github.com/danbills/iron-mcp/blob/main/modules/protocol/src/main/scala/ironmcp/schema/ConstraintSchemaMacros.scala)
