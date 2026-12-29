package ironmcp
package servercard

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEncoder}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.protocol.MetaObject.given

/** Constraints and wire models for MCP Server Cards (`io.modelcontextprotocol/server-card`,
  * SEP-2127, upstream `modelcontextprotocol/ext-server-card` v1 schema) and AI Catalog
  * discovery (`/.well-known/ai-catalog.json`).
  *
  * Zero reflection: every codec is derived at compile time from Scala 3 `Mirror`s or
  * written directly over Circe primitives.
  */

/** The v1 Server Card `$schema` URI pattern mandated by the upstream JSON Schema. */
type ServerCardSchemaUrlC = Match["^https://static\\.modelcontextprotocol\\.io/schemas/v1/server-card\\.schema\\.json$"]
type ServerCardSchemaUrl  = String :| ServerCardSchemaUrlC

/** Reverse-DNS server name with exactly one `/` separating namespace and server name
  * (3..200 chars, matching `schema.json#/$defs/ServerCard/properties/name`).
  */
type ServerNameC = MinLength[3] & MaxLength[200] & Match["^[a-zA-Z0-9.-]+/[a-zA-Z0-9._-]+$"]
type ServerName  = String :| ServerNameC

/** Server version string (1..255 chars, matching `Implementation.version` and `ServerCard.version`). */
type ServerVersionC = MinLength[1] & MaxLength[255]
type ServerVersion  = String :| ServerVersionC

/** Human-readable server description (1..100 chars per `ServerCard.description`). */
type ServerDescriptionC = MinLength[1] & MaxLength[100]
type ServerDescription  = String :| ServerDescriptionC

/** Optional human-readable display title (1..100 chars per `ServerCard.title`). */
type ServerTitleC = MinLength[1] & MaxLength[100]
type ServerTitle  = String :| ServerTitleC

/** Remote endpoint URL or `{variable}`-prefixed URL template (`Remote.url`). */
type RemoteUrlC = Match["^(https?://[^\\s]+|\\{[a-zA-Z_][a-zA-Z0-9_]*\\}[^\\s]*)$"]
type RemoteUrl  = String :| RemoteUrlC

/** Extension identifier following MCP `_meta` key naming rules with a mandatory prefix
  * (e.g., `"io.modelcontextprotocol/events"`), required for `Remote.extensionsInfo` keys.
  */
type ExtensionKeyC = Match[
  "^[A-Za-z](?:[A-Za-z0-9-]*[A-Za-z0-9])?(?:\\.[A-Za-z](?:[A-Za-z0-9-]*[A-Za-z0-9])?)*/[A-Za-z0-9](?:[A-Za-z0-9._-]*[A-Za-z0-9])?$"
]
type ExtensionKey = String :| ExtensionKeyC

object ExtensionKey:
  given KeyEncoder[ExtensionKey] = KeyEncoder.encodeKeyString.contramap(identity)
  given KeyDecoder[ExtensionKey] = KeyDecoder.instance(_.refineOption[ExtensionKeyC])

  def parse(raw: String): Either[String, ExtensionKey] =
    raw.refineEither[ExtensionKeyC]

/** Domain-anchored AI Catalog identifier: `urn:air:{publisher}:{namespace}:{name}`. */
type AirUrnC = Not[Empty] & Match["^urn:air:[a-zA-Z0-9.-]+:[a-zA-Z0-9._-]+:[a-zA-Z0-9._-]+$"]
type AirUrn  = String :| AirUrnC

object AirUrn:
  def parse(raw: String): Either[String, AirUrn] =
    raw.refineEither[AirUrnC]

  def from(publisher: String, namespace: String, name: String): Either[String, AirUrn] =
    s"urn:air:$publisher:$namespace:$name".refineEither[AirUrnC]

  /** Builds `urn:air:{publisher}:mcp:{name}` as recommended in the MCP discovery specification. */
  def mcp(publisher: String, name: String): Either[String, AirUrn] =
    from(publisher, "mcp", name)

  /** Converts a reverse-DNS [[ServerName]] (e.g., `com.example/weather`) into its
    * domain-anchored AI Catalog URN (`urn:air:example.com:mcp:weather`).
    */
  def fromServerName(name: ServerName): Either[String, AirUrn] =
    val raw   = name: String
    val slash = raw.indexOf('/')
    if slash <= 0 || slash >= raw.length - 1 then Left(s"invalid server name: $raw")
    else
      val namespace = raw.substring(0, slash)
      val server    = raw.substring(slash + 1)
      val publisher = namespace.split("\\.").reverse.mkString(".")
      mcp(publisher, server)

/** Normative constants for MCP Server Cards and AI Catalog discovery. */
object ServerCardExtension:
  val ExtensionId: ExtensionKey            = "io.modelcontextprotocol/server-card"
  val EventsExtensionId: ExtensionKey      = "io.modelcontextprotocol/events"
  val SchemaUrl: ServerCardSchemaUrl       = "https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json"
  val MediaType: MimeType                  = "application/mcp-server-card+json"
  val AiCatalogMediaType: MimeType         = "application/ai-catalog+json"
  val WellKnownAiCatalogPath: EndpointPath = "/.well-known/ai-catalog.json"
  val DefaultCardPath: EndpointPath        = "/mcp/server-card"
  val DefaultCardSuffix: String            = "/server-card"
  val DefaultCacheControl: String          = "public, max-age=3600"
  val DefaultMaxBodyBytes: Int             = 256 * 1024
  val DefaultAiCatalogSpecVersion: NonEmptyString = "1.0"

  private[servercard] def protocolVersionString(v: ProtocolVersion): NonEmptyString =
    // ProtocolVersion is `YYYY-MM-DD` (10 chars), so it is strictly non-empty.
    (v: String).assume[Not[Empty]]

/** Transport type for a [[Remote]] MCP server endpoint. */
enum RemoteType(val wireName: String):
  case StreamableHttp extends RemoteType("streamable-http")
  case Sse            extends RemoteType("sse")

object RemoteType:
  given Encoder[RemoteType] = t => Json.fromString(t.wireName)
  given Decoder[RemoteType] = Decoder[String].emap {
    case "streamable-http" => Right(RemoteType.StreamableHttp)
    case "sse"             => Right(RemoteType.Sse)
    case other             => Left(s"unknown remote transport type: $other")
  }

/** Format hint for an [[Input]] or [[KeyValueInput]] value. */
enum InputFormat:
  case string, number, boolean, filepath

object InputFormat:
  given Encoder[InputFormat] = fmt => Json.fromString(fmt.toString)
  given Decoder[InputFormat] = Decoder[String].emap { raw =>
    values.find(_.toString == raw).toRight(s"unknown input format: $raw")
  }

/** A user-supplied or pre-set input value, used for [[Remote]] URL variables and header values. */
final case class Input(
    description: Option[String] = None,
    isRequired: Option[Boolean] = None,
    isSecret: Option[Boolean] = None,
    format: Option[InputFormat] = None,
    default: Option[String] = None,
    placeholder: Option[String] = None,
    value: Option[String] = None,
    choices: Option[List[String]] = None
) derives WireCodec

/** A named [[Input]] — used for HTTP headers — whose `value` may reference `{curly_braces}`
  * variables for substitution.
  */
final case class KeyValueInput(
    name: NonEmptyString,
    description: Option[String] = None,
    isRequired: Option[Boolean] = None,
    isSecret: Option[Boolean] = None,
    format: Option[InputFormat] = None,
    default: Option[String] = None,
    placeholder: Option[String] = None,
    value: Option[String] = None,
    choices: Option[List[String]] = None,
    variables: Option[Map[String, Input]] = None
) derives WireCodec

/** Source code repository metadata for transparency and security inspection. */
final case class Repository(
    url: Uri,
    source: NonEmptyString,
    subfolder: Option[String] = None,
    id: Option[String] = None
) derives WireCodec

/** RFC 7517 JWK Set (`{"keys": [...]}`) carried inside extension info such as
  * `extensionsInfo["io.modelcontextprotocol/events"].webhooks.signingKeys`.
  */
final case class JwkSet(keys: List[JsonObject]) derives WireCodec

/** Webhook verification and egress metadata inside `extensionsInfo["io.modelcontextprotocol/events"].webhooks`. */
final case class EventsWebhookInfo(
    signingKeys: Option[JwkSet] = None,
    egressIpRanges: Option[List[NonEmptyString]] = None
) derives WireCodec

object EventsWebhookInfo:
  /** Builds [[EventsWebhookInfo]] directly from JWK objects (e.g., `Ed25519WebhookSigner.toJwk` / `.jwk`)
    * and optional CIDR egress IP ranges.
    */
  def of(
      signingKeys: List[JsonObject] = Nil,
      egressIpRanges: List[NonEmptyString] = Nil
  ): EventsWebhookInfo =
    EventsWebhookInfo(
      signingKeys = Option.when(signingKeys.nonEmpty)(JwkSet(signingKeys)),
      egressIpRanges = Option.when(egressIpRanges.nonEmpty)(egressIpRanges)
    )

/** Typed representation of `Remote.extensionsInfo["io.modelcontextprotocol/events"]`
  * per upstream `ext-server-card` PR #55 (`examples/ServerCard/valid/remote-extensions-info.json`).
  */
final case class EventsExtensionInfo(
    webhooks: Option[EventsWebhookInfo] = None
) derives WireCodec

object EventsExtensionInfo:
  val ExtensionId: ExtensionKey = ServerCardExtension.EventsExtensionId

  /** Convenience constructor for publishing webhook verification keys (`Ed25519WebhookSigner.toJwk`)
    * and/or egress IP ranges under `extensionsInfo["io.modelcontextprotocol/events"]`.
    */
  def webhooks(
      signingKeys: List[JsonObject] = Nil,
      egressIpRanges: List[NonEmptyString] = Nil
  ): EventsExtensionInfo =
    EventsExtensionInfo(webhooks = Some(EventsWebhookInfo.of(signingKeys, egressIpRanges)))

  extension (info: EventsExtensionInfo)
    /** Encodes this info as a `(ExtensionKey, JsonObject)` pair for [[Remote.extensionsInfo]]. */
    def toExtensionEntry: (ExtensionKey, JsonObject) =
      ExtensionId -> summon[Encoder.AsObject[EventsExtensionInfo]].encodeObject(info)

  /** Reads `io.modelcontextprotocol/events` from a [[Remote]]'s `extensionsInfo`, if present. */
  def fromRemote(remote: Remote): Either[DecodingFailure, Option[EventsExtensionInfo]] =
    remote.extensionsInfo.flatMap(_.get(ExtensionId)) match
      case None      => Right(None)
      case Some(obj) => Json.fromJsonObject(obj).as[EventsExtensionInfo].map(Some(_))

/** Metadata for connecting to a remote (HTTP-based) MCP server endpoint. */
final case class Remote(
    `type`: RemoteType,
    url: RemoteUrl,
    headers: Option[List[KeyValueInput]] = None,
    variables: Option[Map[String, Input]] = None,
    supportedProtocolVersions: Option[List[NonEmptyString]] = None,
    extensionsInfo: Option[Map[ExtensionKey, JsonObject]] = None
) derives WireCodec:

  /** Attaches or replaces an entry in `extensionsInfo`. */
  def withExtensionInfo(key: ExtensionKey, info: JsonObject): Remote =
    copy(extensionsInfo = Some(extensionsInfo.getOrElse(Map.empty).updated(key, info)))

  /** Attaches typed `io.modelcontextprotocol/events` webhook metadata to `extensionsInfo`. */
  def withEventsInfo(info: EventsExtensionInfo): Remote =
    val (k, v) = info.toExtensionEntry
    withExtensionInfo(k, v)

  /** Decodes `io.modelcontextprotocol/events` from `extensionsInfo`, if present. */
  def eventsInfo: Either[DecodingFailure, Option[EventsExtensionInfo]] =
    EventsExtensionInfo.fromRemote(this)

  /** Substitutes `{variable}` placeholders in `url` using `values` (falling back to
    * `variables(name).default`). Fails with `Left` if any placeholder remains unresolved,
    * if a variable value contains authority-breaking characters (`@`, `/`, `\`, `?`, `#`,
    * whitespace, or control characters), or if the resolved string is not a valid `http(s)`
    * URI without userinfo.
    */
  def resolveUrl(values: Map[String, String] = Map.empty): Either[String, String] =
    val raw      = url: String
    val out      = new StringBuilder(raw.length)
    var i        = 0
    var errorOpt = Option.empty[String]

    while i < raw.length && errorOpt.isEmpty do
      if raw.charAt(i) == '{' then
        val close = raw.indexOf('}', i + 1)
        if close < 0 then errorOpt = Some(s"unclosed template placeholder in remote URL: $raw")
        else
          val varName = raw.substring(i + 1, close)
          val resolved = values
            .get(varName)
            .orElse(variables.flatMap(_.get(varName)).flatMap(_.default))
          resolved match
            case Some(v) =>
              Remote.validateVariableValue(varName, v, isLeading = i == 0) match
                case Left(err) => errorOpt = Some(err)
                case Right(clean) =>
                  val _ = out.append(clean)
                  i = close + 1
            case None =>
              errorOpt = Some(s"missing required remote URL variable '$varName'")
      else
        val _ = out.append(raw.charAt(i))
        i += 1

    errorOpt.toLeft(out.toString).flatMap(Remote.validateResolvedUrl)

object Remote:
  private def isControlOrSpace(c: Char): Boolean = c <= 0x20 || c == 0x7f

  private def validateVariableValue(name: String, value: String, isLeading: Boolean): Either[String, String] =
    if value.exists(isControlOrSpace) then
      Left(s"remote URL variable '$name' contains whitespace or control characters")
    else if value.exists(c => c == '@' || c == '?' || c == '#' || c == '\\') then
      Left(s"remote URL variable '$name' contains forbidden URI delimiter")
    else if !isLeading && value.contains('/') then
      Left(s"remote URL variable '$name' contains forbidden '/' character")
    else if isLeading && !(value.startsWith("https://") || value.startsWith("http://")) then
      Left(s"leading remote URL variable '$name' must start with http:// or https://")
    else Right(value)

  private def validateResolvedUrl(resolved: String): Either[String, String] =
    org.http4s.Uri.fromString(resolved) match
      case Left(err) => Left(s"resolved remote URL is not a valid URI: ${err.message}")
      case Right(uri) =>
        val validScheme = uri.scheme.exists(s => s == org.http4s.Uri.Scheme.https || s == org.http4s.Uri.Scheme.http)
        uri.authority match
          case Some(auth) if validScheme && auth.userInfo.isEmpty && auth.host.value.nonEmpty =>
            Right(resolved)
          case Some(auth) if auth.userInfo.isDefined =>
            Left("resolved remote URL must not contain userinfo")
          case _ =>
            Left("resolved remote URL must be an http(s) URI with a non-empty host")
  /** Convenience constructor for a Streamable HTTP remote endpoint. */
  def streamableHttp(
      url: RemoteUrl,
      supportedProtocolVersions: List[NonEmptyString] = List(ServerCardExtension.protocolVersionString(LatestProtocolVersion)),
      headers: Option[List[KeyValueInput]] = None,
      variables: Option[Map[String, Input]] = None,
      extensionsInfo: Option[Map[ExtensionKey, JsonObject]] = None
  ): Remote =
    Remote(
      `type` = RemoteType.StreamableHttp,
      url = url,
      headers = headers,
      variables = variables,
      supportedProtocolVersions = Option.when(supportedProtocolVersions.nonEmpty)(supportedProtocolVersions),
      extensionsInfo = extensionsInfo
    )

/** Static pre-connection metadata document describing a remote MCP server (SEP-2127).
  *
  * Server Cards describe identity, transport endpoints, supported protocol versions,
  * and optional server-level extension info (`remotes[].extensionsInfo`). They
  * intentionally omit capabilities and primitive listings (tools, resources, prompts),
  * which remain authoritative at runtime via `server/discover` and list operations.
  */
final case class ServerCard(
    name: ServerName,
    version: ServerVersion,
    description: ServerDescription,
    schema: ServerCardSchemaUrl = ServerCardExtension.SchemaUrl,
    title: Option[ServerTitle] = None,
    websiteUrl: Option[Uri] = None,
    repository: Option[Repository] = None,
    icons: Option[List[Icon]] = None,
    remotes: Option[List[Remote]] = None,
    _meta: Option[MetaObject] = None
):
  /** Adds a remote endpoint to this card. */
  def withRemote(remote: Remote): ServerCard =
    copy(remotes = Some(remotes.getOrElse(Nil) :+ remote))

object ServerCard:
  private val wireConfig: Configuration =
    Configuration.default.withDefaults.withTransformMemberNames {
      case "schema" => "$schema"
      case other    => other
    }

  private val fieldLabels: Array[String] =
    Array("name", "version", "description", "$schema", "title", "websiteUrl", "repository", "icons", "remotes", "_meta")

  given Codec.AsObject[ServerCard] =
    given Configuration = wireConfig
    val baseEnc         = WireCodec.omitNone(ConfiguredEncoder.derived[ServerCard], fieldLabels)
    val baseDec         = ConfiguredDecoder.derived[ServerCard]

    val enc = Encoder.AsObject.instance[ServerCard] { card =>
      val obj = baseEnc.encodeObject(card)
      JsonObject.fromIterable(("$schema" -> Json.fromString(card.schema)) +: obj.remove("$schema").toVector)
    }

    // `$schema` is required by the upstream JSON Schema even though Scala callers get a default.
    val dec = Decoder.instance[ServerCard] { cursor =>
      for
        _    <- cursor.downField("$schema").as[ServerCardSchemaUrl]
        card <- baseDec(cursor)
      yield card
    }

    WireCodec.from(dec, enc)

/** An entry in an AI Catalog (`/.well-known/ai-catalog.json`).
  *
  * For MCP Server Card entries (`type == "application/mcp-server-card+json"`), exactly one of
  * `url` (hosted card) or `data` (inline card) MUST be present.
  */
final case class AiCatalogEntry(
    identifier: NonEmptyString,
    `type`: MimeType,
    url: Option[Uri] = None,
    data: Option[Json] = None
):
  def isServerCard: Boolean = (`type`: String) == (ServerCardExtension.MediaType: String)

  /** Decodes `data` as an inline [[ServerCard]], if present. */
  def inlineServerCard: Either[DecodingFailure, Option[ServerCard]] =
    data match
      case None       => Right(None)
      case Some(json) => json.as[ServerCard].map(Some(_))

object AiCatalogEntry:
  private val baseCodec: WireCodec[AiCatalogEntry] = WireCodec.derived[AiCatalogEntry]

  given Codec.AsObject[AiCatalogEntry] =
    val dec = Decoder.instance[AiCatalogEntry] { cursor =>
      baseCodec(cursor).flatMap { entry =>
        if entry.isServerCard && (entry.url.isDefined == entry.data.isDefined) then
          Left(
            DecodingFailure(
              "MCP Server Card AI Catalog entry must specify exactly one of 'url' or 'data'",
              cursor.history
            )
          )
        else Right(entry)
      }
    }
    WireCodec.from(dec, baseCodec)

  /** Builds a catalog entry referencing a hosted Server Card URL. */
  def serverCardUrl(identifier: NonEmptyString, url: Uri): AiCatalogEntry =
    AiCatalogEntry(identifier = identifier, `type` = ServerCardExtension.MediaType, url = Some(url))

  /** Builds a catalog entry embedding a [[ServerCard]] inline. */
  def serverCardInline(identifier: NonEmptyString, card: ServerCard): AiCatalogEntry =
    AiCatalogEntry(identifier = identifier, `type` = ServerCardExtension.MediaType, data = Some(card.asJson))

/** AI Catalog document published at `/.well-known/ai-catalog.json` (`application/ai-catalog+json`). */
final case class AiCatalog(
    specVersion: NonEmptyString = ServerCardExtension.DefaultAiCatalogSpecVersion,
    entries: List[AiCatalogEntry]
) derives WireCodec:
  /** Filters entries down to MCP Server Cards (`application/mcp-server-card+json`). */
  def serverCardEntries: List[AiCatalogEntry] =
    entries.filter(_.isServerCard)
