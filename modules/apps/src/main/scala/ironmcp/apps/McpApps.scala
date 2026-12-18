package ironmcp
package apps

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEncoder}
import io.circe.syntax.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import io.github.iltotore.iron.circe.given
import io.github.iltotore.iron.constraint.all.*
import ironmcp.protocol.*
import ironmcp.server.McpTool
import scala.deriving.Mirror

/** MCP Apps (`io.modelcontextprotocol/ui`, Handbook §7.4): a tool names an
  * HTML View, served as a `ui://` resource, that an Apps-capable host renders
  * next to the conversation. The View gets the tool's `structuredContent`, and
  * can call the server's tools through the host.
  *
  * A host that does not support Apps ignores all of this and sees ordinary
  * tools and resources, so nothing here changes what a plain client gets.
  */
object McpApps:

  /** The extension's identifier, under `capabilities.extensions`. */
  val ExtensionId: String = "io.modelcontextprotocol/ui"

  /** The media type of a View resource. */
  val MimeType: ironmcp.protocol.MimeType = "text/html;profile=mcp-app"

  /** `_meta.ui` on tools and resources. */
  val UiKey: MetaKey = "ui"

  /** The flat key older hosts read the View's URI from; ext-apps writes both. */
  val LegacyResourceUriKey: MetaKey = "ui/resourceUri"

  /** Whether the request's client declared it can render Views. */
  def clientSupports(capabilities: ClientCapabilities): Boolean =
    capabilities.extensions
      .flatMap(_.get(ExtensionId))
      .flatMap(_("mimeTypes"))
      .flatMap(_.asArray)
      .exists(_.exists(_.asString.exists(isMcpAppMimeType)))

  private def isMcpAppMimeType(raw: String): Boolean =
    raw.split(";").toList match
      case media :: params if media.trim.equalsIgnoreCase("text/html") =>
        params.exists { param =>
          val eq = param.indexOf('=')
          if eq <= 0 then false
          else
            val name   = param.substring(0, eq).trim
            val rawVal = param.substring(eq + 1).trim
            val value =
              if rawVal.length >= 2 && rawVal.startsWith("\"") && rawVal.endsWith("\"") then
                rawVal.substring(1, rawVal.length - 1)
              else rawVal
            name.equalsIgnoreCase("profile") && value.equalsIgnoreCase("mcp-app")
        }
      case _ => false

  private[apps] def mergeUiMeta(existing: MetaObject, patch: Json): Json =
    (existing.get(UiKey).flatMap(_.asObject), patch.asObject) match
      case (Some(base), Some(over)) => Json.fromJsonObject(JsonObject.fromIterable(base.toIterable ++ over.toIterable))
      case _                        => patch

  /** For `McpServer(extensions = Some(Map(McpApps.serverExtension)))`, to
    * announce Apps support in `server/discover`. Hosts do not require it: they
    * look for `_meta.ui` on the tools.
    */
  val serverExtension: (String, JsonObject) = ExtensionId -> JsonObject.empty

/** `ui://...`: the scheme the extension reserves for Views. */
type UiUriC = Match["^ui://.+$"] DescribedAs "A View resource URI, starting with ui://"
type UiUri  = String :| UiUriC

/** Who may call a tool. `App` alone keeps it from the model: the host lets
  * only the View call it.
  *
  * That is a convention hosts follow, not access control. The server still
  * lists the tool and runs it for any client that calls it, so a tool that
  * does something consequential needs its own authorization check, whatever
  * its visibility.
  */
enum Visibility:
  case Model, App

object Visibility:
  given Encoder[Visibility] = v => Json.fromString(v.toString.toLowerCase)
  given Decoder[Visibility] = Decoder[String].emap {
    case "model" => Right(Visibility.Model)
    case "app"   => Right(Visibility.App)
    case other   => Left(s"not a visibility: $other")
  }

/** Display modes a View supports or prefers (`"inline"`, `"fullscreen"`, `"pip"`). */
enum DisplayMode:
  case `inline`, fullscreen, pip

object DisplayMode:
  given Encoder[DisplayMode] = m => Json.fromString(m.toString)
  given Decoder[DisplayMode] = Decoder[String].emap {
    case "inline"     => Right(DisplayMode.`inline`)
    case "fullscreen" => Right(DisplayMode.fullscreen)
    case "pip"        => Right(DisplayMode.pip)
    case other        => Left(s"not a display mode: $other")
  }

/** One way for the user to open a tool's View from the host's own UI
  * (`_meta.ui.entrypoints`, ext-apps v2.2.0).
  *
  * Encodes as a typed object (`{"type": "global"}`, `{"type": "thread"}`, or a
  * custom type with optional extra fields). Unknown types and extra fields
  * round-trip via [[Custom]] without dropping intentional `null` values.
  */
enum UiEntrypoint:
  /** Open the View as a starting point (e.g. from an app launcher); host calls the tool with `{}`. */
  case Global

  /** Open the View inside a conversation, to which it then belongs; host calls the tool with `{}`. */
  case Thread

  /** An extension or future entrypoint kind, preserving its `type` and any extra fields. */
  case Custom(`type`: NonEmptyString, extra: JsonObject = JsonObject.empty)

object UiEntrypoint:
  given Encoder.AsObject[UiEntrypoint] =
    case Global => JsonObject("type" -> Json.fromString("global"))
    case Thread => JsonObject("type" -> Json.fromString("thread"))
    case Custom(t, extra) =>
      JsonObject.fromIterable(("type" -> Json.fromString(t)) +: extra.remove("type").toList)

  given Decoder[UiEntrypoint] = Decoder.decodeJsonObject.emap { obj =>
    obj("type").flatMap(_.asString) match
      case None => Left("entrypoint must be an object with a string 'type' field")
      case Some(raw) =>
        raw.refineEither[Not[Empty]].left.map(_ => "entrypoint 'type' must not be empty").map { nonEmpty =>
          val extra = obj.remove("type")
          if extra.isEmpty then
            raw match
              case "global" => UiEntrypoint.Global
              case "thread" => UiEntrypoint.Thread
              case _        => UiEntrypoint.Custom(nonEmpty)
          else UiEntrypoint.Custom(nonEmpty, extra)
        }
  }

private[apps] val appsCodecConfig: Configuration = Configuration.default.withDefaults

private[apps] inline def appsCodec[A](using Mirror.ProductOf[A]): Codec.AsObject[A] =
  Codec.AsObject.from(
    ConfiguredDecoder.derived[A](using appsCodecConfig),
    ConfiguredEncoder.derived[A](using appsCodecConfig).mapJsonObject(_.filter(!_._2.isNull))
  )

/** `_meta.ui` on a tool. */
final case class UiToolMeta(
    resourceUri: Option[UiUri] = None,
    visibility: Option[List[Visibility]] = None,
    entrypoints: Option[List[UiEntrypoint]] = None
)

object UiToolMeta:
  given Codec.AsObject[UiToolMeta] = appsCodec[UiToolMeta]

/** Which origins a View may reach. Each list left out means none: the default
  * sandbox allows no network access.
  */
final case class UiCsp(
    connectDomains: Option[List[NonEmptyString]] = None,
    resourceDomains: Option[List[NonEmptyString]] = None,
    frameDomains: Option[List[NonEmptyString]] = None,
    baseUriDomains: Option[List[NonEmptyString]] = None
)

object UiCsp:
  given Codec.AsObject[UiCsp] = appsCodec[UiCsp]

/** Browser features a View asks the host to grant its iframe (the iframe's
  * `allow` attribute). Each present field is a request; the host decides.
  */
final case class UiPermissions(
    camera: Option[JsonObject] = None,
    microphone: Option[JsonObject] = None,
    geolocation: Option[JsonObject] = None,
    clipboardWrite: Option[JsonObject] = None
)

object UiPermissions:
  given Codec.AsObject[UiPermissions] = appsCodec[UiPermissions]

  private val requested = Some(JsonObject.empty)
  val camera: UiPermissions         = UiPermissions(camera = requested)
  val microphone: UiPermissions     = UiPermissions(microphone = requested)
  val geolocation: UiPermissions    = UiPermissions(geolocation = requested)
  val clipboardWrite: UiPermissions = UiPermissions(clipboardWrite = requested)

  extension (a: UiPermissions)
    /** Both sets of requests: `UiPermissions.microphone ++ UiPermissions.clipboardWrite`. */
    def ++(b: UiPermissions): UiPermissions =
      UiPermissions(a.camera.orElse(b.camera), a.microphone.orElse(b.microphone), a.geolocation.orElse(b.geolocation), a.clipboardWrite.orElse(b.clipboardWrite))

/** `_meta.ui` on a View resource. `domain` is host-specific: see the host's
  * documentation before setting it.
  *
  * `availableDisplayModes` lists the display modes the View supports (takes
  * precedence over the deprecated `appCapabilities.availableDisplayModes`);
  * `preferredDisplayMode` hints the initial display mode (must be listed in
  * `availableDisplayModes` if both are set).
  */
final case class UiResourceMeta(
    csp: Option[UiCsp] = None,
    permissions: Option[UiPermissions] = None,
    domain: Option[NonEmptyString] = None,
    prefersBorder: Option[Boolean] = None,
    availableDisplayModes: Option[List[DisplayMode]] = None,
    preferredDisplayMode: Option[DisplayMode] = None
)

object UiResourceMeta:
  given Codec.AsObject[UiResourceMeta] = appsCodec[UiResourceMeta]

extension [F[_]](tool: McpTool[F])
  /** Links the tool to the View at `resourceUri`. With no `visibility`, the
    * host's default applies: both the model and the View may call it.
    */
  def withUi(resourceUri: UiUri, visibility: Visibility*): McpTool[F] =
    val existing = tool.definition._meta.getOrElse(MetaObject.empty)
    val ui       = UiToolMeta(Some(resourceUri), Option.when(visibility.nonEmpty)(visibility.toList.distinct))
    val meta = existing ++ Map(
      McpApps.UiKey                -> McpApps.mergeUiMeta(existing, ui.asJson),
      McpApps.LegacyResourceUriKey -> Json.fromString(resourceUri)
    )
    tool.copy(definition = tool.definition.copy(_meta = Some(meta)))

  /** Who may call the tool, for a tool with no View of its own: often
    * `Visibility.App`, a tool only Views call (a View polling its server).
    */
  def withVisibility(visibility: Visibility, more: Visibility*): McpTool[F] =
    val existing = tool.definition._meta.getOrElse(MetaObject.empty)
    val ui       = UiToolMeta(visibility = Some((visibility +: more).toList.distinct))
    val meta     = existing ++ Map(McpApps.UiKey -> McpApps.mergeUiMeta(existing, ui.asJson))
    tool.copy(definition = tool.definition.copy(_meta = Some(meta)))

  /** Declares ways for the user to open this tool's View from the host's own
    * UI (`_meta.ui.entrypoints`). Only has an effect on a tool with a UI
    * resource.
    */
  def withEntrypoints(entrypoint: UiEntrypoint, more: UiEntrypoint*): McpTool[F] =
    val existing = tool.definition._meta.getOrElse(MetaObject.empty)
    val ui       = UiToolMeta(entrypoints = Some((entrypoint +: more).toList.distinct))
    val meta     = existing ++ Map(McpApps.UiKey -> McpApps.mergeUiMeta(existing, ui.asJson))
    tool.copy(definition = tool.definition.copy(_meta = Some(meta)))
