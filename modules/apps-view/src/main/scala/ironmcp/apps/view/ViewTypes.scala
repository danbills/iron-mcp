package ironmcp.apps.view

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder, ConfiguredEncoder}
import io.circe.syntax.*
import io.github.iltotore.iron.circe.given
import ironmcp.protocol.{Implementation, ProtocolVersion, RequestId, Tool}
import scala.deriving.Mirror

/** The types of the MCP Apps View dialect (ext-apps `spec.types.ts`, protocol
  * `2026-01-26`) that are not already MCP types in `ironmcp.protocol`.
  *
  * Outgoing JSON drops absent fields: hosts validate with schemas that accept
  * a missing optional field but not a `null` one.
  */
private def stringEnum[A](values: Array[A], what: String): Codec[A] =
  Codec.from(
    Decoder[String].emap(raw => values.find(_.toString == raw).toRight(s"not a $what: $raw")),
    Encoder[String].contramap(_.toString)
  )

private[view] val viewCodecConfig: Configuration = Configuration.default.withDefaults

private[view] inline def viewCodec[A](using Mirror.ProductOf[A]): Codec.AsObject[A] =
  Codec.AsObject.from(
    ConfiguredDecoder.derived[A](using viewCodecConfig),
    ConfiguredEncoder.derived[A](using viewCodecConfig).mapJsonObject(_.filter(!_._2.isNull))
  )

enum Theme:
  case light, dark

object Theme:
  given Codec[Theme] = stringEnum(values, "theme")

enum DisplayMode:
  case `inline`, fullscreen, pip

object DisplayMode:
  given Codec[DisplayMode] = stringEnum(values, "display mode")

enum Platform:
  case web, desktop, mobile

object Platform:
  given Codec[Platform] = stringEnum(values, "platform")

/** `{}` capabilities: present means supported. */
final case class ListChanged(listChanged: Option[Boolean] = None)

object ListChanged:
  given Codec.AsObject[ListChanged] = viewCodec[ListChanged]

/** The content kinds a host accepts in `ui/message` or `ui/update-model-context`. */
final case class Modalities(
    text: Option[JsonObject] = None,
    image: Option[JsonObject] = None,
    audio: Option[JsonObject] = None,
    resource: Option[JsonObject] = None,
    resourceLink: Option[JsonObject] = None,
    structuredContent: Option[JsonObject] = None
)

object Modalities:
  given Codec.AsObject[Modalities] = viewCodec[Modalities]

/** What sandbox features the host supports for the View iframe. */
final case class SandboxCapabilities(
    permissions: Option[JsonObject] = None,
    csp: Option[JsonObject] = None
)

object SandboxCapabilities:
  given Codec.AsObject[SandboxCapabilities] = viewCodec[SandboxCapabilities]

/** Host supports saving View state via `ui/set-view-state`.
  *
  * `maxBytes` is the largest state accepted (UTF-8 JSON byte length, RFC 8785
  * Section 3.2.2); when `readOnly` is `Some(true)`, the View receives saved
  * state in `hostContext.viewState` but cannot modify it.
  */
final case class ViewStateCapability(
    maxBytes: Int,
    readOnly: Option[Boolean] = None
)

object ViewStateCapability:
  given Codec.AsObject[ViewStateCapability] = viewCodec[ViewStateCapability]

/** Parameters for `ui/set-view-state` (View -> Host).
  *
  * `state = None` encodes explicitly as `{"state": null}` to clear the saved
  * state; intentional `Json.Null` entries inside `state` are preserved.
  */
final case class SetViewStateParams(state: Option[JsonObject])

object SetViewStateParams:
  given Decoder[SetViewStateParams] = Decoder.instance: cursor =>
    val field = cursor.downField("state")
    field.focus match
      case None                => Left(DecodingFailure("missing required field: state", field.history))
      case Some(j) if j.isNull => Right(SetViewStateParams(None))
      case Some(_)             => field.as[JsonObject].map(obj => SetViewStateParams(Some(obj)))

  given Encoder.AsObject[SetViewStateParams] = params =>
    JsonObject("state" -> params.state.fold(Json.Null)(Json.fromJsonObject))

/** What the host offers the View. Each field's presence is the capability. */
final case class HostCapabilities(
    experimental: Option[JsonObject] = None,
    openLinks: Option[JsonObject] = None,
    downloadFile: Option[JsonObject] = None,
    serverTools: Option[ListChanged] = None,
    serverResources: Option[ListChanged] = None,
    logging: Option[JsonObject] = None,
    sandbox: Option[SandboxCapabilities] = None,
    updateModelContext: Option[Modalities] = None,
    viewState: Option[ViewStateCapability] = None,
    message: Option[Modalities] = None,
    sampling: Option[JsonObject] = None
)

object HostCapabilities:
  given Codec.AsObject[HostCapabilities] = viewCodec[HostCapabilities]

/** What the View declares in `ui/initialize`. */
final case class AppCapabilities(
    experimental: Option[JsonObject] = None,
    tools: Option[ListChanged] = None,
    @deprecated("Declare UiResourceMeta.availableDisplayModes on the UI resource instead.", "ext-apps 2.2.0")
    availableDisplayModes: Option[List[DisplayMode]] = None
)

object AppCapabilities:
  given Codec.AsObject[AppCapabilities] = viewCodec[AppCapabilities]

/** `containerDimensions`: a fixed size or a maximum, per axis. The spec's union
  * of objects flattens to four optional fields.
  */
final case class ContainerDimensions(
    width: Option[Double] = None,
    maxWidth: Option[Double] = None,
    height: Option[Double] = None,
    maxHeight: Option[Double] = None
)

object ContainerDimensions:
  given Codec.AsObject[ContainerDimensions] = viewCodec[ContainerDimensions]

final case class DeviceCapabilities(touch: Option[Boolean] = None, hover: Option[Boolean] = None)

object DeviceCapabilities:
  given Codec.AsObject[DeviceCapabilities] = viewCodec[DeviceCapabilities]

final case class SafeAreaInsets(top: Double, right: Double, bottom: Double, left: Double) derives Codec.AsObject

/** The tool call this View instance renders. */
final case class ToolInfo(tool: Tool, id: Option[RequestId] = None)

object ToolInfo:
  given Codec.AsObject[ToolInfo] = viewCodec[ToolInfo]

/** `styles`: the host's CSS custom properties (`--color-background-primary`,
  * ...) and font CSS. A variable the host leaves undefined is left out.
  */
final case class Styles(variables: Map[String, String] = Map.empty, fonts: Option[String] = None)

object Styles:
  given Decoder[Styles] = Decoder.instance: cursor =>
    for
      variables <- cursor.get[Option[Map[String, Option[String]]]]("variables")
      fonts     <- cursor.downField("css").get[Option[String]]("fonts").orElse(Right(None))
    yield Styles(variables.getOrElse(Map.empty).collect { case (key, Some(value)) => key -> value }, fonts)

  given Encoder.AsObject[Styles] = styles =>
    JsonObject(
      "variables" -> (if styles.variables.isEmpty then Json.Null else styles.variables.asJson),
      "css"       -> styles.fonts.fold(Json.Null)(fonts => Json.obj("fonts" -> fonts.asJson))
    ).filter((_, value) => !value.isNull)

/** The host's context for this View: theme, styles, display mode, sizes,
  * locale and so on, as of `ui/initialize` and every
  * `ui/notifications/host-context-changed` since.
  *
  * Context is advisory, so decoding never fails: a field the View cannot read
  * is absent. `raw` keeps everything the host sent, including keys this type
  * does not name, and changes merge into it key by key, as in ext-apps.
  */
final case class HostContext(
    toolInfo: Option[ToolInfo] = None,
    theme: Option[Theme] = None,
    styles: Option[Styles] = None,
    displayMode: Option[DisplayMode] = None,
    availableDisplayModes: Option[List[DisplayMode]] = None,
    containerDimensions: Option[ContainerDimensions] = None,
    locale: Option[String] = None,
    timeZone: Option[String] = None,
    userAgent: Option[String] = None,
    platform: Option[Platform] = None,
    deviceCapabilities: Option[DeviceCapabilities] = None,
    safeAreaInsets: Option[SafeAreaInsets] = None,
    viewState: Option[Option[JsonObject]] = None,
    raw: JsonObject = JsonObject.empty
):
  /** This context with a `host-context-changed` update applied. */
  def merge(update: JsonObject): HostContext =
    val base   = Encoder.AsObject[HostContext].encodeObject(this)
    val merged = HostContext.mergeObjects(base, update)
    val withStyles = (base("styles"), update("styles")) match
      case (Some(b), Some(o)) => merged.add("styles", HostContext.mergeStyles(b, o))
      case _                  => merged
    HostContext.fromJson(withStyles)

  /** Returns this context with `viewState` set to `state` (or `null` when
    * `None`), keeping `raw` in sync so subsequent `merge` calls preserve it.
    */
  def withViewState(state: Option[JsonObject]): HostContext =
    copy(
      viewState = Some(state),
      raw = raw.add("viewState", state.fold(Json.Null)(Json.fromJsonObject))
    )

object HostContext:
  val empty: HostContext = HostContext()

  private def mergeObjects(base: JsonObject, over: JsonObject): JsonObject =
    JsonObject.fromIterable(base.toIterable ++ over.toIterable)

  private def mergeStyles(base: Json, over: Json): Json =
    (base.asObject, over.asObject) match
      case (Some(b), Some(o)) =>
        val merged = mergeObjects(b, o)
        val withVars = (b("variables").flatMap(_.asObject), o("variables").flatMap(_.asObject)) match
          case (Some(bv), Some(ov)) => merged.add("variables", Json.fromJsonObject(mergeObjects(bv, ov)))
          case _                    => merged
        val withCss = (b("css").flatMap(_.asObject), o("css").flatMap(_.asObject)) match
          case (Some(bc), Some(oc)) => withVars.add("css", Json.fromJsonObject(mergeObjects(bc, oc)))
          case _                    => withVars
        Json.fromJsonObject(withCss)
      case _ => over

  def fromJson(json: JsonObject): HostContext =
    val cursor = Json.fromJsonObject(json).hcursor
    def field[A: Decoder](key: String): Option[A] = cursor.get[Option[A]](key).toOption.flatten
    val viewState: Option[Option[JsonObject]] = json("viewState").flatMap {
      case j if j.isNull => Some(None)
      case j             => j.asObject.map(Some(_))
    }
    HostContext(
      toolInfo = field[ToolInfo]("toolInfo"),
      theme = field[Theme]("theme"),
      styles = field[Styles]("styles"),
      displayMode = field[DisplayMode]("displayMode"),
      availableDisplayModes = field[List[Json]]("availableDisplayModes").map(_.flatMap(_.as[DisplayMode].toOption)),
      containerDimensions = field[ContainerDimensions]("containerDimensions"),
      locale = field[String]("locale"),
      timeZone = field[String]("timeZone"),
      userAgent = field[String]("userAgent"),
      platform = field[Platform]("platform"),
      deviceCapabilities = field[DeviceCapabilities]("deviceCapabilities"),
      safeAreaInsets = field[SafeAreaInsets]("safeAreaInsets"),
      viewState = viewState,
      raw = json
    )

  given Decoder[HostContext] = Decoder.decodeJsonObject.map(fromJson)

  /** Writes the typed fields over `raw`, so a context built in code (a test
    * host, say) encodes what it says. Intentional `"viewState": null` is
    * preserved when `viewState` is `Some(None)`.
    */
  given Encoder.AsObject[HostContext] = context =>
    val typed = JsonObject(
      "toolInfo"              -> context.toolInfo.asJson,
      "theme"                 -> context.theme.asJson,
      "styles"                -> context.styles.asJson,
      "displayMode"           -> context.displayMode.asJson,
      "availableDisplayModes" -> context.availableDisplayModes.asJson,
      "containerDimensions"   -> context.containerDimensions.asJson,
      "locale"                -> context.locale.asJson,
      "timeZone"              -> context.timeZone.asJson,
      "userAgent"             -> context.userAgent.asJson,
      "platform"              -> context.platform.asJson,
      "deviceCapabilities"    -> context.deviceCapabilities.asJson,
      "safeAreaInsets"        -> context.safeAreaInsets.asJson
    ).filter((_, value) => !value.isNull)
    val withViewState = context.viewState match
      case None              => typed
      case Some(None)        => typed.add("viewState", Json.Null)
      case Some(Some(state)) => typed.add("viewState", Json.fromJsonObject(state))
    JsonObject.fromIterable(context.raw.toIterable ++ withViewState.toIterable)

/** The host's answer to `ui/initialize`. */
final case class InitializeResult(
    protocolVersion: ProtocolVersion,
    hostInfo: Implementation,
    hostCapabilities: HostCapabilities,
    hostContext: HostContext
)

object InitializeResult:
  given Decoder[InitializeResult] = Decoder.instance: cursor =>
    for
      version      <- cursor.get[ProtocolVersion]("protocolVersion")
      hostInfo     <- cursor.get[Implementation]("hostInfo")
      capabilities <- cursor.get[Option[HostCapabilities]]("hostCapabilities")
      context      <- cursor.get[Option[HostContext]]("hostContext")
    yield InitializeResult(version, hostInfo, capabilities.getOrElse(HostCapabilities()), context.getOrElse(HostContext.empty))

  given Encoder.AsObject[InitializeResult] =
    ConfiguredEncoder.derived[InitializeResult](using viewCodecConfig).mapJsonObject(_.filter(!_._2.isNull))
