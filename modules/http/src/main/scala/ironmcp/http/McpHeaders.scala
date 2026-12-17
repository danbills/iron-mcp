package ironmcp
package http

import java.nio.ByteBuffer
import java.nio.charset.CodingErrorAction
import java.nio.charset.StandardCharsets.UTF_8
import java.util.{Base64, Locale}

import io.circe.{Json, JsonObject}
import org.typelevel.ci.CIString

/** The request headers the Streamable HTTP binding mirrors from the body, and
  * its rule for values that are not safe in a header.
  */
object McpHeaders:

  val ProtocolVersion: CIString = CIString("MCP-Protocol-Version")
  val Method: CIString          = CIString("Mcp-Method")
  val Name: CIString            = CIString("Mcp-Name")
  val ParamPrefix: String       = "Mcp-Param-"
  val ParamAnnotation: String   = "x-mcp-header"

  /** The `Mcp-Param-{Suffix}` header name for an `x-mcp-header` suffix. */
  def paramHeader(suffix: String): CIString = CIString(ParamPrefix + suffix)

  /** The methods whose target is mirrored into `Mcp-Name`, and the param it comes from. */
  def nameParam(method: String): Option[String] = method match
    case "tools/call" | "prompts/get" | "events/poll" | "events/stream" | "events/subscribe" | "events/unsubscribe" =>
      Some("name")
    case "resources/read" => Some("uri")
    case _                => None

  private val reservedParamSuffixes: Set[CIString] = Set(
    ProtocolVersion,
    Method,
    Name,
    CIString("Mcp-Session-Id"),
    CIString("Mcp-Param")
  )

  private val scalarSchemaTypes: Set[String] = Set("string", "integer", "number", "boolean")

  private def isTokenChar(c: Char): Boolean =
    (c >= 'a' && c <= 'z') ||
      (c >= 'A' && c <= 'Z') ||
      (c >= '0' && c <= '9') ||
      "!#$%&'*+-.^_`|~".indexOf(c) >= 0

  /** Validates an `x-mcp-header` suffix for `Mcp-Param-{Name}`.
    *
    * Must be a non-empty RFC 9110 HTTP header token (no whitespace, delimiters,
    * or control characters) and must not reuse a reserved MCP header name or
    * duplicate the `Mcp-Param-` prefix.
    */
  def validateParamSuffix(suffix: String): Either[String, String] =
    if suffix.isEmpty then Left(s"$ParamAnnotation must not be empty")
    else if !suffix.forall(isTokenChar) then Left(s"$ParamAnnotation '$suffix' is not a valid HTTP header token")
    else if reservedParamSuffixes.contains(CIString(suffix)) ||
      suffix.toLowerCase(Locale.ROOT).startsWith(ParamPrefix.toLowerCase(Locale.ROOT))
    then Left(s"$ParamAnnotation '$suffix' is reserved")
    else Right(suffix)

  /** Whether `suffix` is a valid `x-mcp-header` value. */
  def isValidParamSuffix(suffix: String): Boolean = validateParamSuffix(suffix).isRight

  private def checkScalarType(propName: String, propObj: JsonObject): Either[String, Unit] =
    propObj("type") match
      case None => Right(())
      case Some(tpe) =>
        tpe.asString match
          case Some(s) if scalarSchemaTypes.contains(s) => Right(())
          case Some(other) =>
            Left(s"property '$propName' has $ParamAnnotation on non-scalar type '$other'")
          case None =>
            tpe.asArray match
              case Some(arr) =>
                val names = arr.flatMap(_.asString)
                if names.length != arr.length then Left(s"property '$propName' has invalid type array")
                else
                  val nonNull = names.filterNot(_ == "null")
                  if nonNull.nonEmpty && nonNull.forall(scalarSchemaTypes.contains) then Right(())
                  else Left(s"property '$propName' has $ParamAnnotation on non-scalar type")
              case None =>
                Left(s"property '$propName' has invalid type declaration")

  /** Parses `"x-mcp-header": "<Name>"` annotations from top-level `properties`
    * of an `inputSchema`, returning `Map[propertyName, headerSuffix]`.
    *
    * Returns `Left` if any annotation violates transport constraints: non-string
    * annotation value, invalid/reserved header token, case-insensitively
    * duplicate header suffix across properties, or a non-scalar property `type`.
    */
  def extractParamHeaders(inputSchema: JsonObject): Either[String, Map[String, String]] =
    inputSchema("properties") match
      case None => Right(Map.empty)
      case Some(propsJson) =>
        propsJson.asObject match
          case None => Left("inputSchema.properties must be an object")
          case Some(props) =>
            props.toList
              .foldLeft[Either[String, (Map[String, String], Set[CIString])]](Right((Map.empty, Set.empty))) {
                case (left @ Left(_), _) => left
                case (Right((acc, seen)), (propName, propJson)) =>
                  propJson.asObject.flatMap(_(ParamAnnotation)) match
                    case None => Right((acc, seen))
                    case Some(rawAnnotation) =>
                      for
                        suffix <- rawAnnotation.asString.toRight(s"property '$propName' has non-string $ParamAnnotation")
                        valid  <- validateParamSuffix(suffix)
                        ci      = CIString(valid)
                        _      <- Either.cond(!seen.contains(ci), (), s"duplicate $ParamAnnotation suffix '$valid'")
                        _      <- propJson.asObject.fold(Right(()))(checkScalarType(propName, _))
                      yield (acc.updated(propName, valid), seen + ci)
              }
              .map(_._1)

  /** Formats a scalar JSON argument (`String`, `Number`, `Boolean`) as its
    * unencoded header value; returns `None` for `null`, arrays, and objects.
    */
  def formatParamValue(value: Json): Option[String] =
    value.fold(
      jsonNull = None,
      jsonBoolean = b => Some(b.toString),
      jsonNumber = n => Some(n.toString),
      jsonString = s => Some(s),
      jsonArray = _ => None,
      jsonObject = _ => None
    )

  /** Encodes `Mcp-Param-{Suffix}` headers for annotated properties present in
    * `params.arguments`.
    */
  def paramHeadersFor(params: Option[Json], mapping: Map[String, String]): List[(CIString, String)] =
    if mapping.isEmpty then Nil
    else
      params.flatMap(_.hcursor.downField("arguments").as[JsonObject].toOption).fold(Nil) { args =>
        mapping.toList.flatMap { (prop, suffix) =>
          args(prop).flatMap(formatParamValue).map(v => paramHeader(suffix) -> encode(v))
        }
      }

  private val Prefix = "=?base64?"
  private val Suffix = "?="

  /** A value as it may go in a header: as-is when it is visible ASCII with no
    * leading or trailing whitespace, otherwise `=?base64?…?=`. A plain value
    * that already starts with the sentinel prefix is encoded too, so it cannot
    * be misread.
    */
  def encode(value: String): String =
    val safe = value.nonEmpty && value.forall(c => c == ' ' || c == '\t' || (c >= 0x21 && c <= 0x7e)) &&
      value.head != ' ' && value.head != '\t' && value.last != ' ' && value.last != '\t'
    val looksEncoded = value.startsWith(Prefix)
    if safe && !looksEncoded then value
    else Prefix + Base64.getEncoder.encodeToString(value.getBytes(UTF_8)) + Suffix

  /** The value a header carries, decoding the sentinel; `None` if it is malformed. */
  def decode(raw: String): Option[String] =
    if raw.startsWith(Prefix) then
      if raw.endsWith(Suffix) && raw.length >= Prefix.length + Suffix.length then
        val payload = raw.substring(Prefix.length, raw.length - Suffix.length)
        scala.util.Try {
          val bytes = Base64.getDecoder.decode(payload)
          val decoder = UTF_8
            .newDecoder()
            .onMalformedInput(CodingErrorAction.REPORT)
            .onUnmappableCharacter(CodingErrorAction.REPORT)
          decoder.decode(ByteBuffer.wrap(bytes)).toString
        }.toOption
      else None
    else Some(raw)
