package ironmcp
package protocol

import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*

/** Constraints taken directly from the MCP specification. Where the spec states
  * a rule in prose, it is stated here as a type, so violating it is a
  * compile error for literals and a decode error for wire data.
  */

type NonEmptyString = String :| Not[Empty]

/** Protocol revisions are dates: `YYYY-MM-DD`. */
type ProtocolVersionC = Match["^[0-9]{4}-[0-9]{2}-[0-9]{2}$"]
type ProtocolVersion  = String :| ProtocolVersionC

/** An ISO 8601 / RFC 3339 date-time timestamp with timezone designator
  * (`YYYY-MM-DDTHH:MM:SSZ`, optional fractional seconds, or `±HH:MM` offset).
  */
type Iso8601TimestampC = Match[
  "^[0-9]{4}-(?:0[1-9]|1[0-2])-(?:0[1-9]|[12][0-9]|3[01])T(?:[01][0-9]|2[0-3]):[0-5][0-9]:(?:[0-5][0-9]|60)(?:\\.[0-9]+)?(?:Z|[+-](?:[01][0-9]|2[0-3]):[0-5][0-9])$"
]
type Iso8601Timestamp = String :| Iso8601TimestampC

object Iso8601Timestamp:

  private def pad2(n: Int): String =
    if n < 10 then s"0$n" else n.toString

  private def pad3(n: Int): String =
    if n < 10 then s"00$n" else if n < 100 then s"0$n" else n.toString

  private def pad4(n: Int): String =
    if n < 10 then s"000$n" else if n < 100 then s"00$n" else if n < 1000 then s"0$n" else n.toString

  /** Formats epoch milliseconds as UTC ISO 8601 (`YYYY-MM-DDTHH:MM:SS[.SSS]Z`) without `java.time`. */
  def fromEpochMillis(epochMillis: Long): Iso8601Timestamp =
    val totalSeconds = Math.floorDiv(epochMillis, 1000L)
    val millis       = Math.floorMod(epochMillis, 1000L).toInt
    val days         = Math.floorDiv(totalSeconds, 86400L)
    val secsOfDay    = Math.floorMod(totalSeconds, 86400L).toInt
    val hour         = secsOfDay / 3600
    val minute       = (secsOfDay % 3600) / 60
    val second       = secsOfDay % 60

    // Howard Hinnant's civil_from_days: proleptic Gregorian calendar from days since 1970-01-01.
    val z     = days + 719468L
    val era   = (if z >= 0 then z else z - 146096L) / 146097L
    val doe   = (z - era * 146097L).toInt
    val yoe   = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    val y     = yoe.toLong + era * 400L
    val doy   = doe - (365 * yoe + yoe / 4 - yoe / 100)
    val mp    = (5 * doy + 2) / 153
    val day   = doy - (153 * mp + 2) / 5 + 1
    val month = mp + (if mp < 10 then 3 else -9)
    val year  = y + (if month <= 2 then 1L else 0L)

    if year < 0L || year > 9999L then
      throw IllegalArgumentException(s"Epoch millis $epochMillis produces out-of-range ISO 8601 year $year")

    val date = s"${pad4(year.toInt)}-${pad2(month)}-${pad2(day)}"
    val time = s"${pad2(hour)}:${pad2(minute)}:${pad2(second)}"
    val frac = if millis == 0 then "" else s".${pad3(millis)}"
    val raw  = s"${date}T${time}${frac}Z"
    raw.refineEither[Iso8601TimestampC].fold(e => throw IllegalArgumentException(e), identity)

/** Tool names as every host enforces them. */
type ToolNameC = Match["^[a-zA-Z0-9_.-]{1,128}$"]
type ToolName  = String :| ToolNameC

/** `_meta` keys, spelled out by the spec:
  *
  *   - optional prefix: dot-separated labels then a slash; each label starts
  *     with a letter, ends with a letter or digit, interior may hyphenate
  *   - name: starts and ends alphanumeric; interior may add `-`, `_`, `.`
  */
type MetaKeyC = Match[
  "^(?:[A-Za-z](?:[A-Za-z0-9-]*[A-Za-z0-9])?(?:\\.[A-Za-z](?:[A-Za-z0-9-]*[A-Za-z0-9])?)*/)?[A-Za-z0-9](?:[A-Za-z0-9._-]*[A-Za-z0-9])?$"
]
type MetaKey = String :| MetaKeyC

/** Pagination cursors are opaque to clients but never empty on the wire. */
type Cursor = String :| Not[Empty]

type Uri      = String :| Not[Empty]
/** A media type, with optional parameters (RFC 6838, RFC 9110 §8.3.1), such as
  * `text/html;profile=mcp-app`, the MCP Apps resource type.
  */
type MimeTypeC = Match[
  "^[a-zA-Z0-9!#$&^_.+-]+/[a-zA-Z0-9!#$&^_.+-]+(?:[ \\t]*;[ \\t]*[a-zA-Z0-9!#$&^_.+-]+=(?:[a-zA-Z0-9!#$&^_.+-]+|\"[^\"]*\"))*$"
]
type MimeType = String :| MimeTypeC

/** JSON-RPC forbids fractional ids in practice; MCP allows string or number. */
type IdNumber = Long

/** Base64 payloads for binary content blocks (non-empty, length divisible by 4). */
type Base64C = Match["^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{4}|[A-Za-z0-9+/]{3}=|[A-Za-z0-9+/]{2}==)$"]
type Base64  = String :| Base64C

type NonNegativeLongC = GreaterEqual[0L]
type NonNegativeLong  = Long :| NonNegativeLongC

type PositiveLongC = Greater[0L]
type PositiveLong  = Long :| PositiveLongC

type NonNegativeIntC = GreaterEqual[0]
type NonNegativeInt  = Int :| NonNegativeIntC

type PositiveIntC = Greater[0]
type PositiveInt  = Int :| PositiveIntC

/** A normalized priority or score in `[0.0, 1.0]`. */
type UnitIntervalC = Interval.Closed[0.0, 1.0]
type UnitInterval  = Double :| UnitIntervalC

/** A cache TTL is a duration, so it cannot be negative. This is the wire-level
  * constraint on every `ttlMs` the spec defines.
  */
type CacheTtlMsC = GreaterEqual[0L]
type CacheTtlMs  = Long :| CacheTtlMsC

/** How long a client may cache `server/discover`. Policy, not spec: positive,
  * and never more than ten minutes — capability changes should become visible
  * to a running host within one coffee break, not one working day.
  */
type DiscoveryTtlMsC = Interval.Closed[1L, 600000L]
type DiscoveryTtlMs  = Long :| DiscoveryTtlMsC

/** Progress is monotonically increasing per the spec. */
type Progress = Double :| GreaterEqual[0.0]

type Port = Int :| Interval.Closed[1, 65535]

type EndpointPath = String :| (StartWith["/"] & Not[Empty])
