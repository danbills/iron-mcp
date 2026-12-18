package ironmcp
package events

/** Raw HTTP response returned by a [[WebhookTransport]]. */
final case class WebhookHttpResponse(
    status: Int,
    body: Array[Byte],
    headers: Map[String, String] = Map.empty
):
  def isSuccess: Boolean = status >= 200 && status < 300

  /** Case-insensitive lookup for an HTTP response header. */
  def header(name: String): Option[String] =
    headers.collectFirst { case (k, v) if k.equalsIgnoreCase(name) => v }

/** Pure, http4s-free outbound HTTP transport abstraction for webhook delivery and verification.
  *
  * Implementations (such as the SSRF-hardened JVM connector in `iron-mcp-events-http`) MUST:
  *   - Resolve DNS at delivery/verification time and block non-globally-routable IPs
  *   - Connect directly to the validated IP with the original `Host` header and TLS SNI
  *   - Never follow HTTP redirects
  */
trait WebhookTransport[F[_]]:

  /** Delivers a signed webhook POST (event occurrence or control envelope) to `url`. */
  def post(
      url: WebhookUrl,
      headers: List[(String, String)],
      body: Array[Byte]
  ): F[Either[WebhookErrorCategory, WebhookHttpResponse]]

  /** Fetches `https://<origin>/.well-known/mcp-webhook-receiver.json` over the SSRF-hardened path. */
  def getWellKnown(origin: String): F[Either[WebhookErrorCategory, WebhookHttpResponse]]
