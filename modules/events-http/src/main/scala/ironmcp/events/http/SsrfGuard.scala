package ironmcp
package events
package http

import cats.effect.Sync
import cats.syntax.all.*

import java.io.{BufferedInputStream, ByteArrayOutputStream, EOFException, InputStream, OutputStream}
import java.net.{ConnectException, InetAddress, InetSocketAddress, NoRouteToHostException, Socket, SocketException, SocketTimeoutException, URI, UnknownHostException}
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.security.GeneralSecurityException
import java.util.Collections
import java.util.concurrent.TimeoutException
import javax.net.ssl.{SNIHostName, SSLContext, SSLException, SSLSocket}
import scala.annotation.tailrec
import scala.collection.mutable.ListBuffer
import scala.util.Try
import scala.util.control.NonFatal

/** Delivery-time SSRF guard and hardened HTTPS HTTP/1.1 connector for outbound MCP webhooks.
  *
  * Enforces SEP-3415 §3.5 webhook security requirements:
  *   - Only `https://` URLs are permitted.
  *   - Hostnames are resolved at delivery/verification time via `Config.dnsResolver`.
  *   - Empty resolutions or any resolved IP outside globally routable IANA unicast space
  *     are rejected (preventing DNS rebinding and mixed-IP bypasses), unless explicitly
  *     permitted by `Config.allowPrivateAddresses`.
  *   - TCP connects directly to the validated `InetAddress` (IP pinning) while sending
  *     the original hostname in TLS SNI (`SNIHostName`), enforcing RFC 2818/6125 HTTPS
  *     certificate hostname verification, and transmitting the original `Host` header.
  *   - HTTP redirects (`3xx`) are NEVER followed and are treated as non-2xx errors.
  *   - Failures are strictly categorized into [[WebhookErrorCategory]] without leaking
  *     raw response bodies, arbitrary headers, or status lines.
  */
object SsrfGuard:

  private val MaxHeaderLines     = 256
  private val MaxHeaderLineBytes = 8192

  private final case class Cidr(prefix: Array[Byte], bits: Int):
    def matches(addr: Array[Byte]): Boolean =
      if addr.length != prefix.length then false
      else
        val fullBytes = bits / 8
        val remBits   = bits % 8
        var i         = 0
        var eq        = true
        while i < fullBytes && eq do
          if addr(i) != prefix(i) then eq = false
          i += 1
        if !eq then false
        else if remBits == 0 then true
        else
          val mask = (0xff << (8 - remBits)) & 0xff
          (addr(fullBytes) & mask) == (prefix(fullBytes) & mask)

  private def cidr4(a: Int, b: Int, c: Int, d: Int, bits: Int): Cidr =
    Cidr(Array(a.toByte, b.toByte, c.toByte, d.toByte), bits)

  private def cidr6(h0: Int, h1: Int, h2: Int, h3: Int, h4: Int, h5: Int, h6: Int, h7: Int, bits: Int): Cidr =
    Cidr(
      Array(
        ((h0 >>> 8) & 0xff).toByte, (h0 & 0xff).toByte,
        ((h1 >>> 8) & 0xff).toByte, (h1 & 0xff).toByte,
        ((h2 >>> 8) & 0xff).toByte, (h2 & 0xff).toByte,
        ((h3 >>> 8) & 0xff).toByte, (h3 & 0xff).toByte,
        ((h4 >>> 8) & 0xff).toByte, (h4 & 0xff).toByte,
        ((h5 >>> 8) & 0xff).toByte, (h5 & 0xff).toByte,
        ((h6 >>> 8) & 0xff).toByte, (h6 & 0xff).toByte,
        ((h7 >>> 8) & 0xff).toByte, (h7 & 0xff).toByte
      ),
      bits
    )

  /** IANA IPv4 Special-Purpose Address Registry non-globally-routable ranges. */
  private val BlockedV4: List[Cidr] = List(
    cidr4(0, 0, 0, 0, 8),       // "This network" (RFC 1122)
    cidr4(10, 0, 0, 0, 8),      // Private-Use (RFC 1918)
    cidr4(100, 64, 0, 0, 10),   // Shared Address Space / CGNAT (RFC 6598)
    cidr4(127, 0, 0, 0, 8),     // Loopback (RFC 1122)
    cidr4(169, 254, 0, 0, 16),  // Link-Local & Cloud Metadata (RFC 3927)
    cidr4(172, 16, 0, 0, 12),   // Private-Use (RFC 1918)
    cidr4(192, 0, 0, 0, 24),    // IETF Protocol Assignments (RFC 6890)
    cidr4(192, 0, 2, 0, 24),    // Documentation TEST-NET-1 (RFC 5737)
    cidr4(192, 88, 99, 0, 24),  // Deprecated 6to4 Relay Anycast (RFC 7526)
    cidr4(192, 168, 0, 0, 16),  // Private-Use (RFC 1918)
    cidr4(198, 18, 0, 0, 15),   // Benchmarking (RFC 2544)
    cidr4(198, 51, 100, 0, 24), // Documentation TEST-NET-2 (RFC 5737)
    cidr4(203, 0, 113, 0, 24),  // Documentation TEST-NET-3 (RFC 5737)
    cidr4(224, 0, 0, 0, 4),     // Multicast (RFC 5771)
    cidr4(240, 0, 0, 0, 4)      // Reserved & Limited Broadcast (RFC 1112 / RFC 919)
  )

  private val Ipv4MappedV6: Cidr =
    cidr6(0, 0, 0, 0, 0, 0xffff, 0, 0, 96)

  /** IANA IPv6 Special-Purpose Address Registry non-globally-routable ranges. */
  private val BlockedV6: List[Cidr] = List(
    cidr6(0, 0, 0, 0, 0, 0, 0, 0, 128),          // Unspecified ::/128
    cidr6(0, 0, 0, 0, 0, 0, 0, 1, 128),          // Loopback ::1/128
    cidr6(0, 0, 0, 0, 0, 0, 0, 0, 96),           // Deprecated IPv4-compatible ::/96 (RFC 4291)
    cidr6(0, 0, 0, 0, 0xffff, 0, 0, 0, 96),      // IPv4-translated ::ffff:0:0:0/96 (RFC 2765)
    cidr6(0x0064, 0xff9b, 0, 0, 0, 0, 0, 0, 96), // IPv4-IPv6 Translation 64:ff9b::/96 (RFC 6052)
    cidr6(0x0064, 0xff9b, 1, 0, 0, 0, 0, 0, 48), // Local-Use Translation 64:ff9b:1::/48 (RFC 8215)
    cidr6(0x0100, 0, 0, 0, 0, 0, 0, 0, 64),      // Discard-Only 100::/64 (RFC 6666)
    cidr6(0x2001, 0x0000, 0, 0, 0, 0, 0, 0, 23), // IETF Protocol Assignments 2001::/23 (RFC 2928; includes Teredo/Benchmarking/ORCHID)
    cidr6(0x2001, 0x0db8, 0, 0, 0, 0, 0, 0, 32), // Documentation 2001:db8::/32 (RFC 3849)
    cidr6(0x2001, 0x0002, 0, 0, 0, 0, 0, 0, 48), // Benchmarking 2001:2::/48 (RFC 5180)
    cidr6(0x2001, 0x0010, 0, 0, 0, 0, 0, 0, 28), // Deprecated ORCHID 2001:10::/28 (RFC 4843)
    cidr6(0x2001, 0x0020, 0, 0, 0, 0, 0, 0, 28), // ORCHIDv2 2001:20::/28 (RFC 7343)
    cidr6(0x2001, 0x0000, 0, 0, 0, 0, 0, 0, 32), // Teredo 2001::/32 (RFC 4380)
    cidr6(0x2002, 0x0000, 0, 0, 0, 0, 0, 0, 16), // 6to4 2002::/16 (RFC 3056; can embed private IPv4)
    cidr6(0xfc00, 0, 0, 0, 0, 0, 0, 0, 7),       // Unique-Local fc00::/7 (RFC 4193)
    cidr6(0xfe80, 0, 0, 0, 0, 0, 0, 0, 10),      // Link-Local fe80::/10 (RFC 4291)
    cidr6(0xfec0, 0, 0, 0, 0, 0, 0, 0, 10),      // Deprecated Site-Local fec0::/10
    cidr6(0xff00, 0, 0, 0, 0, 0, 0, 0, 8)        // Multicast ff00::/8 (RFC 4291)
  )

  private def isGloballyRoutableV4(bytes: Array[Byte]): Boolean =
    bytes.length == 4 && !BlockedV4.exists(_.matches(bytes))

  private def isGloballyRoutableV6(bytes: Array[Byte]): Boolean =
    if bytes.length != 16 then false
    else if Ipv4MappedV6.matches(bytes) then
      val embeddedV4 = Array(bytes(12), bytes(13), bytes(14), bytes(15))
      isGloballyRoutableV4(embeddedV4)
    else !BlockedV6.exists(_.matches(bytes))

  /** Returns `true` iff `addr` is a globally routable public unicast IPv4 or IPv6 address
    * according to the IANA IPv4 and IPv6 Special-Purpose Address Registries and standard
    * JVM locality checks.
    */
  def isGloballyRoutable(addr: InetAddress): Boolean =
    if addr.isAnyLocalAddress ||
      addr.isLoopbackAddress ||
      addr.isLinkLocalAddress ||
      addr.isSiteLocalAddress ||
      addr.isMulticastAddress
    then false
    else
      val bytes = addr.getAddress
      if bytes.length == 4 then isGloballyRoutableV4(bytes)
      else if bytes.length == 16 then isGloballyRoutableV6(bytes)
      else false

  /** Default blocking DNS resolver backed by `InetAddress.getAllByName`. */
  def defaultDnsResolver[F[_]: Sync](host: String): F[List[InetAddress]] =
    Sync[F].blocking(InetAddress.getAllByName(host).toList)

  final class Config[F[_]] private (
      val allowPrivateAddresses: Boolean,
      val connectTimeoutMs: Int,
      val readTimeoutMs: Int,
      val maxResponseBytes: Int,
      val dnsResolver: String => F[List[InetAddress]],
      val sslContext: Option[SSLContext]
  ):
    def copy(
        allowPrivateAddresses: Boolean = this.allowPrivateAddresses,
        connectTimeoutMs: Int = this.connectTimeoutMs,
        readTimeoutMs: Int = this.readTimeoutMs,
        maxResponseBytes: Int = this.maxResponseBytes,
        dnsResolver: String => F[List[InetAddress]] = this.dnsResolver,
        sslContext: Option[SSLContext] = this.sslContext
    ): Config[F] =
      new Config(allowPrivateAddresses, connectTimeoutMs, readTimeoutMs, maxResponseBytes, dnsResolver, sslContext)

  object Config:
    def apply[F[_]](using Sync[F])(
        allowPrivateAddresses: Boolean = false,
        connectTimeoutMs: Int = 5000,
        readTimeoutMs: Int = 10000,
        maxResponseBytes: Int = 65536,
        dnsResolver: String => F[List[InetAddress]] = defaultDnsResolver[F],
        sslContext: Option[SSLContext] = None
    ): Config[F] =
      new Config(
        allowPrivateAddresses = allowPrivateAddresses,
        connectTimeoutMs = connectTimeoutMs,
        readTimeoutMs = readTimeoutMs,
        maxResponseBytes = maxResponseBytes,
        dnsResolver = dnsResolver,
        sslContext = sslContext
      )

    def withResolver[F[_]](
        dnsResolver: String => F[List[InetAddress]],
        allowPrivateAddresses: Boolean = false,
        connectTimeoutMs: Int = 5000,
        readTimeoutMs: Int = 10000,
        maxResponseBytes: Int = 65536,
        sslContext: Option[SSLContext] = None
    ): Config[F] =
      new Config(
        allowPrivateAddresses = allowPrivateAddresses,
        connectTimeoutMs = connectTimeoutMs,
        readTimeoutMs = readTimeoutMs,
        maxResponseBytes = maxResponseBytes,
        dnsResolver = dnsResolver,
        sslContext = sslContext
      )

  /** Categorizes an HTTP status code into a [[WebhookErrorCategory]] (`None` for `2xx`).
    * Redirects (`3xx`) are NEVER followed and are categorized as [[WebhookErrorCategory.Http4xx]].
    */
  def categorizeStatus(status: Int): Option[WebhookErrorCategory] =
    if status >= 200 && status < 300 then None
    else if status >= 300 && status < 500 then Some(WebhookErrorCategory.Http4xx)
    else if status >= 500 && status < 600 then Some(WebhookErrorCategory.Http5xx)
    else Some(WebhookErrorCategory.ConnectionRefused)

  /** Requires a `2xx` response; converts any non-`2xx` response into its sanitized [[WebhookErrorCategory]]. */
  def requireSuccess(response: WebhookHttpResponse): Either[WebhookErrorCategory, WebhookHttpResponse] =
    categorizeStatus(response.status).toLeft(response)

  /** Categorizes a low-level network/TLS/timeout exception strictly into [[WebhookErrorCategory]]. */
  def categorizeThrowable(err: Throwable): WebhookErrorCategory =
    @tailrec
    def walk(t: Throwable, depth: Int): WebhookErrorCategory =
      if t == null || depth > 16 then WebhookErrorCategory.ConnectionRefused
      else
        t match
          case _: SSLException | _: GeneralSecurityException => WebhookErrorCategory.TlsError
          case _: SocketTimeoutException | _: TimeoutException => WebhookErrorCategory.Timeout
          case _: ConnectException | _: UnknownHostException | _: NoRouteToHostException | _: SocketException =>
            WebhookErrorCategory.ConnectionRefused
          case other =>
            val cause = other.getCause
            if cause != null && (cause ne other) then walk(cause, depth + 1)
            else WebhookErrorCategory.ConnectionRefused
    walk(err, 0)

  private[http] final case class ParsedHttpsTarget(
      bareHost: String,
      hostHeader: String,
      port: Int,
      requestTarget: String
  )

  private[http] def parseHttpsUrl(rawUrl: String): Either[WebhookErrorCategory, ParsedHttpsTarget] =
    Try(new URI(rawUrl)).toEither.left.map(_ => WebhookErrorCategory.ConnectionRefused).flatMap { uri =>
      val schemeOk = Option(uri.getScheme).exists(_.equalsIgnoreCase("https"))
      val rawHost  = Option(uri.getHost).filter(_.nonEmpty)
      val userInfo = Option(uri.getRawUserInfo)
      if !schemeOk || rawHost.isEmpty || userInfo.isDefined then Left(WebhookErrorCategory.ConnectionRefused)
      else
        val hostVal = rawHost.getOrElse("")
        val port    = if uri.getPort > 0 then uri.getPort else 443
        if port < 1 || port > 65535 then Left(WebhookErrorCategory.ConnectionRefused)
        else
          val bareHost   = stripBrackets(hostVal)
          val hostHeader = if port == 443 then hostVal else s"$hostVal:$port"
          val rawPath    = Option(uri.getRawPath).filter(_.nonEmpty).getOrElse("/")
          val target     = Option(uri.getRawQuery).fold(rawPath)(q => s"$rawPath?$q")
          if hasControlChars(bareHost) || hasControlChars(target) then Left(WebhookErrorCategory.ConnectionRefused)
          else Right(ParsedHttpsTarget(bareHost, hostHeader, port, target))
    }

  private def stripBrackets(host: String): String =
    if host.startsWith("[") && host.endsWith("]") && host.length > 2 then host.substring(1, host.length - 1)
    else host

  private def hasControlChars(s: String): Boolean =
    s.exists(c => c <= 0x1f || c == 0x7f)

  private[http] def isIpLiteral(host: String): Boolean =
    if host == null || host.isEmpty then true
    else
      val h = host.stripSuffix(".")
      if h.isEmpty || h.startsWith("[") || h.contains(":") then true
      else
        val labels = h.split("\\.", -1)
        labels.nonEmpty && labels.forall { label =>
          label.nonEmpty && (
            label.forall(_.isDigit) ||
              (label.length > 2 && label.regionMatches(true, 0, "0x", 0, 2) &&
                label.drop(2).forall(c => c.isDigit || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')))
          )
        }

  /** Resolves `host` via `config.dnsResolver` and verifies that the result is non-empty and
    * EVERY returned address is globally routable (unless `config.allowPrivateAddresses` is `true`).
    */
  def resolveAndValidate[F[_]: Sync](host: String, config: Config[F]): F[Either[WebhookErrorCategory, List[InetAddress]]] =
    config.dnsResolver(host).attempt.map {
      case Left(err) => Left(categorizeThrowable(err))
      case Right(Nil) => Left(WebhookErrorCategory.ConnectionRefused)
      case Right(addrs) =>
        if config.allowPrivateAddresses || addrs.forall(isGloballyRoutable) then Right(addrs)
        else Left(WebhookErrorCategory.ConnectionRefused)
    }

  /** Executes an SSRF-hardened HTTPS HTTP/1.1 request pinned to a validated resolved IP address.
    *
    *   - Redirects (`3xx`) are NEVER followed and return `Left(WebhookErrorCategory.Http4xx)`.
    *   - `2xx` responses return `Right(WebhookHttpResponse(status, body, headers))` with body
    *     bounded by `config.maxResponseBytes`.
    *   - `4xx`/`5xx` responses return `Right(WebhookHttpResponse(status, Array.empty, safeHeaders))`
    *     with raw response bodies stripped and only `Retry-After` preserved (when present),
    *     allowing callers (such as `WebhookDispatcher`) to distinguish `410`/`413`/`429`/`503`
    *     without ever leaking untrusted endpoint response bodies or headers.
    */
  def execute[F[_]: Sync](
      method: String,
      url: String,
      headers: List[(String, String)],
      body: Option[Array[Byte]],
      config: Config[F]
  ): F[Either[WebhookErrorCategory, WebhookHttpResponse]] =
    parseHttpsUrl(url) match
      case Left(cat) => Sync[F].pure(Left(cat))
      case Right(target) =>
        if !validateHeaders(headers) then Sync[F].pure(Left(WebhookErrorCategory.ConnectionRefused))
        else
          resolveAndValidate(target.bareHost, config).flatMap {
            case Left(cat) => Sync[F].pure(Left(cat))
            case Right(addrs) =>
              Sync[F].blocking(connectAndExchange(method, target, addrs, headers, body, config))
          }

  private[http] def validateHeaders(headers: List[(String, String)]): Boolean =
    headers.forall { (k, v) =>
      k.nonEmpty && !hasControlChars(k) && !k.contains(':') && !hasControlChars(v)
    }

  private def connectAndExchange[F[_]](
      method: String,
      target: ParsedHttpsTarget,
      addrs: List[InetAddress],
      headers: List[(String, String)],
      body: Option[Array[Byte]],
      config: Config[F]
  ): Either[WebhookErrorCategory, WebhookHttpResponse] =
    @tailrec
    def attemptAddresses(remaining: List[InetAddress], lastError: WebhookErrorCategory): Either[WebhookErrorCategory, WebhookHttpResponse] =
      remaining match
        case Nil => Left(lastError)
        case addr :: rest =>
          executeSingleAddress(method, target, addr, headers, body, config) match
            case ok @ Right(_) => ok
            case Left(WebhookErrorCategory.ConnectionRefused) if rest.nonEmpty =>
              attemptAddresses(rest, WebhookErrorCategory.ConnectionRefused)
            case Left(cat) => Left(cat)
    attemptAddresses(addrs, WebhookErrorCategory.ConnectionRefused)

  private def executeSingleAddress[F[_]](
      method: String,
      target: ParsedHttpsTarget,
      addr: InetAddress,
      headers: List[(String, String)],
      body: Option[Array[Byte]],
      config: Config[F]
  ): Either[WebhookErrorCategory, WebhookHttpResponse] =
    val rawSocket = new Socket()
    var sslSocket: SSLSocket = null
    try
      rawSocket.connect(new InetSocketAddress(addr, target.port), config.connectTimeoutMs)
      rawSocket.setSoTimeout(config.readTimeoutMs)

      val sslCtx  = config.sslContext.getOrElse(SSLContext.getDefault)
      val factory = sslCtx.getSocketFactory
      sslSocket = factory.createSocket(rawSocket, target.bareHost, target.port, true).asInstanceOf[SSLSocket]

      val sslParams = sslSocket.getSSLParameters
      sslParams.setEndpointIdentificationAlgorithm("HTTPS")
      if !isIpLiteral(target.bareHost) then
        sslParams.setServerNames(Collections.singletonList(new SNIHostName(target.bareHost)))
      sslSocket.setSSLParameters(sslParams)
      sslSocket.setSoTimeout(config.readTimeoutMs)
      sslSocket.startHandshake()

      exchangeHttp(
        method = method,
        requestTarget = target.requestTarget,
        hostHeader = target.hostHeader,
        headers = headers,
        body = body,
        in = sslSocket.getInputStream,
        out = sslSocket.getOutputStream,
        maxResponseBytes = config.maxResponseBytes
      )
    catch
      case NonFatal(err) => Left(categorizeThrowable(err))
    finally
      if sslSocket != null then Try(sslSocket.close()): Unit
      else Try(rawSocket.close()): Unit

  private val RestrictedRequestHeaders: Set[String] =
    Set("host", "connection", "content-length", "transfer-encoding")

  /** Performs the raw HTTP/1.1 request/response exchange over connected streams.
    * Exposed `private[http]` for deterministic offline wire-level tests.
    */
  private[http] def exchangeHttp(
      method: String,
      requestTarget: String,
      hostHeader: String,
      headers: List[(String, String)],
      body: Option[Array[Byte]],
      in: InputStream,
      out: OutputStream,
      maxResponseBytes: Int
  ): Either[WebhookErrorCategory, WebhookHttpResponse] =
    try
      val sb = new StringBuilder(256)
      val _  = sb.append(method).append(' ').append(requestTarget).append(" HTTP/1.1\r\n")
      val _  = sb.append("Host: ").append(hostHeader).append("\r\n")
      val _  = sb.append("Connection: close\r\n")
      body.foreach { bytes =>
        val _ = sb.append("Content-Length: ").append(bytes.length).append("\r\n")
      }
      headers.foreach { (name, value) =>
        if !RestrictedRequestHeaders.contains(name.toLowerCase(java.util.Locale.ROOT)) then
          val _ = sb.append(name).append(": ").append(value).append("\r\n")
      }
      val _ = sb.append("\r\n")

      out.write(sb.toString.getBytes(ISO_8859_1))
      body.foreach(out.write)
      out.flush()

      val buffered = new BufferedInputStream(in)
      readHttpResponse(buffered, maxResponseBytes)
    catch
      case NonFatal(err) => Left(categorizeThrowable(err))

  private def readHttpResponse(
      in: BufferedInputStream,
      maxResponseBytes: Int
  ): Either[WebhookErrorCategory, WebhookHttpResponse] =
    readLine(in, MaxHeaderLineBytes) match
      case None => Left(WebhookErrorCategory.ConnectionRefused)
      case Some(statusLine) =>
        parseStatusCode(statusLine) match
          case None => Left(WebhookErrorCategory.Http5xx)
          case Some(status) =>
            readHeaders(in) match
              case None => Left(WebhookErrorCategory.Http5xx)
              case Some(respHeaders) =>
                if status >= 300 && status < 400 then
                  // NEVER follow HTTP redirects; drop Location/body and report sanitized error category.
                  Left(WebhookErrorCategory.Http4xx)
                else if status >= 400 && status < 600 then
                  // Never leak raw 4xx/5xx error bodies or arbitrary headers; keep only Retry-After if present.
                  Right(sanitizeErrorResponse(status, respHeaders))
                else if status >= 200 && status < 300 then
                  if status == 204 || status == 205 then Right(WebhookHttpResponse(status, Array.emptyByteArray, respHeaders))
                  else readBody(in, respHeaders, maxResponseBytes).map(bytes => WebhookHttpResponse(status, bytes, respHeaders))
                else
                  Left(WebhookErrorCategory.ConnectionRefused)

  private[http] def sanitizeErrorResponse(status: Int, headers: Map[String, String]): WebhookHttpResponse =
    val safeHeaders = headers.collectFirst {
      case (k, v) if k.equalsIgnoreCase("Retry-After") => Map("Retry-After" -> v)
    }.getOrElse(Map.empty)
    WebhookHttpResponse(status = status, body = Array.emptyByteArray, headers = safeHeaders)

  private def parseStatusCode(statusLine: String): Option[Int] =
    val parts = statusLine.split(" ", 3)
    if parts.length >= 2 && parts(0).startsWith("HTTP/1.") && parts(1).length == 3 && parts(1).forall(_.isDigit) then
      parts(1).toIntOption.filter(c => c >= 100 && c <= 599)
    else None

  private def readHeaders(in: BufferedInputStream): Option[Map[String, String]] =
    val headers = ListBuffer.empty[(String, String)]
    var count   = 0
    var done    = false
    var failed  = false
    while !done && !failed do
      readLine(in, MaxHeaderLineBytes) match
        case None => failed = true
        case Some("") => done = true
        case Some(line) =>
          count += 1
          if count > MaxHeaderLines then failed = true
          else
            val colon = line.indexOf(':')
            if colon <= 0 then failed = true
            else
              val name  = line.substring(0, colon).trim
              val value = line.substring(colon + 1).trim
              val _     = headers.addOne(name -> value)
    if failed then None
    else Some(headers.toMap)

  private def readLine(in: InputStream, maxBytes: Int): Option[String] =
    val buf = new ByteArrayOutputStream(128)
    var b   = in.read()
    if b == -1 then None
    else
      var done     = false
      var overflow = false
      while !done && !overflow do
        if b == -1 then done = true
        else if b == '\n' then done = true
        else if b == '\r' then
          val next = in.read()
          if next == '\n' || next == -1 then done = true
          else
            if buf.size >= maxBytes then overflow = true
            else
              buf.write('\r')
              if buf.size >= maxBytes then overflow = true
              else
                buf.write(next)
                b = in.read()
        else
          if buf.size >= maxBytes then overflow = true
          else
            buf.write(b)
            b = in.read()
      if overflow then None
      else Some(new String(buf.toByteArray, ISO_8859_1))

  private def findHeader(headers: Map[String, String], name: String): Option[String] =
    headers.collectFirst { case (k, v) if k.equalsIgnoreCase(name) => v }

  private def readBody(
      in: BufferedInputStream,
      headers: Map[String, String],
      maxBytes: Int
  ): Either[WebhookErrorCategory, Array[Byte]] =
    val isChunked = findHeader(headers, "Transfer-Encoding")
      .exists(_.toLowerCase(java.util.Locale.ROOT).contains("chunked"))
    if isChunked then readChunkedBody(in, maxBytes)
    else
      findHeader(headers, "Content-Length") match
        case Some(rawLen) =>
          rawLen.trim.toLongOption match
            case Some(len) if len >= 0 && len <= maxBytes.toLong =>
              readExactBytes(in, len.toInt)
            case _ =>
              Left(WebhookErrorCategory.Http5xx)
        case None =>
          readToEofBounded(in, maxBytes)

  private def readExactBytes(in: InputStream, count: Int): Either[WebhookErrorCategory, Array[Byte]] =
    val out    = new Array[Byte](count)
    var offset = 0
    while offset < count do
      val n = in.read(out, offset, count - offset)
      if n < 0 then throw new EOFException("premature EOF reading HTTP response body")
      offset += n
    Right(out)

  private def readToEofBounded(in: InputStream, maxBytes: Int): Either[WebhookErrorCategory, Array[Byte]] =
    val out = new ByteArrayOutputStream(math.min(4096, math.max(64, maxBytes)))
    val buf = new Array[Byte](4096)
    var tot = 0
    var eof = false
    while !eof do
      val n = in.read(buf)
      if n < 0 then eof = true
      else
        tot += n
        if tot > maxBytes then return Left(WebhookErrorCategory.Http5xx)
        out.write(buf, 0, n)
    Right(out.toByteArray)

  private def readChunkedBody(in: BufferedInputStream, maxBytes: Int): Either[WebhookErrorCategory, Array[Byte]] =
    val out  = new ByteArrayOutputStream(256)
    var tot  = 0
    var done = false
    while !done do
      val sizeLine = readLine(in, MaxHeaderLineBytes).getOrElse(throw new EOFException("truncated chunk header"))
      val hexPart  = sizeLine.split(";", 2)(0).trim
      val chunkLen = Try(java.lang.Integer.parseInt(hexPart, 16)).toOption.filter(_ >= 0) match
        case Some(n) => n
        case None    => return Left(WebhookErrorCategory.Http5xx)
      if chunkLen == 0 then
        // Consume optional trailer lines until empty line
        var trailersDone = false
        var trailerCount = 0
        while !trailersDone do
          readLine(in, MaxHeaderLineBytes) match
            case None | Some("") => trailersDone = true
            case Some(_) =>
              trailerCount += 1
              if trailerCount > MaxHeaderLines then return Left(WebhookErrorCategory.Http5xx)
        done = true
      else
        if tot.toLong + chunkLen.toLong > maxBytes.toLong then return Left(WebhookErrorCategory.Http5xx)
        readExactBytes(in, chunkLen) match
          case Left(err) => return Left(err)
          case Right(chunk) =>
            out.write(chunk)
            tot += chunkLen
            // Consume trailing CRLF after chunk payload
            val crlf = readLine(in, 4)
            if !crlf.contains("") then return Left(WebhookErrorCategory.Http5xx)
    Right(out.toByteArray)
