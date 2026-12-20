package ironmcp
package auth

import cats.effect.Async
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import org.http4s.{Header, Headers, Response, Status}
import org.typelevel.ci.CIString

import java.io.{ByteArrayOutputStream, IOException, InputStream}
import java.net.{ConnectException, InetAddress, InetSocketAddress, Proxy, Socket, SocketAddress, URI}
import java.util.Collections
import javax.net.ssl.{HttpsURLConnection, SNIHostName, SSLContext, SSLSocket, SSLSocketFactory}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

/** One HTTPS `GET` to addresses that were already checked.
  *
  * An ordinary HTTP client resolves the host again when it connects, so a
  * hostile DNS server can pass an SSRF check with a public address and then
  * answer with a private one (DNS rebinding). Here the socket can only connect
  * to the addresses given, while SNI, certificate verification and `Host` use
  * the URL's hostname. Redirects are not followed and no proxy is used.
  */
private[auth] object PinnedHttps:

  private val ConnectTimeout: FiniteDuration = 5.seconds
  private val ReadTimeout: FiniteDuration    = 10.seconds
  private val TotalTimeout: FiniteDuration   = 30.seconds

  /** @param addresses tried in order while the connection is refused
    * @param maxBytes  at most this many body bytes are read, and one more, so
    *                  the caller can tell that the body was longer
    */
  def get[F[_]](uri: URI, accept: String, addresses: List[InetAddress], maxBytes: Int, ssl: Option[SSLContext] = None)(using
      F: Async[F]
  ): F[Response[F]] =
    def attempt(remaining: List[InetAddress]): F[Response[F]] = remaining match
      case Nil => F.raiseError(new ConnectException(s"no address to connect to for '${uri.getHost}'"))
      case address :: rest =>
        single(uri, accept, address, maxBytes, ssl).recoverWith {
          case _: ConnectException if rest.nonEmpty => attempt(rest)
        }
    attempt(addresses).timeout(TotalTimeout)

  private def single[F[_]](uri: URI, accept: String, address: InetAddress, maxBytes: Int, ssl: Option[SSLContext])(using
      F: Async[F]
  ): F[Response[F]] =
    F.delay(new PinnedFactory(address, uri.getHost, ssl.getOrElse(SSLContext.getDefault).getSocketFactory)).flatMap { factory =>
      // A blocked read ignores interruption; closing the socket ends it.
      F.cancelable(F.blocking(exchange[F](uri, accept, factory, maxBytes)), F.blocking(factory.close()))
        .guarantee(F.blocking(factory.close()))
    }

  private def exchange[F[_]](uri: URI, accept: String, factory: PinnedFactory, maxBytes: Int): Response[F] =
    uri.toURL.openConnection(Proxy.NO_PROXY) match
      case connection: HttpsURLConnection =>
        connection.setSSLSocketFactory(factory)
        connection.setInstanceFollowRedirects(false)
        connection.setUseCaches(false)
        connection.setConnectTimeout(ConnectTimeout.toMillis.toInt)
        connection.setReadTimeout(ReadTimeout.toMillis.toInt)
        connection.setRequestProperty("Accept", accept)
        connection.setRequestProperty("Connection", "close")
        val status = Status.fromInt(connection.getResponseCode).fold(throw _, identity)
        val headers = connection.getHeaderFields.asScala.toList.flatMap { (name, values) =>
          // The status line is listed under a null name.
          Option(name).toList.flatMap(n => values.asScala.toList.map(v => Header.Raw(CIString(n), v)))
        }
        val body = if status == Status.Ok then read(connection.getInputStream, maxBytes) else Array.emptyByteArray
        Response[F](status, headers = Headers(headers), body = Stream.chunk(Chunk.array(body)))
      case _ => throw new IOException("not an https URL")

  private def read(in: InputStream, maxBytes: Int): Array[Byte] =
    val out    = new ByteArrayOutputStream()
    val buffer = new Array[Byte](8192)
    var n      = 0
    while n >= 0 && out.size <= maxBytes do
      n = in.read(buffer, 0, math.min(buffer.length.toLong, maxBytes.toLong + 1 - out.size).toInt)
      if n > 0 then out.write(buffer, 0, n)
    out.toByteArray

  /** Ignores the address it is asked to connect to, and keeps the port. */
  private final class PinnedSocket(address: InetAddress) extends Socket:
    override def connect(endpoint: SocketAddress): Unit = connect(endpoint, 0)
    override def connect(endpoint: SocketAddress, timeout: Int): Unit = endpoint match
      case inet: InetSocketAddress => super.connect(new InetSocketAddress(address, inet.getPort), timeout)
      case other                   => throw new IOException(s"unsupported address: $other")

  /** Gives `HttpsURLConnection` a plain pinned socket to connect, then layers TLS
    * over it. Every other way to open a socket is refused: the JDK falls back
    * to them, and they would resolve the host again.
    */
  private final class PinnedFactory(address: InetAddress, hostname: String, tls: SSLSocketFactory) extends SSLSocketFactory:
    @volatile private var opened: List[Socket] = Nil

    def close(): Unit = opened.foreach(_.close())

    override def createSocket(): Socket =
      val socket = new PinnedSocket(address)
      opened = socket :: opened
      socket

    override def createSocket(socket: Socket, host: String, port: Int, autoClose: Boolean): Socket =
      tls.createSocket(socket, hostname, port, autoClose) match
        case secure: SSLSocket =>
          val parameters = secure.getSSLParameters
          parameters.setEndpointIdentificationAlgorithm("HTTPS")
          parameters.setServerNames(Collections.singletonList(new SNIHostName(hostname)))
          secure.setSSLParameters(parameters)
          secure
        case _ => throw new IOException("the TLS factory did not make an SSLSocket")

    override def getDefaultCipherSuites: Array[String]   = tls.getDefaultCipherSuites
    override def getSupportedCipherSuites: Array[String] = tls.getSupportedCipherSuites

    private def refused: Socket = throw new IOException("only pinned connections are allowed")
    override def createSocket(host: String, port: Int): Socket                                                         = refused
    override def createSocket(host: String, port: Int, localHost: InetAddress, localPort: Int): Socket                 = refused
    override def createSocket(host: InetAddress, port: Int): Socket                                                    = refused
    override def createSocket(host: InetAddress, port: Int, localAddress: InetAddress, localPort: Int): Socket         = refused
