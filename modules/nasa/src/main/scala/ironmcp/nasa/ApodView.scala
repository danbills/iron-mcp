package ironmcp
package nasa

import cats.ApplicativeThrow
import io.github.iltotore.iron.*
import io.github.iltotore.iron.autoRefine
import ironmcp.apps.*

/** The APOD View: the picture inline, with its title, date, credit and
  * explanation, and buttons for the day before and after (`get_apod` again,
  * called through the host).
  *
  * The page is hand-written HTML and JavaScript (`nasa/apod.html`), a few KB,
  * speaking the Apps protocol directly. The sandbox blocks the network unless
  * the View asks, so its CSP names where APOD's media live: images on
  * apod.nasa.gov, and YouTube or Vimeo players on the days it is a video.
  */
object ApodView:

  val Uri: UiUri = "ui://nasa/apod.html"

  val Csp: UiCsp = UiCsp(
    resourceDomains = Some(List("https://apod.nasa.gov", "https://img.youtube.com", "https://i.ytimg.com", "https://i.vimeocdn.com")),
    frameDomains = Some(List("https://www.youtube.com", "https://www.youtube-nocookie.com", "https://player.vimeo.com"))
  )

  def resources[F[_]: ApplicativeThrow]: UiResources[F] =
    UiResources.of[F](
      UiResource(Uri, "Astronomy Picture of the Day", html,
        description = Some("NASA's Astronomy Picture of the Day, shown inline."),
        meta = UiResourceMeta(csp = Some(Csp), prefersBorder = Some(false)))
    )

  lazy val html: String =
    Option(getClass.getResourceAsStream("/nasa/apod.html")).fold(
      "<!DOCTYPE html><html><body><p>This server was built without its View (nasa/apod.html).</p></body></html>"
    ) { in =>
      try new String(in.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
      finally in.close()
    }
