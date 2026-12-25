package kevinlee.xmas.gen

import cats.data.NonEmptyList
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

import java.io.ByteArrayInputStream
import java.nio.file.{Files, Path, Paths}
import javax.imageio.ImageIO

object IndexHtmlSpec extends Properties {

  override def tests: List[Test] = List(
    example("the page has the place of the app, and the loading screen after it", wholePage),
    example("the page of a gift is the first page with no address of its own, and asks not to be listed", giftPage),
    example("the page of a gift removes the query from its address before the Google tag loads", giftAnalytics),
    example("the picture of a shared link is in the published files, with the type and the size in the tags", picture),
    example("with no analytics, the page has no Google tag", noAnalytics),
    example("with analytics, the head has the Google tag before the app starts", withAnalytics),
    example("escape changes the characters that have a meaning in HTML", escapes),
  )

  def wholePage: Result =
    IndexHtml.render(none[Analytics]) ==== List(
      """<!doctype html><html lang="en"><head>""",
      """<meta charset="UTF-8">""",
      """<meta name="viewport" content="width=device-width, initial-scale=1.0, viewport-fit=cover">""",
      """<title>Send a Christmas message</title>""",
      """<meta name="description" content="Send a Christmas message in a gift box under the tree. Share it with a link or a QR code.">""",
      """<meta name="theme-color" content="#0b0604">""",
      """<meta property="og:title" content="A Christmas message is waiting under the tree">""",
      """<meta property="og:description" content="Open the gift box in the Christmas living room to read the message.">""",
      """<meta property="og:type" content="website">""",
      """<meta property="og:url" content="https://xmas.kevinly.dev/">""",
      """<meta property="og:image" content="https://xmas.kevinly.dev/assets/link-preview.jpg">""",
      """<meta property="og:image:type" content="image/jpeg">""",
      """<meta property="og:image:width" content="1200">""",
      """<meta property="og:image:height" content="630">""",
      """<meta property="og:image:alt" content="A red gift box with the tag “For you” under a Christmas tree with lights, next to a fireplace">""",
      """<meta name="twitter:card" content="summary_large_image">""",
      """<link rel="icon" href="/favicon.svg" type="image/svg+xml">""",
      """<link rel="stylesheet" href="/static/styles/main.css">""",
      """</head><body>""",
      """<div id="app"></div>""",
      """<div id="loading" class="wait" role="status">""",
      """<div class="wait-snow"></div>""" * 3,
      """<div class="wait-tree" aria-hidden="true"><span class="wait-star"></span>""",
      """<span class="wait-light"></span>""" * 12,
      "</div>",
      """<p id="loading-title" class="wait-title">Please wait</p>""",
      """<p id="loading-note" class="wait-note">The Christmas room is loading…</p>""",
      "</div>",
      """<script type="module" src="/main.js"></script>""",
      "</body></html>\n",
    ).mkString

  def giftPage: Result = {
    val first = """<meta property="og:url" content="https://xmas.kevinly.dev/">"""
    val own   = """<meta name="referrer" content="strict-origin">""" + s"<script>${IndexHtml.GiftScript}</script>"
    val html  = IndexHtml.renderGift(none[Analytics])
    Result.all(
      List(
        html.replace(own, first) ==== IndexHtml.render(none[Analytics]),
        Result.assert(IndexHtml.GiftScript.contains("noindex")),
      ) ++ List("og:url", "canonical").map(part => Result.assert(!html.contains(part)).log(part))
    )
  }

  def giftAnalytics: Result = {
    val analytics = Analytics(NonEmptyList.of(Analytics.MeasurementId("G-ABC123")))
    val html      = IndexHtml.renderGift(analytics.some)
    // The script that removes the query from the address must run before the Google tag can read the address.
    val removes   = html.indexOf("history.replaceState")
    Result.all(
      List(
        Result.assert(removes > 0 && removes < html.indexOf(analytics.loaderSrc)).log(html),
        Result.assert(html.contains(s"<script>${analytics.configScript}</script>")).log(html),
      )
    )
  }

  /** The folder that Vite copies to the site. The tests run in the root folder of the repository. */
  private val published: Path = Paths.get("static", "public")

  /** A message app loads the picture before it shows the preview, so the file stays small. */
  private val MaxPictureBytes: Int = 300 * 1024

  def picture: Result = {
    val bytes  = Files.readAllBytes(published.resolve(IndexHtml.SocialPicture.path))
    val reader = ImageIO.getImageReadersByMIMEType(IndexHtml.SocialPicture.mimeType).next()
    reader.setInput(ImageIO.createImageInputStream(new ByteArrayInputStream(bytes)))
    Result.all(
      List(
        reader.getWidth(0) ==== IndexHtml.SocialPicture.width,
        reader.getHeight(0) ==== IndexHtml.SocialPicture.height,
        Result.assert(bytes.length <= MaxPictureBytes).log(s"${bytes.length} bytes"),
      )
    )
  }

  def noAnalytics: Result = {
    val html = IndexHtml.render(none[Analytics])
    Result.all(
      List("googletagmanager", "gtag(", "dataLayer").map(part => Result.assert(!html.contains(part)).log(part))
    )
  }

  def withAnalytics: Result = {
    val analytics = Analytics(NonEmptyList.of(Analytics.MeasurementId("G-ABC123"), Analytics.MeasurementId("G-XYZ789")))
    val html      = IndexHtml.render(analytics.some)
    val tag       =
      """<script async="" src="https://www.googletagmanager.com/gtag/js?id=G-ABC123"></script>""" +
        s"<script>${analytics.configScript}</script>"
    Result.all(
      List(
        Result.assert(html.contains(tag)).log(html),
        Result.assert(html.indexOf(tag) < html.indexOf("</head>")).log("the tag is in the head"),
        // Nothing else of the page changes.
        html.replace(tag, "") ==== IndexHtml.render(none[Analytics]),
      )
    )
  }

  def escapes: Result = HtmlText.escape("""<a href="x">'&'</a>""") ====
    "&lt;a href=&quot;x&quot;&gt;&#39;&amp;&#39;&lt;/a&gt;"
}
