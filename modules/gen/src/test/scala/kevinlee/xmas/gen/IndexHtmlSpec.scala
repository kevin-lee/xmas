package kevinlee.xmas.gen

import cats.data.NonEmptyList
import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object IndexHtmlSpec extends Properties {

  override def tests: List[Test] = List(
    example("the page has the place of the app, and the loading screen after it", wholePage),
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
      """<meta property="og:title" content="A Christmas gift is waiting under the tree">""",
      """<meta property="og:description" content="Open the gift box in the Christmas living room to read the message.">""",
      """<meta property="og:type" content="website">""",
      """<meta property="og:url" content="https://xmas.kevinly.dev/">""",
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
