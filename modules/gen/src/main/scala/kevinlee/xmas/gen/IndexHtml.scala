package kevinlee.xmas.gen

import kevinlee.xmas.site.Site
import tyrian.*
import tyrian.Html.*

/** Renders `index.html` with the HTML tags of Tyrian.
  *
  * The JVM renderer of Tyrian does not escape text or attribute values, so each value goes through
  * [[HtmlText.escape]]. It also writes an end tag for void elements, which [[HtmlText.withoutVoidEndTags]] removes.
  * Vite changes the addresses that start with `/` to the base of the site.
  */
object IndexHtml {

  val Description: String =
    "Send a Christmas message in a gift box under the tree. Share it with a link or a QR code."

  /** What a message app shows for a shared link. */
  val SocialTitle: String       = "A Christmas gift is waiting under the tree"
  val SocialDescription: String = "Open the gift box in the Christmas living room to read the message."

  /** What shows until the web app starts. */
  val Loading: String = "Lighting the tree…"

  private def escaped(value: String): Elem[Nothing] = text(HtmlText.escape(value))

  private def metaName(key: String, value: String): Html[Nothing] =
    meta(name := key, content := HtmlText.escape(value))

  private def metaProperty(key: String, value: String): Html[Nothing] =
    meta(attribute("property", key), content := HtmlText.escape(value))

  /** The Google tag: the library, loaded with `async`, and the script that configures each ID. The config is before
    * the script of the app, so that `gtag` exists when the app sends the first page view.
    */
  private def googleTag(analytics: Analytics): List[Html[Nothing]] =
    List(
      script(attribute("async", ""), src := HtmlText.escape(analytics.loaderSrc))(),
      raw("script")(analytics.configScript),
    )

  private def page(analytics: Option[Analytics]): Html[Nothing] =
    html(lang := "en")(
      head(
        List(
          meta(charset := "UTF-8"),
          metaName("viewport", "width=device-width, initial-scale=1.0, viewport-fit=cover"),
          title(escaped(Site.Title)),
          metaName("description", Description),
          metaName("theme-color", "#0b0604"),
          metaProperty("og:title", SocialTitle),
          metaProperty("og:description", SocialDescription),
          metaProperty("og:type", "website"),
          metaProperty("og:url", Site.Url),
        ) ++ analytics.toList.flatMap(googleTag) ++ List(
          link(rel := "icon", href := "/favicon.svg", tpe := "image/svg+xml"),
          link(rel := "stylesheet", href := "/static/styles/main.css"),
        )
      ),
      body(
        div(id := "app")(div(cls := "wait", attribute("role", "status"))(escaped(Loading))),
        script(tpe := "module", src := "/main.js")(),
      ),
    )

  /** The page, with the Google tag when `analytics` has IDs. */
  def render(analytics: Option[Analytics]): String =
    "<!doctype html>" + HtmlText.withoutVoidEndTags(page(analytics).render) + "\n"
}
