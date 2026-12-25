package kevinlee.xmas.gen

import kevinlee.xmas.i18n.{Languages, SiteTexts}
import kevinlee.xmas.model.Route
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
  val SocialTitle: String       = "A Christmas message is waiting under the tree"
  val SocialDescription: String = "Open the gift box in the Christmas living room to read the message."

  /** The picture that a message app shows for a shared link. It is the same for each link, because the page is
    * the same file for each gift. `path` is its place in `static/public`, and also on the site.
    */
  object SocialPicture {
    val path: String     = "assets/link-preview.jpg"
    val mimeType: String = "image/jpeg"
    val width: Int       = 1200
    val height: Int      = 630
    val alt: String      =
      "A red gift box with the tag “For you” under a Christmas tree with lights, next to a fireplace"
  }

  /** The page is the same file for each visitor, so its texts are in English. The application changes them later. */
  private val texts: SiteTexts = Languages.English.texts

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

  /** The loading screen: a tree with lights, in falling snow. It shows until the application hides it. */
  private def loading: Html[Nothing] =
    div(id := Site.LoadingId, cls := "wait", attribute("role", "status"))(
      List.fill(Site.SnowLayers)(div(cls := "wait-snow")()) ++ List(
        div(cls := "wait-tree", attribute("aria-hidden", "true"))(
          span(cls := "wait-star")() :: List.fill(Site.TreeLights)(span(cls := "wait-light")())
        ),
        p(id := Site.LoadingTitleId, cls := "wait-title")(escaped(texts.page.loadingTitle)),
        p(id := Site.LoadingNoteId, cls := "wait-note")(escaped(texts.page.loadingNote)),
      )
    )

  /** Moves the query of the address after `#` when `condition` is true, because the query can have the names. The Google
    * tag sends its own first page view and other events with the address and the query, so this must run before that tag
    * loads. `Route.parse` reads the moved query.
    *
    * It does not hide the names from the Google tag. The tag can read the part after `#` too, and sends it when an event
    * has a full address, for example the address of a form or of a link. So no form and no link of the site may have
    * the address of a gift.
    */
  private def moveQueryWhen(condition: String): String =
    s"""if ($condition) {
       |  const hash = location.hash.startsWith("#/") ? location.hash : "#" + location.search;
       |  history.replaceState(null, "", location.pathname + hash);
       |}""".stripMargin

  /** The regular expression for a query with a gift. An app can change `&` to `&amp;`, so `;` can be before the name. */
  val GiftQuery: String = s"[?&;]${Route.GiftParameter}="

  /** The script of the first page. The site makes no link to the first page with a gift in the query, but such a link
    * opens the gift. Other queries stay, because Google Analytics reads `utm_source` and similar parameters.
    */
  val FirstPageScript: String = moveQueryWhen(s"/$GiftQuery/.test(location.search)")

  /** The script of the page of a gift. An app that makes a preview does not run it, so it does not change the preview.
    *
    * First, it moves each query. Then it asks search engines not to list the gift, because its address and its title can
    * have names.
    */
  val GiftScript: String =
    s"""${moveQueryWhen("location.search")}
       |const robots = document.createElement("meta");
       |robots.name = "robots";
       |robots.content = "noindex";
       |document.head.append(robots);""".stripMargin

  /** What the first page and the page of a gift do not have in common. */
  private def page(own: List[Html[Nothing]], google: List[Html[Nothing]]): Html[Nothing] =
    html(lang := Languages.English.language.code)(
      head(
        List(
          meta(charset := "UTF-8"),
          metaName("viewport", "width=device-width, initial-scale=1.0, viewport-fit=cover"),
          title(escaped(texts.form.title)),
          metaName("description", Description),
          metaName("theme-color", "#0b0604"),
          metaProperty("og:title", SocialTitle),
          metaProperty("og:description", SocialDescription),
          metaProperty("og:type", "website"),
        ) ++ own ++ List(
          metaProperty("og:image", Site.Url + SocialPicture.path),
          metaProperty("og:image:type", SocialPicture.mimeType),
          metaProperty("og:image:width", SocialPicture.width.toString),
          metaProperty("og:image:height", SocialPicture.height.toString),
          metaProperty("og:image:alt", SocialPicture.alt),
          // Without it, X shows only a small picture next to the text.
          metaName("twitter:card", "summary_large_image"),
        ) ++ google ++ List(
          link(rel := "icon", href := "/favicon.svg", tpe := "image/svg+xml"),
          link(rel := "stylesheet", href := "/static/styles/main.css"),
        )
      ),
      body(
        div(id := "app")(),
        loading,
        script(tpe := "module", src := "/main.js")(),
      ),
    )

  private def textOf(html: Html[Nothing]): String =
    "<!doctype html>" + HtmlText.withoutVoidEndTags(html.render) + "\n"

  /** The first page, with the Google tag when `analytics` has IDs. */
  def render(analytics: Option[Analytics]): String =
    textOf(
      page(
        List(metaProperty("og:url", Site.Url), raw("script")(FirstPageScript)),
        analytics.toList.flatMap(googleTag),
      )
    )

  /** The page that the links of `GiftAddress.InQuery` open. It has no `og:url`: the page is the same file for each
    * gift, so the tag could only have the address of 1 page, and the preview of each gift would open that page. No other
    * site gets the query of its address.
    */
  def renderGift(analytics: Option[Analytics]): String =
    textOf(
      page(
        List(metaName("referrer", "strict-origin"), raw("script")(GiftScript)),
        analytics.toList.flatMap(googleTag),
      )
    )
}
