package kevinlee.xmas.util

import cats.effect.IO
import kevinlee.xmas.i18n.SiteLanguage
import kevinlee.xmas.site.Site
import org.scalajs.dom

import scala.scalajs.js
import scala.util.Try

/** The language of the site for this visitor. The browser keeps the choice of the visitor. */
object LanguageService {

  private val Key: String = "xmas.language"

  /** The languages of the browser, the preferred one first. */
  private def browserLanguages(): List[String] = {
    val navigator = js.Dynamic.global.navigator
    (navigator.languages: Any) match {
      case languages: js.Array[?] => languages.toList.map(_.toString)
      case _ => List(navigator.language.toString)
    }
  }

  /** The language that the visitor chose, or the one of the browser. The first page needs it, so it is not an `IO`.
    * Storage can be off in a browser, and then there is no choice.
    */
  def siteLanguage(): SiteLanguage = {
    val stored = Try(Option(dom.window.localStorage.getItem(Key))).toOption.flatten
    SiteLanguage.choose(stored, browserLanguages())
  }

  def store(site: SiteLanguage): IO[Unit] = Browser.write(Key, site.language.code)

  /** A screen reader needs the language of the page. The loading screen is not a part of the application. */
  def show(site: SiteLanguage): IO[Unit] = IO {
    def write(id: String, text: String): Unit =
      Option(dom.document.getElementById(id)).foreach(_.textContent = text)
    dom.document.documentElement.setAttribute("lang", site.language.code)
    write(Site.LoadingTitleId, site.texts.page.loadingTitle)
    write(Site.LoadingNoteId, site.texts.page.loadingNote)
  }
}
