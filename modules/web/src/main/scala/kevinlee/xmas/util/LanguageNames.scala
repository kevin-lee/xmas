package kevinlee.xmas.util

import cats.syntax.all.*
import kevinlee.xmas.app.NamedLanguage
import kevinlee.xmas.i18n.{Language, Languages, SiteLanguage}

import scala.scalajs.js
import scala.util.Try

/** The names of the languages of a message in the language of the site. The browser knows the names, so no language file
  * has them. For the English site, and when the browser has no name, it is the English name of the language file.
  */
object LanguageNames {

  /** The function of the browser that gives the name of a language code. Without `fallback`, it gives the code back when
    * it does not know the name.
    */
  private def browserNames(site: SiteLanguage): Language => Option[String] =
    Try {
      val options = js.Dynamic.literal(`type` = "language", fallback = "none")
      js.Dynamic.newInstance(js.Dynamic.global.Intl.DisplayNames)(js.Array(site.language.code), options)
    }.fold(
      _ => _ => none[String],
      names =>
        language => Try(names.of(language.code): Any).toOption.collect { case name: String if name.nonEmpty => name },
    )

  private def namesIn(site: SiteLanguage): List[NamedLanguage] = {
    val nameOf: Language => Option[String] =
      if (site === Languages.English) _ => none[String] else browserNames(site)
    Languages.all.map(language => NamedLanguage(language, nameOf(language).getOrElse(language.englishName)))
  }

  private lazy val bySite: Map[String, List[NamedLanguage]] =
    Languages.sites.map(site => site.language.code -> namesIn(site)).toMap

  /** The languages of a message, in the order of the list. */
  def in(site: SiteLanguage): List[NamedLanguage] = bySite.getOrElse(site.language.code, namesIn(site))
}
