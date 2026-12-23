package kevinlee.xmas.util

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.i18n.{Languages, SiteLanguage}

/** Tests of the names from `Intl.DisplayNames`, which Node.js has too. */
object LanguageNamesSpec extends Properties {

  override def tests: List[Test] = List(
    example("the English site has the English names of the language files", english),
    example("the Korean site has a Korean name for each language", korean),
  )

  def english: Result = LanguageNames.in(Languages.English).map(named => (named.language.code, named.siteName)) ====
    Languages.all.map(language => (language.code, language.englishName))

  def korean: Result = SiteLanguage.parse("ko").fold(Result.failure) { site =>
    val names = LanguageNames.in(site)
    Result.all(
      List(
        names.map(_.language) ==== Languages.all,
        names.filterNot(_.siteName.exists(letter => letter >= '가' && letter <= '힣')) ==== Nil,
        names.find(_.language.code === "ka").map(_.siteName) ==== "조지아어".some,
      )
    )
  }
}
