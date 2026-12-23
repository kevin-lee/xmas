package kevinlee.xmas.app

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.i18n.{Languages, SiteLanguage}
import kevinlee.xmas.util.LanguageNames

object LanguageSearchSpec extends Properties {

  override def tests: List[Test] = List(
    example("with nothing typed, the search gives all languages in their order", all),
    property("each language is in the results for each of its names and its code", ownNames),
    example("a part of the native name, the English name or the code finds a language", parts),
    example("upper case, accents and the sign in Oʻzbek do not matter", plain),
    example("the languages with joined letters or from right to left are found by their names", newScripts),
    example("each typed word must fit, in any order", words),
    example("the languages that fit best are first", ranks),
    example("the Korean site also finds the Korean names", korean),
    example("a Korean name fits after each key of the keyboard", koreanKeys),
    example("a search with no result is empty", nothing),
    example("the mark starts at the language of now, and goes to the first result", marks),
    example("the mark moves in the results, and from the last one to the first one", moves),
  )

  private val english: List[NamedLanguage] = LanguageNames.in(Languages.English)

  private def koreanNames: List[NamedLanguage] = SiteLanguage.parse("ko").fold(Nil)(LanguageNames.in)

  private def find(query: String): List[String] = LanguageSearch.find(english, query).map(_.language.code)

  private def findKorean(query: String): List[String] = LanguageSearch.find(koreanNames, query).map(_.language.code)

  def all: Result =
    List("", "  ", "-").map(find) ==== List.fill(3)(Languages.all.map(_.code))

  def newScripts: Result =
    List("हिन्दी", "हिन", "தமிழ்", "עברית", "العربية", "پنجابی", "ਪੰਜਾਬੀ", "සිංහල").map(find(_).headOption) ====
      List("hi", "hi", "ta", "he", "ar", "pa-Arab", "pa-Guru", "si").map(_.some)

  def ownNames: Property =
    for {
      named <- Gen.elementUnsafe(english ++ koreanNames).forAll
    } yield {
      val language = named.language
      val names    = List(language.nativeName, language.englishName, named.siteName, language.code)
      Result.all(
        names.map { name =>
          val found = LanguageSearch.find(List(named), name)
          (found ==== List(named)).log(name)
        }
      )
    }

  def parts: Result = Result.all(
    List(
      find("ქართ") ==== List("ka"),
      find("rgian") ==== List("ka"),
      find("georg") ==== List("ka"),
      find("yue") ==== List("yue-Hant-HK"),
      find("日本") ==== List("ja"),
      // A part in the middle of a name with no spaces.
      find("中文") ==== List("zh-Hans", "zh-Hant-HK", "zh-Hant-TW"),
    )
  )

  def plain: Result = Result.all(
    List(
      find("turkce") ==== List("tr"),
      find("TÜRKÇE") ==== List("tr"),
      find("turkc" + "e" + 0x0327.toChar) ==== List("tr"),
      find("tieng viet") ==== List("vi"),
      find("espanol") ==== List("es"),
      find("azerbaycan") ==== List("az"),
      List("ozbek", "o'zbek", "o’zbek", "oʻzbek").map(find) ==== List.fill(4)(List("uz-Latn")),
      find("РУССКИЙ") ==== List("ru"),
    )
  )

  def words: Result = Result.all(
    List(
      find("portuguese brazil") ==== List("pt-BR"),
      find("brazil portuguese") ==== List("pt-BR"),
      find("chinese hong") ==== List("zh-Hant-HK"),
      find("zh-Hant-TW") ==== List("zh-Hant-TW"),
      find("portuguese japan") ==== Nil,
    )
  )

  def ranks: Result = Result.all(
    List(
      // "Azerbaijani", "Gujarati" and "Punjabi" have "ja" too, and 2 of them are before Japanese in the list.
      find("ja") ==== List("ja", "az", "gu", "pa-Guru", "pa-Arab"),
      find("ko").headOption ==== "ko".some,
      find("thai").headOption ==== "th".some,
      find("lat").headOption ==== "lv".some,
    )
  )

  def korean: Result = Result.all(
    List(
      findKorean("조지아어") ==== List("ka"),
      findKorean("조지아") ==== List("ka"),
      findKorean("georgian") ==== List("ka"),
      findKorean("독일") ==== List("de"),
      find("조지아") ==== Nil,
    )
  )

  /** What the field has after each key while the visitor types 조지아 with a Korean keyboard. */
  def koreanKeys: Result = Result.all(
    List("ㅈ", "조", "좆", "조지", "조징", "조지아").map(typed =>
      Result.assert(findKorean(typed).contains("ka")).log(typed + ": " + findKorean(typed).toString)
    ) ++ List(
      // 과 is typed as 고 and ㅏ, and 닭 ends with 2 letters.
      LanguageSearch.wordsOf("과") ==== List("ㄱㅗㅏ"),
      LanguageSearch.wordsOf("닭") ==== List("ㄷㅏㄹㄱ"),
      LanguageSearch.wordsOf("힣") ==== List("ㅎㅣㅎ"),
      LanguageSearch.wordsOf("가 각") ==== List("ㄱㅏ", "ㄱㅏㄱ"),
    )
  )

  def nothing: Result = List("xyz", "🎄 zzz").map(find) ==== List(Nil, Nil)

  private def code(picker: LanguagePicker): Option[String] = picker.marked.map(_.code)

  def marks: Result = SiteLanguage.parse("ko").map(_.language).fold(Result.failure) { current =>
    val start                                   = LanguagePicker.start(current)
    def searched(query: String): LanguagePicker = start.searched(query, english, current)
    Result.all(
      List(
        start ==== LanguagePicker("", current.some, chosen = false),
        searched("turk") ==== LanguagePicker("turk", Languages.all.find(_.code === "tr"), chosen = false),
        searched("xyz") ==== LanguagePicker("xyz", none, chosen = false),
        searched("turk").searched(" ", english, current) ==== LanguagePicker(" ", current.some, chosen = false),
      )
    )
  }

  def moves: Result = {
    val current = Languages.English.language
    val start   = LanguagePicker.start(current)
    val first   = Languages.all.headOption.map(_.code)
    val last    = Languages.all.lastOption
    val atEnd   = LanguagePicker("", last, chosen = false)
    val five    = start.searched("ja", english, current)
    val none    = start.searched("xyz", english, current)
    Result.all(
      List(
        code(start.moved(1, english)) ==== "et".some,
        code(start.moved(-1, english)) ==== "nl".some,
        code(atEnd.moved(1, english)) ==== first,
        atEnd.moved(1, english).moved(-1, english) ==== atEnd,
        List(1, 4, 5, 6).map(steps => code(five.moved(steps, english))) ====
          List("az".some, "pa-Arab".some, "ja".some, "az".some),
        none.moved(1, english) ==== none,
      )
    )
  }
}
