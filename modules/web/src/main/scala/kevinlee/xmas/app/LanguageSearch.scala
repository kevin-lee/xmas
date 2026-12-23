package kevinlee.xmas.app

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.xmas.i18n.Language
import kevinlee.xmas.model.Graphemes

import scala.scalajs.js.JSStringOps.*
import scala.scalajs.js.UnicodeNormalizationForm

/** A language with its name in the language of the site, for example `조지아어` for Georgian on the Korean site. */
final case class NamedLanguage(language: Language, siteName: String) derives Eq, Show

/** Finds languages by a part of a name. */
object LanguageSearch {

  /** The letters that a keyboard types in more than one step, as the steps. The first letter of a Korean syllable has the
    * index of its code from U+1100, the vowel from U+1161 and the last letter from U+11A8.
    */
  private val FirstLetters: List[String] = "ㄱ ㄲ ㄴ ㄷ ㄸ ㄹ ㅁ ㅂ ㅃ ㅅ ㅆ ㅇ ㅈ ㅉ ㅊ ㅋ ㅌ ㅍ ㅎ".split(' ').toList
  private val Vowels: List[String]       = "ㅏ ㅐ ㅑ ㅒ ㅓ ㅔ ㅕ ㅖ ㅗ ㅗㅏ ㅗㅐ ㅗㅣ ㅛ ㅜ ㅜㅓ ㅜㅔ ㅜㅣ ㅠ ㅡ ㅡㅣ ㅣ".split(' ').toList
  private val LastLetters: List[String]  =
    "ㄱ ㄲ ㄱㅅ ㄴ ㄴㅈ ㄴㅎ ㄷ ㄹ ㄹㄱ ㄹㅁ ㄹㅂ ㄹㅅ ㄹㅌ ㄹㅍ ㄹㅎ ㅁ ㅂ ㅂㅅ ㅅ ㅆ ㅇ ㅈ ㅊ ㅋ ㅌ ㅍ ㅎ".split(' ').toList

  private val KoreanLetters: Map[Int, String] =
    List(0x1100 -> FirstLetters, 0x1161 -> Vowels, 0x11a8 -> LastLetters).flatMap {
      case (start, letters) => letters.zipWithIndex.map { case (letter, index) => (start + index) -> letter }
    }.toMap

  /** The letters that Unicode does not split into a basic letter and an accent. */
  private val PlainLetters: Map[Int, String] =
    Map('ə' -> "e", 'ı' -> "i", 'ł' -> "l", 'ø' -> "o", 'đ' -> "d", 'ß' -> "ss", 'æ' -> "ae").map {
      case (letter, plain) => letter.toInt -> plain
    }

  /** The signs inside a word that people type in different ways or leave out, for example in `Oʻzbek`. */
  private val Apostrophes: Set[Int] = Set('\'', '‘', '’', 'ʻ', 'ʼ', '`').map(_.toInt)

  private def isMark(code: Int): Boolean = {
    val kind = Character.getType(code)
    kind === Character.NON_SPACING_MARK.toInt ||
    kind === Character.COMBINING_SPACING_MARK.toInt ||
    kind === Character.ENCLOSING_MARK.toInt
  }

  /** The words of a text with no upper case and no accents. A Korean syllable is its letters, so that a name still
    * matches while the visitor types a syllable: `좆` is on the way from `조` to `조지`.
    */
  private[app] def wordsOf(text: String): List[String] =
    Graphemes
      .codePoints(text.toLowerCase.normalize(UnicodeNormalizationForm.NFD))
      .filterNot(code => isMark(code) || Apostrophes.contains(code))
      .map { code =>
        KoreanLetters
          .get(code)
          .orElse(PlainLetters.get(code))
          .getOrElse(if (Character.isLetterOrDigit(code)) Graphemes.textOf(List(code)) else " ")
      }
      .mkString
      .split(' ')
      .toList
      .filter(_.nonEmpty)

  /** How well a typed word fits: 0 for a whole word, 1 for the start of a word, and 2 for any other part. */
  private def rankOf(words: List[String], typed: String): Option[Int] =
    if (words.contains(typed)) 0.some
    else if (words.exists(_.startsWith(typed))) 1.some
    else Option.when(words.exists(_.contains(typed)))(2)

  private def namesOf(named: NamedLanguage): List[String] =
    List(named.language.nativeName, named.language.englishName, named.siteName, named.language.code)

  /** The languages that have each typed word in a name or in the code. The ones that fit best are first, and the others
    * keep their order. With nothing typed, these are all languages.
    */
  def find(languages: List[NamedLanguage], query: String): List[NamedLanguage] = {
    val typed = wordsOf(query)
    languages
      .flatMap { named =>
        val words = namesOf(named).flatMap(wordsOf)
        typed.traverse(rankOf(words, _)).map(ranks => (ranks.maximumOption.getOrElse(0), named))
      }
      .sortBy { case (rank, _) => rank }
      .map { case (_, named) => named }
  }
}

/** The pop-up with the languages of a message. `marked` is the language that Enter chooses. It is empty when the search
  * finds nothing. `chosen` is true after the sender chose a language, while the browser closes the pop-up.
  */
final case class LanguagePicker(query: String, marked: Option[Language], chosen: Boolean) derives Eq, Show

object LanguagePicker {

  /** The pop-up when it opens, with the mark on the language of now. */
  def start(current: Language): LanguagePicker = LanguagePicker("", current.some, chosen = false)

  extension (picker: LanguagePicker) {

    def found(languages: List[NamedLanguage]): List[NamedLanguage] = LanguageSearch.find(languages, picker.query)

    /** The mark goes to the first result, or back to the language of now when the search is empty again. */
    def searched(query: String, languages: List[NamedLanguage], current: Language): LanguagePicker =
      if (query.trim.isEmpty) picker.copy(query = query, marked = current.some)
      else picker.copy(query = query, marked = LanguageSearch.find(languages, query).headOption.map(_.language))

    /** Moves the mark. After the last language comes the first one. */
    def moved(steps: Int, languages: List[NamedLanguage]): LanguagePicker = {
      val results = picker.found(languages).map(_.language)
      val index   = picker.marked.fold(-1)(results.indexOf(_))
      if (results.isEmpty) picker
      else picker.copy(marked = results.lift(Math.floorMod(index + steps, results.length)))
    }
  }
}
