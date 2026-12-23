package kevinlee.xmas.message

import cats.derived.*
import cats.{Eq, Show}
import kevinlee.xmas.i18n.Language
import kevinlee.xmas.model.{Graphemes, PersonName}

/** The hand-written font of a message. The whole message has one font, because a word with letters of 2 fonts looks
  * wrong. The Korean, Georgian and Armenian letters have their own fonts in both cases.
  */
enum MessageFont derives Eq, Show {

  /** The marker font of the site. It has the basic Latin letters. */
  case Marker

  /** A font that also has the other Latin letters, and the Cyrillic and the Greek ones. */
  case Playful
}

object MessageFont {

  private val OtherLetters: List[String] = List("Gaegu", "Noto Serif Georgian", "Noto Serif Armenian")

  /** The letters after the basic Latin ones that the marker font has too. */
  private val AlsoInMarker: String = "ıŒœ"

  /** The parts of Unicode with the letters that only [[Playful]] has: Latin, Greek and Cyrillic. */
  private val PlayfulRanges: List[Range] = List(0x0100 to 0x02ff, 0x0370 to 0x052f, 0x1e00 to 0x1fff)

  /** The font for a text. */
  def of(text: String): MessageFont = {
    val needsPlayful = Graphemes
      .codePoints(text)
      .exists(code => PlayfulRanges.exists(_.contains(code)) && AlsoInMarker.indexOf(code) < 0)
    if (needsPlayful) MessageFont.Playful else MessageFont.Marker
  }

  /** The font for a message in `language` with these names. */
  def of(language: Language, names: List[PersonName]): MessageFont = {
    val texts     = language.message
    val greetings = texts.greetings.toList.map(_.text.value)
    val message   = List(texts.christmas, texts.newYear, texts.wish, texts.closing, texts.signature.value)
    of((greetings ++ message ++ names.map(_.value)).mkString)
  }

  extension (font: MessageFont) {

    /** The names of the fonts that the page must load. */
    def families: List[String] = font match {
      case MessageFont.Marker => "Gochi Hand" :: OtherLetters
      case MessageFont.Playful => "Playpen Sans" :: OtherLetters
    }

    /** The value for the style `font-family` and for a canvas. The last fonts are on some devices. */
    def stack: String =
      (families ++ List("Marker Felt", "Chalkboard SE", "Comic Sans MS"))
        .map("'" + _ + "'")
        .mkString("", ", ", ", cursive")
  }
}
