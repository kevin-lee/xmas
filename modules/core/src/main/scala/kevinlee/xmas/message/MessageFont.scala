package kevinlee.xmas.message

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.xmas.i18n.Language
import kevinlee.xmas.model.{Graphemes, PersonName}

/** The font of the Latin, Greek and Cyrillic letters. The whole message has one of them, because a word with letters of
  * 2 fonts looks wrong.
  */
enum AlphabetFont derives Eq, Show {

  /** The marker font of the site. It has the basic Latin letters. */
  case Marker

  /** A font that also has the other Latin letters, and the Cyrillic and the Greek ones. */
  case Playful
}

/** The font of the Japanese and Chinese characters. The same character can have another shape in another language. These
  * fonts are large, so the page loads their style sheets only for a message that needs them.
  */
enum HanFont derives Eq, Show {
  case Japanese

  /** Taiwan and Hong Kong, where the comma and the full stop are in the middle. */
  case Traditional

  /** China, where the comma and the full stop are at the bottom. */
  case Simplified
}

/** The hand-written fonts of a message. The other scripts, for example Korean and Thai, have their own fonts, which are
  * always there.
  */
final case class MessageFont(alphabet: AlphabetFont, han: Option[HanFont]) derives Eq, Show

object MessageFont {

  /** The font for basic Latin letters, and for each script with its own font. */
  val Default: MessageFont = MessageFont(AlphabetFont.Marker, none[HanFont])

  /** The fonts of the other scripts, with the parts of Unicode that have their letters. `font-scripts.css` has the same
    * parts, and `FontStylesSpec` compares them.
    */
  val ScriptFonts: List[(String, List[Range])] = List(
    "Gaegu"               -> List(0x1100 to 0x11ff, 0x3130 to 0x318f, 0xac00 to 0xd7a3),
    "Playpen Sans Deva"   -> List(0x0900 to 0x0963, 0x0966 to 0x097f),
    "Playpen Sans Arabic" -> List(
      0x0600 to 0x06ff,
      0x0750 to 0x077f,
      0x0870 to 0x08ff,
      0xfb50 to 0xfdff,
      0xfe70 to 0xfefc
    ),
    "Playpen Sans Hebrew" -> List(0x0590 to 0x05ff, 0xfb1d to 0xfb4f),
    "Kavivanar"           -> List(0x0b80 to 0x0bff),
    "Lakki Reddy"         -> List(0x0c00 to 0x0c7f),
    "Chilanka"            -> List(0x0d00 to 0x0d7f),
    "Noto Serif Bengali"  -> List(0x0980 to 0x09ff),
    "Noto Serif Kannada"  -> List(0x0c80 to 0x0cff),
    "Noto Serif Gujarati" -> List(0x0a80 to 0x0aff),
    // The marks at the end of a sentence (U+0964 and U+0965) are the same in Hindi, Bengali and Gurmukhi. They come from
    // this font, because it is the smallest one.
    "Noto Serif Gurmukhi" -> List(0x0964 to 0x0965, 0x0a00 to 0x0a7f),
    "Noto Serif Sinhala"  -> List(0x0d80 to 0x0dff),
    "Playpen Sans Thai"   -> List(0x0e00 to 0x0e7f),
    "Noto Serif Georgian" -> List(0x10a0 to 0x10ff, 0x1c90 to 0x1cbf, 0x2d00 to 0x2d2f),
    "Noto Serif Armenian" -> List(0x0530 to 0x058f, 0xfb13 to 0xfb17),
    "Noto Serif Lao"      -> List(0x0e80 to 0x0eff),
    "Noto Serif Khmer"    -> List(0x1780 to 0x17ff, 0x19e0 to 0x19ff),
    "Padauk"              -> List(0x1000 to 0x109f, 0xa92e to 0xa92e, 0xa9e0 to 0xa9fe, 0xaa60 to 0xaa7f),
  )

  /** The letters after the basic Latin ones that the marker font has too. */
  private val AlsoInMarker: String = "ıŒœ"

  /** The parts of Unicode with the letters that only [[AlphabetFont.Playful]] has: Latin, Greek and Cyrillic. */
  private val PlayfulRanges: List[Range] = List(0x0100 to 0x02ff, 0x0370 to 0x052f, 0x1e00 to 0x1fff)

  /** The Japanese letters that are not Chinese characters. */
  private val KanaRanges: List[Range] = List(0x3040 to 0x30ff, 0x31f0 to 0x31ff, 0xff66 to 0xff9f)

  /** The Chinese characters, and the marks that Japanese and Chinese use. */
  private val HanRanges: List[Range] =
    List(0x2e80 to 0x303f, 0x3400 to 0x4dbf, 0x4e00 to 0x9fff, 0xf900 to 0xfaff, 0xff00 to 0xff65, 0x20000 to 0x3ffff)

  private def hasIn(codes: List[Int], ranges: List[Range]): Boolean =
    codes.exists(code => ranges.exists(_.contains(code)))

  /** The font for Chinese characters in a language that has them. */
  private def hanOf(language: Language): Option[HanFont] = language.code.split('-').toList match {
    case "ja" :: _ => HanFont.Japanese.some
    case "zh" :: "Hans" :: _ => HanFont.Simplified.some
    case ("zh" | "yue" | "nan") :: _ => HanFont.Traditional.some
    case _ => none[HanFont]
  }

  /** The fonts for a text in `language`. A name can have letters of any other language. */
  def of(language: Language, text: String): MessageFont = {
    val codes        = Graphemes.codePoints(text)
    val needsPlayful = hasIn(codes.filter(code => AlsoInMarker.indexOf(code) < 0), PlayfulRanges)
    val hasKana      = hasIn(codes, KanaRanges)
    val guessed      = if (hasKana) HanFont.Japanese else HanFont.Traditional
    MessageFont(
      if (needsPlayful) AlphabetFont.Playful else AlphabetFont.Marker,
      Option.when(hasKana || hasIn(codes, HanRanges))(hanOf(language).getOrElse(guessed)),
    )
  }

  /** The fonts for a message in `language` with these names. */
  def of(language: Language, names: List[PersonName]): MessageFont = {
    val texts     = language.message
    val greetings = texts.greetings.toList.map(_.text.value)
    val message   = List(texts.christmas, texts.newYear, texts.wish, texts.closing).map(_.plain)
    of(language, (greetings ++ message ++ (texts.signature.value :: names.map(_.value))).mkString)
  }

  extension (font: MessageFont) {

    /** The fonts for the alphabet and for the Chinese characters. */
    private def mainFamilies: List[String] = {
      val alphabet = font.alphabet match {
        case AlphabetFont.Marker => "Gochi Hand"
        case AlphabetFont.Playful => "Playpen Sans"
      }
      // The Korean font has some Japanese letters too, so it comes after these fonts.
      val han      = font.han.toList.flatMap {
        case HanFont.Japanese => List("Klee One", "LXGW WenKai TC")
        case HanFont.Traditional => List("LXGW WenKai TC", "Klee One")
        case HanFont.Simplified => List("Klee Marks", "LXGW WenKai TC", "Klee One")
      }
      alphabet :: han
    }

    /** The names of all fonts, in the order in which the browser looks for a letter. */
    def families: List[String] = mainFamilies ++ ScriptFonts.map { case (family, _) => family }

    /** The names of the fonts that the page must load for `text`. */
    def familiesFor(text: String): List[String] = {
      val codes = Graphemes.codePoints(text)
      mainFamilies ++ ScriptFonts.collect { case (family, ranges) if hasIn(codes, ranges) => family }
    }

    /** The value for the style `font-family` and for a canvas. The last fonts are on some devices. */
    def stack: String =
      (families ++ List("Marker Felt", "Chalkboard SE", "Comic Sans MS"))
        .map("'" + _ + "'")
        .mkString("", ", ", ", cursive")
  }
}
