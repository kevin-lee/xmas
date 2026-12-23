package kevinlee.xmas.message

import cats.syntax.all.*
import kevinlee.xmas.model.Graphemes

/** Splits a text into the smallest pieces that can move alone and still look right.
  *
  * In most languages a piece is 1 character. In the South Asian scripts, letters with no vowel between them make 1 shape,
  * so they are 1 piece. Arabic letters join, so a piece ends only after a letter that does not join the next one. In
  * Devanagari, Bengali and Gurmukhi, a line above the letters goes through the word. The dark edge of a letter would cut the
  * line of the letter before it, so the whole word is 1 piece.
  */
object LetterPieces {

  /** The signs that take the vowel of a letter away: in Devanagari, Bengali, Gurmukhi, Gujarati, Oriya, Telugu, Kannada,
    * Malayalam and Sinhala. The next letter then joins. The one of Tamil is not here, because it is a dot above the letter.
    */
  private val Joining: Set[Int] = Set(0x094d, 0x09cd, 0x0a4d, 0x0acd, 0x0b4d, 0x0c4d, 0x0ccd, 0x0d4d, 0x0dca)

  /** The only Tamil letters that join. */
  private val TamilJoined: List[(String, String)] = List("க்" -> "ஷ", "ஸ்" -> "ரீ", "ஶ்" -> "ரீ")

  private val ArabicRanges: List[Range] =
    List(0x0620 to 0x064a, 0x066e to 0x06d3, 0x06d5 to 0x06d5, 0x06ee to 0x06ef, 0x06fa to 0x06ff) ++
      List(0x0750 to 0x077f, 0x0870 to 0x08c9)

  /** The Arabic letters that join no letter. */
  private val ArabicAlone: Set[Int] = Set(0x0621, 0x0674)

  /** The Arabic letters that join only the letter before them. A letter that is not in this list by mistake makes a piece
    * larger, and its shape stays right.
    */
  private val ArabicEnds: List[Range] = List(
    0x0622 to 0x0625,
    0x0627 to 0x0627,
    0x0629 to 0x0629,
    0x062f to 0x0632,
    0x0648 to 0x0648,
    0x0671 to 0x0673,
    0x0675 to 0x0677,
    0x0688 to 0x0699,
    0x06c0 to 0x06c0,
    0x06c3 to 0x06cb,
    0x06cd to 0x06cd,
    0x06cf to 0x06cf,
    0x06d2 to 0x06d3,
    0x06d5 to 0x06d5,
    0x06ee to 0x06ef,
    0x0759 to 0x075b,
    0x076b to 0x076c,
  )

  /** Devanagari, Bengali and Gurmukhi. */
  private val WithLine: List[Range] = List(0x0900 to 0x097f, 0x0980 to 0x09ff, 0x0a00 to 0x0a7f)

  private def isIn(ranges: List[Range], code: Int): Boolean = ranges.exists(_.contains(code))

  private def isMark(code: Int): Boolean = Character.getType(code) === Character.NON_SPACING_MARK.toInt

  private def isArabicLetter(code: Int): Boolean =
    isIn(ArabicRanges, code) && Character.isLetter(code) && !ArabicAlone.contains(code)

  private def joins(before: String, next: String): Boolean = {
    val codes = Graphemes.codePoints(before)
    val first = next.codePointAt(0)
    val south = codes.lastOption.exists(Joining.contains) && Character.isLetter(first)
    val tamil = TamilJoined.exists { case (one, other) => before.endsWith(one) && next.startsWith(other) }
    // The sign that keeps 2 letters apart is not a mark, so it is the last code here and does not join.
    val arab  = isArabicLetter(first) &&
      codes.reverse.dropWhile(isMark).headOption.exists(code => isArabicLetter(code) && !isIn(ArabicEnds, code))
    south || tamil || arab
  }

  /** Whether 1 line goes through the end of `before` and the start of `next`. The digits and the marks have no line. */
  private def haveLine(before: String, next: String): Boolean = {
    val (one, other) = (before.codePointAt(0), next.codePointAt(0))
    Character.isLetter(one) && Character.isLetter(other) &&
    WithLine.exists(range => range.contains(one) && range.contains(other))
  }

  private def joined(parts: List[String])(join: (String, String) => Boolean): List[String] =
    parts
      .foldLeft(List.empty[String]) {
        case (last :: done, next) if join(last, next) => (last + next) :: done
        case (done, next) => next :: done
      }
      .reverse

  /** The pieces that fly. */
  def split(text: String): List[String] = joined(smallest(text))(haveLine)

  /** The smallest parts of a text that keep their shape. A word that is longer than a row can break between them. */
  def smallest(text: String): List[String] = joined(Graphemes.split(text))(joins)
}
