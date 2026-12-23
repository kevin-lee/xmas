package kevinlee.xmas.model

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}

/** What a character does in a line with 2 directions. These are the types of Unicode (UAX 9) that a name or a message can
  * have. The browser build has no function for them.
  */
enum LetterDirection derives Eq, Show {

  /** A letter from left to right, for example a Latin, a Korean or a Hindi one. */
  case LeftToRight

  /** A Hebrew letter. */
  case RightToLeft

  /** An Arabic letter. It goes from right to left too, and it changes the type of the digits after it. */
  case Arabic

  /** A digit such as `1`, and an Arabic digit. A number goes from left to right in each text. */
  case Digit
  case ArabicDigit

  /** The marks that can be a part of a number: a plus or a minus, a mark such as `%` or `$`, and a comma or a point. */
  case Sign
  case Unit
  case Separator

  /** A space, an emoji and each other mark. It takes the direction of the text around it. */
  case Neutral
}

object LetterDirection {

  private val ArabicDigits: List[Range] = List(0x0600 to 0x0605, 0x0660 to 0x0669, 0x066b to 0x066c, 0x06dd to 0x06dd)

  private val Digits: List[Range] =
    List(0x0030 to 0x0039, 0x00b2 to 0x00b3, 0x00b9 to 0x00b9, 0x06f0 to 0x06f9, 0x2070 to 0x2079, 0xff10 to 0xff19)

  private val Signs: List[Int] = List(0x002b, 0x002d, 0x207a, 0x207b, 0x2212, 0xff0b, 0xff0d)

  private val Separators: List[Int] =
    List(0x002c, 0x002e, 0x002f, 0x003a, 0x00a0, 0x060c, 0x202f, 0x2044, 0xff0c, 0xff0e, 0xff0f, 0xff1a)

  private val Units: List[Range] = List(
    0x0023 to 0x0025,
    0x00a2 to 0x00a5,
    0x00b0 to 0x00b1,
    0x0609 to 0x060a,
    0x066a to 0x066a,
    0x09f2 to 0x09f3,
    0x0af1 to 0x0af1,
    0x0bf9 to 0x0bf9,
    0x0e3f to 0x0e3f,
    0x2030 to 0x2034,
    0x20a0 to 0x20cf,
    0xff03 to 0xff05,
  )

  /** The marks in the Arabic part of Unicode that have no direction. */
  private val ArabicNeutrals: List[Range] = List(0x0606 to 0x0607, 0x060e to 0x060f, 0x06de to 0x06de, 0x06e9 to 0x06e9)

  private val ArabicLetters: List[Range] =
    List(0x0608 to 0x07bf, 0x0860 to 0x08ff, 0xfb50 to 0xfdcf, 0xfdf0 to 0xfdfc, 0xfe70 to 0xfefc)

  private val HebrewLetters: List[Range] = List(0x0590 to 0x05ff, 0x07c0 to 0x085f, 0xfb1d to 0xfb4f)

  /** The 2 letters of a flag. */
  private val FlagLetters: Range = 0x1f1e6 to 0x1f1ff

  private def isIn(ranges: List[Range], code: Int): Boolean = ranges.exists(_.contains(code))

  private def isLetter(code: Int): Boolean = {
    val kind = Character.getType(code)
    Character.isLetterOrDigit(code) || FlagLetters.contains(code) || kind === Character.COMBINING_SPACING_MARK.toInt
  }

  def of(code: Int): LetterDirection =
    if (isIn(ArabicDigits, code)) LetterDirection.ArabicDigit
    else if (isIn(Digits, code)) LetterDirection.Digit
    else if (Signs.contains(code)) LetterDirection.Sign
    else if (Separators.contains(code)) LetterDirection.Separator
    else if (isIn(Units, code)) LetterDirection.Unit
    else if (isIn(ArabicNeutrals, code)) LetterDirection.Neutral
    else if (isIn(ArabicLetters, code)) LetterDirection.Arabic
    else if (isIn(HebrewLetters, code)) LetterDirection.RightToLeft
    else if (isLetter(code)) LetterDirection.LeftToRight
    else LetterDirection.Neutral
}
