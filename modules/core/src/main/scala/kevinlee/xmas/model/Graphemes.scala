package kevinlee.xmas.model

import scala.annotation.tailrec

/** Splits a text into the characters that a reader sees. An emoji of several code points, a flag,
  * and a letter with its accents are each one character.
  *
  * Java and the browser have different tools for this, so these are the rules of Unicode (UAX 29)
  * that names need, as a pure function for both.
  */
object Graphemes {

  private val Joiner: Int = 0x200d

  private def isFlagPart(code: Int): Boolean = code >= 0x1f1e6 && code <= 0x1f1ff

  /** A code point that belongs to the character before it. */
  private def extendsBefore(code: Int): Boolean = {
    val kind = Character.getType(code)
    code == Joiner ||
    (code >= 0xfe00 && code <= 0xfe0f) ||
    (code >= 0x1f3fb && code <= 0x1f3ff) ||
    (code >= 0xe0020 && code <= 0xe007f) ||
    kind == Character.NON_SPACING_MARK.toInt ||
    kind == Character.ENCLOSING_MARK.toInt ||
    kind == Character.COMBINING_SPACING_MARK.toInt
  }

  def codePoints(text: String): List[Int] = {
    @tailrec
    def loop(index: Int, acc: List[Int]): List[Int] =
      if (index >= text.length) acc.reverse
      else {
        val code = text.codePointAt(index)
        loop(index + Character.charCount(code), code :: acc)
      }
    loop(0, Nil)
  }

  def textOf(codes: List[Int]): String = codes.map(code => new String(Character.toChars(code))).mkString

  def split(text: String): List[String] = {
    // Each character is a list of its code points, the last one first.
    val characters = codePoints(text).foldLeft(List.empty[List[Int]]) {
      case (current :: done, code)
          if extendsBefore(code) || current.headOption.contains(Joiner) ||
            (isFlagPart(code) && current.sizeIs == 1 && current.forall(isFlagPart)) =>
        (code :: current) :: done
      case (done, code) => List(code) :: done
    }
    characters.reverse.map(codes => textOf(codes.reverse))
  }
}
