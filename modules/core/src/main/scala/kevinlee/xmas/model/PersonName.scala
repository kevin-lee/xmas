package kevinlee.xmas.model

import cats.syntax.all.*
import refined4s.*
import refined4s.modules.cats.derivation.*

type PersonName = PersonName.Type

/** The name of a sender or of a receiver, in any script. It is one line with 1 to
  * [[PersonName.MaxLength]] characters, and it has no control characters and no marks that change
  * the direction of the text around it.
  */
object PersonName extends Refined[String], CatsEqShow[String] {

  val MaxLength: Int = 40

  override def invalidReason(a: String): String =
    expectedMessage("a name on one line with 1 to 40 characters and no hidden characters")

  override def predicate(a: String): Boolean = a.nonEmpty && tidy(a) === a

  private def isDirectionMark(code: Int): Boolean =
    code === 0x200e || code === 0x200f || (code >= 0x202a && code <= 0x202e) || (code >= 0x2066 && code <= 0x2069)

  private def isSpace(code: Int): Boolean =
    Character.isISOControl(code) || Character.isWhitespace(code) || Character.isSpaceChar(code)

  private def tidy(raw: String): String = {
    val codes  = Graphemes.codePoints(raw).filterNot(isDirectionMark)
    val spaced = Graphemes.textOf(codes.map(code => if (isSpace(code)) ' '.toInt else code))
    val line   = spaced.split(' ').toList.filter(_.nonEmpty).mkString(" ")
    Graphemes.split(line).take(MaxLength).mkString.trim
  }

  /** The name in what a visitor typed, or no name when nothing is left. The page gives the text in
    * the composed form of Unicode (NFC), because only the browser has a function for it.
    */
  def fromInput(raw: String): Option[PersonName] = PersonName.from(tidy(raw)).toOption
}
