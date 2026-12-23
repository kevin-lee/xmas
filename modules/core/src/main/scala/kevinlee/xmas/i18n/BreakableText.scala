package kevinlee.xmas.i18n

import refined4s.*
import refined4s.modules.cats.derivation.*

type BreakableText = BreakableText.Type

/** A text of the message. In a language with no spaces between the words, it has a `|` at each place where a line can
  * break. It has its own type, so nobody shows the `|`.
  */
object BreakableText extends Newtype[String], CatsEqShow[String] {

  extension (text: BreakableText) {

    /** The parts between the places where a line can break, also at a `|`. */
    def parts: List[String] = text.value.split('|').toList

    /** The text as the reader sees it. */
    def plain: String = text.parts.mkString
  }
}
