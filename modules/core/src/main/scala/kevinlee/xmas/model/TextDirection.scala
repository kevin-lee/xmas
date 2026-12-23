package kevinlee.xmas.model

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}

/** The direction in which people read a text. `code` is its name in HTML and for a canvas. */
enum TextDirection(val code: String) derives Eq, Show {
  case LeftToRight extends TextDirection("ltr")
  case RightToLeft extends TextDirection("rtl")
}

object TextDirection {

  /** The direction of the first letter of a text. A text with no letters goes from left to right. */
  def of(text: String): TextDirection =
    Graphemes
      .codePoints(text)
      .collectFirstSome(code =>
        LetterDirection.of(code) match {
          case LetterDirection.LeftToRight => TextDirection.LeftToRight.some
          case LetterDirection.RightToLeft | LetterDirection.Arabic => TextDirection.RightToLeft.some
          case _ => none[TextDirection]
        }
      )
      .getOrElse(TextDirection.LeftToRight)
}
