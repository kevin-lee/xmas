package kevinlee.xmas.message

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.room.Tint

/** The colors of a letter of the message: from `top` to `bottom`, and the light on it. */
final case class LetterInk(top: String, bottom: String, glow: Tint) derives Eq, Show

/** The colors that tell To from From. No name is red, because in some cultures a name in red is the name of a deceased
  * person.
  */
object RoleColors {

  private val Gold: LetterInk = LetterInk("#fffbe8", "#ffc658", Tint(1.12, 1.05, 0.9))

  private val Green: LetterInk = LetterInk("#e9ffdc", "#7fe08a", Tint(1.05, 1.1, 1.05))
  private val Blue: LetterInk  = LetterInk("#e2f2ff", "#7fc0ff", Tint(1.05, 1.08, 1.12))

  /** The message is in a dark room, so its colors are light. */
  def message(role: TextRole): LetterInk = role match {
    case TextRole.To => Green
    case TextRole.From => Blue
    case TextRole.Plain => Gold
  }

  /** The tag is light paper, so its colors are dark. */
  def tag(role: TextRole): String = role match {
    case TextRole.To => "#1f5a3c"
    case TextRole.From => "#1d4f86"
    case TextRole.Plain => "#8e1018"
  }
}
