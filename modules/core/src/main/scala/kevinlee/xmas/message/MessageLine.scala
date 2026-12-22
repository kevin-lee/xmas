package kevinlee.xmas.message

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.GiftCard

/** The side of the message where a line stands. */
enum LineAlign derives Eq, Show {
  case Left
  case Middle
  case Right
}

/** One line of a message. `scale` is the size of its letters, and `gap` is the empty space above it, in lines. */
final case class MessageLine(text: String, align: LineAlign, scale: Double, gap: Double) derives Eq, Show

object MessageLine {

  /** The lines of the message of a card: the wording that Kevin selected in the mock-up. With no
    * receiver, it starts with "Merry Christmas".
    */
  def of(card: GiftCard): List[MessageLine] = card
    .to
    .map(to => MessageLine(to.greeting.line(to.name.value), LineAlign.Left, 1.0, 0.0))
    .toList ++ List(
    MessageLine("Merry Christmas", LineAlign.Middle, 1.55, if (card.to.isDefined) 0.25 else 0.0),
    MessageLine("and a Happy New Year!", LineAlign.Middle, 1.1, 0.0),
    MessageLine("May your days be warm and bright.", LineAlign.Middle, 0.8, 0.2),
    MessageLine("With warm wishes,", LineAlign.Right, 0.8, 0.35),
    MessageLine(card.from.value, LineAlign.Right, 1.0, 0.0),
  )
}
