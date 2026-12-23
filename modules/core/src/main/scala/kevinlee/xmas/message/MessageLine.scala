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

  /** The lines of the message of a card, in the language of the card. With no receiver, it has no greeting. */
  def of(card: GiftCard): List[MessageLine] = {
    val texts = card.language.message
    card
      .to
      .map(to => MessageLine(to.greeting.text.fill(to.name.value), LineAlign.Left, 1.0, 0.0))
      .toList ++ List(
      MessageLine(texts.christmas, LineAlign.Middle, 1.55, if (card.to.isDefined) 0.25 else 0.0),
      MessageLine(texts.newYear, LineAlign.Middle, 1.1, 0.0),
      MessageLine(texts.wish, LineAlign.Middle, 0.8, 0.2),
      MessageLine(texts.closing, LineAlign.Right, 0.8, 0.35),
      MessageLine(texts.signature.fill(card.from.value), LineAlign.Right, 1.0, 0.0),
    )
  }
}
