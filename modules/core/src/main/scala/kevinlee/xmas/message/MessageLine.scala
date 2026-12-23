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

/** One line of a message. A row can end at each space, and between 2 of the `parts`, which have no space between them.
  * `scale` is the size of its letters, and `gap` is the empty space above it, in lines.
  */
final case class MessageLine(parts: List[String], align: LineAlign, scale: Double, gap: Double) derives Eq, Show

object MessageLine {

  extension (line: MessageLine) {
    def text: String = line.parts.mkString
  }

  /** A line that can break only at its spaces. */
  def of(text: String, align: LineAlign, scale: Double, gap: Double): MessageLine =
    MessageLine(List(text), align, scale, gap)

  /** The lines of the message of a card, in the language of the card. With no receiver, it has no greeting. */
  def of(card: GiftCard): List[MessageLine] = {
    val texts = card.language.message
    card
      .to
      .map(to => MessageLine.of(to.greeting.text.fill(to.name.value), LineAlign.Left, 1.0, 0.0))
      .toList ++ List(
      MessageLine(texts.christmas.parts, LineAlign.Middle, 1.55, if (card.to.isDefined) 0.25 else 0.0),
      MessageLine(texts.newYear.parts, LineAlign.Middle, 1.1, 0.0),
      MessageLine(texts.wish.parts, LineAlign.Middle, 0.8, 0.2),
      MessageLine(texts.closing.parts, LineAlign.Right, 0.8, 0.35),
      MessageLine.of(texts.signature.fill(card.from.value), LineAlign.Right, 1.0, 0.0),
    )
  }
}
