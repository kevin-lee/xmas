package kevinlee.xmas.message

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.{GiftCard, TextDirection}

/** The side of the message where a line stands. */
enum LineAlign derives Eq, Show {
  case Left
  case Middle
  case Right
}

/** One line of a message. A row can end at each space, and between 2 of the `parts`, which have no space between them.
  * `direction` is the direction of the language, also when a name in the line has the other one. `role` gives the line its color. `scale` is the size of its
  * letters, and `gap` is the empty space above it, in lines.
  */
final case class MessageLine(
  parts: List[String],
  direction: TextDirection,
  role: TextRole,
  align: LineAlign,
  scale: Double,
  gap: Double,
) derives Eq,
      Show

object MessageLine {

  extension (line: MessageLine) {
    def text: String = line.parts.mkString
  }

  /** A line that can break only at its spaces. */
  def of(
    text: String,
    direction: TextDirection,
    role: TextRole,
    align: LineAlign,
    scale: Double,
    gap: Double,
  ): MessageLine =
    MessageLine(List(text), direction, role, align, scale, gap)

  /** The lines of the message of a card, in the language of the card. With no receiver, it has no greeting. The greeting
    * is on the side where people start to read, and the signature is on the other side.
    */
  def of(card: GiftCard): List[MessageLine] = {
    val texts        = card.language.message
    val direction    = card.language.direction
    val (start, end) = direction match {
      case TextDirection.LeftToRight => (LineAlign.Left, LineAlign.Right)
      case TextDirection.RightToLeft => (LineAlign.Right, LineAlign.Left)
    }
    card
      .to
      .map(to => MessageLine.of(to.greeting.text.fill(to.name.value), direction, TextRole.To, start, 1.0, 0.0))
      .toList ++ List(
      MessageLine(
        texts.christmas.parts,
        direction,
        TextRole.Plain,
        LineAlign.Middle,
        1.55,
        if (card.to.isDefined) 0.25 else 0.0
      ),
      MessageLine(texts.newYear.parts, direction, TextRole.Plain, LineAlign.Middle, 1.1, 0.0),
      MessageLine(texts.wish.parts, direction, TextRole.Plain, LineAlign.Middle, 0.8, 0.2),
      MessageLine(texts.closing.parts, direction, TextRole.Plain, end, 0.8, 0.35),
      MessageLine.of(texts.signature.fill(card.from.value), direction, TextRole.From, end, 1.0, 0.0),
    )
  }
}
