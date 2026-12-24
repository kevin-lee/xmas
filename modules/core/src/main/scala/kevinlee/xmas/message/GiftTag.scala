package kevinlee.xmas.message

import cats.syntax.all.*
import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.i18n.Language
import kevinlee.xmas.model.{PersonName, TextDirection}

/** The words on the tag of the gift box: a small word above the big text, when there is one. `direction` is the direction
  * of the language, and `role` tells if the text is a name.
  */
final case class GiftTag(above: Option[String], text: String, direction: TextDirection, role: TextRole) derives Eq, Show

object GiftTag {

  /** For example "To" and the name, or "For you" when the gift has no name. */
  def of(receiver: Option[PersonName], language: Language): GiftTag = {
    val texts = language.giftTag
    receiver.fold(GiftTag(none[String], texts.noName, language.direction, TextRole.Plain))(name =>
      GiftTag(
        Option.when(texts.above.nonEmpty)(texts.above),
        texts.name.fill(name.value),
        language.direction,
        TextRole.To,
      )
    )
  }
}
