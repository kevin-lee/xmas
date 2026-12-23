package kevinlee.xmas.message

import cats.syntax.all.*
import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.i18n.Language
import kevinlee.xmas.model.PersonName

/** The words on the tag of the gift box: a small word above the big text, when there is one. */
final case class GiftTag(above: Option[String], text: String) derives Eq, Show

object GiftTag {

  /** For example "To" and the name, or "For you" when the gift has no name. */
  def of(receiver: Option[PersonName], language: Language): GiftTag = {
    val texts = language.giftTag
    receiver.fold(GiftTag(none[String], texts.noName))(name =>
      GiftTag(Option.when(texts.above.nonEmpty)(texts.above), texts.name.fill(name.value))
    )
  }
}
