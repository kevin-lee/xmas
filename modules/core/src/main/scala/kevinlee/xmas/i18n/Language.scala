package kevinlee.xmas.i18n

import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.xmas.model.TextDirection

/** A way to start the message, for example `Dear {name},`. Each language has its own ones. A link has the id, so an id
  * must stay the same.
  */
final case class Greeting(id: String, text: Template) derives Eq, Show

/** The texts of the message in the gift box. `signature` has the name of the sender. */
final case class MessageTexts(
  greetings: NonEmptyList[Greeting],
  christmas: BreakableText,
  newYear: BreakableText,
  wish: BreakableText,
  closing: BreakableText,
  signature: Template,
)

/** The texts on the tag of the gift box. `above` is empty when the language has no word above the name. */
final case class GiftTagTexts(above: String, name: Template, noName: String)

/** A language of a message. `code` is a language code such as `ko`, `englishName` is the English name of the language, and
  * `nativeName` is its name in the language itself. The texts come from the files in the folder `i18n`, see `Languages`.
  */
final case class Language(
  code: String,
  englishName: String,
  nativeName: String,
  message: MessageTexts,
  giftTag: GiftTagTexts,
)

object Language {

  /** Each language has 1 file, and its code is the name of the file. */
  given languageEq: Eq[Language] = Eq.by(_.code)

  given languageShow: Show[Language] = Show.show(_.code)

  def parse(code: String): Option[Language] = Languages.all.find(_.code === code)

  extension (language: Language) {

    /** The direction of the language, from its name in the language itself. */
    def direction: TextDirection = TextDirection.of(language.nativeName)

    def defaultGreeting: Greeting = language.message.greetings.head

    def greeting(id: String): Option[Greeting] = language.message.greetings.find(_.id === id)

    /** The greeting of this language that fits best in place of `other`: the one with the same id, or the default one. */
    def greetingLike(other: Greeting): Greeting = language.greeting(other.id).getOrElse(language.defaultGreeting)
  }
}
