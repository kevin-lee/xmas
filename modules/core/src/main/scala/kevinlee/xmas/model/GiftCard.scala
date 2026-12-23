package kevinlee.xmas.model

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.i18n.{Greeting, Language}

/** The person who gets the gift, and how the message to them starts. */
final case class Receiver(name: PersonName, greeting: Greeting) derives Eq, Show

/** A message in a gift box: who sends it, and who gets it. With no receiver, the message is for
  * anyone, and it has no greeting. The greeting is one of `language`, the language of the message.
  */
final case class GiftCard(from: PersonName, to: Option[Receiver], language: Language) derives Eq, Show
