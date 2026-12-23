package kevinlee.xmas.model

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.syntax.*
import kevinlee.xmas.i18n.{Greeting, Language, Languages}

import java.nio.ByteBuffer
import java.nio.charset.{CodingErrorAction, StandardCharsets}
import java.util.Base64
import scala.util.Try

/** The page that the part of the address after `#` asks for. */
enum Route derives Eq, Show {

  /** The page that asks for the names. */
  case Home

  /** The room with the gift of this card. */
  case Gift(card: GiftCard)

  /** The address of a gift that nobody can read, for example because a part of the link is missing. */
  case BrokenGift
}

/** The site has no server, so the link itself has the names. They are after `#`, and a browser does
  * not send that part to the web host. People keep these links, so [[Route.parse]] must read each
  * link that [[Route.render]] ever made.
  *
  * The code is Base64 (the kind for addresses) of a JSON list in UTF-8: `[from]` when there is no
  * receiver, `[from, to]`, or `[from, to, greeting]` when the greeting is not the default one. These links are in
  * English. In any other language, it is `[from, to, greeting, language]`, and `to` and `greeting` are empty when there
  * is no receiver.
  */
object Route {

  private val GiftPrefix: String = "#/m/"

  /** The language of a link that has no language. */
  private val English: Language = Languages.English.language

  private def encoded(card: GiftCard): String = {
    val parts =
      if (card.language === English)
        card.to.toList.flatMap { to =>
          to.name.value :: Option.when(to.greeting =!= English.defaultGreeting)(to.greeting.id).toList
        }
      else card.to.fold(List("", ""))(to => List(to.name.value, to.greeting.id)) :+ card.language.code
    val json  = (card.from.value :: parts).asJson.noSpaces
    Base64.getUrlEncoder.withoutPadding.encodeToString(json.getBytes(StandardCharsets.UTF_8))
  }

  private def strictUtf8(bytes: Array[Byte]): Option[String] =
    Try(
      StandardCharsets
        .UTF_8
        .newDecoder()
        .onMalformedInput(CodingErrorAction.REPORT)
        .onUnmappableCharacter(CodingErrorAction.REPORT)
        .decode(ByteBuffer.wrap(bytes))
        .toString
    ).toOption

  private def receiver(name: String, greeting: Greeting): Option[Receiver] =
    PersonName.fromInput(name).map(Receiver(_, greeting))

  private def decoded(code: String): Option[GiftCard] =
    for {
      bytes <- Try(Base64.getUrlDecoder.decode(code)).toOption
      json  <- strictUtf8(bytes)
      parts <- decode[List[String]](json).toOption
      card  <- parts match {
                 case List(from) => PersonName.fromInput(from).map(GiftCard(_, none[Receiver], English))
                 case List(from, to) => cardOf(from, receiver(to, English.defaultGreeting), English)
                 case List(from, to, greeting) => cardIn(English, from, to, greeting)
                 case List(from, "", "", language) =>
                   (PersonName.fromInput(from), Language.parse(language)).mapN(GiftCard(_, none[Receiver], _))
                 case List(from, to, greeting, language) =>
                   Language.parse(language).flatMap(cardIn(_, from, to, greeting))
                 case _ => none[GiftCard]
               }
    } yield card

  /** The card for a link that has a receiver. When nobody can read the receiver, the link is broken. */
  private def cardOf(from: String, to: Option[Receiver], language: Language): Option[GiftCard] =
    (PersonName.fromInput(from), to).mapN((sender, receiver) => GiftCard(sender, receiver.some, language))

  private def cardIn(language: Language, from: String, to: String, greeting: String): Option[GiftCard] =
    cardOf(from, language.greeting(greeting).flatMap(receiver(to, _)), language)

  def render(route: Route): String = route match {
    case Route.Home | Route.BrokenGift => "#/"
    case Route.Gift(card) => GiftPrefix + encoded(card)
  }

  def parse(hash: String): Route =
    if (hash.startsWith(GiftPrefix)) decoded(hash.stripPrefix(GiftPrefix)).fold(Route.BrokenGift)(Route.Gift.apply)
    else Route.Home
}
