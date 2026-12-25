package kevinlee.xmas.model

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.syntax.*
import kevinlee.xmas.i18n.{Greeting, Language, Languages}

import java.nio.charset.StandardCharsets
import java.util.Base64
import scala.util.Try

/** The page that the address asks for. */
enum Route derives Eq, Show {

  /** The page that asks for the names. */
  case Home

  /** The room with the gift of this card. */
  case Gift(card: GiftCard)

  /** The address of a gift that nobody can read, for example because a part of the link is missing. */
  case BrokenGift
}

/** The site has no server, so the link itself has the names. In the link of the site, they are after `#`,
  * and a browser does not send that part to the web host. People keep these links, so [[Route.parse]] must read each
  * link that [[Route.render]] ever made.
  *
  * The code is Base64 (the kind for addresses) of a JSON list in UTF-8: `[from]` when there is no
  * receiver, `[from, to]`, or `[from, to, greeting]` when the greeting is not the default one. These links are in
  * English. In any other language, it is `[from, to, greeting, language]`, and `to` and `greeting` are empty when there
  * is no receiver.
  *
  * A link of [[GiftAddress.InQuery]] has the same list in the query, `?m=<code>`, with the code of [[LinkCode]]. A
  * browser sends the query to the web host. Then the page moves the query after `#`, `#?m=<code>`, because the Google
  * tag sends the address of the page with its query, but with no part after `#`.
  */
object Route {

  private val GiftPrefix: String = "#/m/"

  /** The part after `#` of the first page. */
  private val HomeHash: String = "#/"

  /** How the part after `#` starts, when the page moved the query there. */
  private val MovedQuery: String = "#?"

  /** The parameter of the query with a gift. */
  val GiftParameter: String = "m"

  /** The language of a link that has no language. */
  private val English: Language = Languages.English.language

  private def jsonOf(card: GiftCard): String = {
    val parts =
      if (card.language === English)
        card.to.toList.flatMap { to =>
          to.name.value :: Option.when(to.greeting =!= English.defaultGreeting)(to.greeting.id).toList
        }
      else card.to.fold(List("", ""))(to => List(to.name.value, to.greeting.id)) :+ card.language.code
    (card.from.value :: parts).asJson.noSpaces
  }

  private def receiver(name: String, greeting: Greeting): Option[Receiver] =
    PersonName.fromInput(name).map(Receiver(_, greeting))

  private def jsonIn(code: String): Option[String] =
    Try(Base64.getUrlDecoder.decode(code)).toOption.flatMap(LinkCode.strictUtf8)

  private def cardOfJson(json: String): Option[GiftCard] =
    for {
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
    case Route.Home | Route.BrokenGift => HomeHash
    case Route.Gift(card) =>
      GiftPrefix + Base64.getUrlEncoder.withoutPadding.encodeToString(jsonOf(card).getBytes(StandardCharsets.UTF_8))
  }

  /** The query with a gift, for a link of [[GiftAddress.InQuery]]. */
  def renderQuery(card: GiftCard): String = "?" + GiftParameter + "=" + LinkCode.encode(jsonOf(card))

  /** The value of a parameter in a query, which starts with `?`. Apps add their own parameters to a link. */
  def parameterIn(name: String, query: String): Option[String] =
    query.stripPrefix("?").split('&').toList.collectFirstSome { part =>
      Option.when(part.startsWith(name + "="))(part.drop(name.length + 1))
    }

  private def giftOf(json: Option[String]): Route = json.flatMap(cardOfJson).fold(Route.BrokenGift)(Route.Gift.apply)

  /** The page of an address, which can be the whole address or only its end from `?` or `#`. The part after `#` comes
    * first, because the application changes only that part when the visitor moves to another page.
    */
  def parse(address: String): Route = {
    val (beforeHash, hash) = address.span(_ =!= '#')
    if (hash.startsWith(GiftPrefix)) giftOf(jsonIn(hash.stripPrefix(GiftPrefix)))
    else if (hash === HomeHash) Route.Home
    else {
      val query = if (hash.startsWith(MovedQuery)) hash.drop(1) else beforeHash.dropWhile(_ =!= '?')
      parameterIn(GiftParameter, query)
        .fold(Route.Home)(code => giftOf(LinkCode.decode(code)))
    }
  }
}
