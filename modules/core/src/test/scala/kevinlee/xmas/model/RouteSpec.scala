package kevinlee.xmas.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.i18n.{Greeting, Language, Languages}

import java.nio.charset.StandardCharsets
import java.util.Base64

object RouteSpec extends Properties {

  override def tests: List[Test] = List(
    property("a link gives back its card, with names in any script", roundTrip),
    property("a link has only characters that an address does not escape", plainAddress),
    example("the links that people already have stay readable", knownLinks),
    example("a link in another language has its language, and stays readable", languageLinks),
    example("a broken link is a broken gift", broken),
    property("a link that lost its end is not a gift of other names", cutLink),
    example("each other address is the home page", home),
    example("the links with the gift in the query stay the same", knownQueryLinks),
    property("a query with a gift has only characters that an address does not escape", plainQuery),
    property("a gift in the query stays readable when an app adds its own parts to the link", addedParts),
    example("the part after # comes before the query", hashFirst),
  )

  private def code(json: String): String =
    "#/m/" + Base64.getUrlEncoder.withoutPadding.encodeToString(json.getBytes(StandardCharsets.UTF_8))

  private val english: Language = Languages.English.language

  /** The greeting with this id. With a wrong id, it is a greeting that no link has, so the test fails. */
  private def greeting(language: Language, id: String): Greeting =
    language.greeting(id).getOrElse(Greeting("no greeting " + id, language.defaultGreeting.text))

  private def cardIn(language: Language, from: String, to: String, id: String): Route =
    Route.Gift(
      GiftCard(
        PersonName.unsafeFrom(from),
        Receiver(PersonName.unsafeFrom(to), greeting(language, id)).some,
        language,
      )
    )

  private def card(from: String, to: String, id: String): Route = cardIn(english, from, to, id)

  private def forAnyoneIn(language: Language, from: String): Route =
    Route.Gift(GiftCard(PersonName.unsafeFrom(from), none[Receiver], language))

  private def forAnyone(from: String): Route = forAnyoneIn(english, from)

  def roundTrip: Property =
    for {
      card <- XmasGens.genCard.forAll
    } yield Route.parse(Route.render(Route.Gift(card))) ==== Route.Gift(card)

  def plainAddress: Property =
    for {
      card <- XmasGens.genCard.forAll
      link = Route.render(Route.Gift(card))
    } yield Result.assert(link.matches("#/m/[A-Za-z0-9_-]+")).log(link)

  // Do not change these texts. A change breaks the links that people sent.
  def knownLinks: Result = Result.all(
    List(
      Route.parse("#/m/WyJLZXZpbiIsIkVtbWEiXQ") ==== card("Kevin", "Emma", "dear"),
      Route.render(card("Kevin", "Emma", "dear")) ==== "#/m/WyJLZXZpbiIsIkVtbWEiXQ",
      Route.parse("#/m/WyLsvIDruYgiLCJab8OrIPCfjoQiXQ") ==== card("케빈", "Zoë 🎄", "dear"),
      Route.parse(code("""["Kevin","Emma","name"]""")) ==== card("Kevin", "Emma", "name"),
      Route.parse("#/m/WyJLZXZpbiJd") ==== forAnyone("Kevin"),
      Route.render(forAnyone("Kevin")) ==== "#/m/WyJLZXZpbiJd",
    )
  )

  // Do not change these texts either.
  def languageLinks: Result = Language.parse("ko").fold(Result.failure) { korean =>
    val links = List(
      """["케빈","지우","to","ko"]"""          -> cardIn(korean, "케빈", "지우", "to"),
      """["케빈","할머니","respectful","ko"]""" -> cardIn(korean, "케빈", "할머니", "respectful"),
      """["케빈","지우","name","ko"]"""        -> cardIn(korean, "케빈", "지우", "name"),
      """["케빈","","","ko"]"""              -> forAnyoneIn(korean, "케빈"),
    )
    Result.all(
      links.flatMap {
        case (json, route) => List(Route.parse(code(json)) ==== route, Route.render(route) ==== code(json))
      }
    )
  }

  // Do not change these texts. A different program made them, and people can have such links.
  def knownQueryLinks: Result = Result.all(
    List(
      "?m=24JmhswJmquZ_uZ1cdDlB57V3Go"                  -> card("Kevin", "Emma", "dear"),
      "?m=eKLPZLudYWk4e64vPA"                           -> forAnyone("Kevin"),
      "?m=62AQ2lgzVM4ijG8WTxtpn-X7vLxSjnsBJQVAvPFbX5e1" -> card("케빈", "Zoë 🎄", "name"),
    ).flatMap { case (link, route) => List(Route.parse(link) ==== route, queryOf(route) ==== link.some) }
  )

  private def queryOf(route: Route): Option[String] = route match {
    case Route.Gift(card) => Route.renderQuery(card).some
    case Route.Home | Route.BrokenGift => none[String]
  }

  def plainQuery: Property =
    for {
      card <- XmasGens.genCard.forAll
      query = Route.renderQuery(card)
    } yield Result.all(
      List(Result.assert(query.matches("\\?m=[A-Za-z0-9_-]+")).log(query), Route.parse(query) ==== Route.Gift(card))
    )

  def addedParts: Property =
    for {
      card <- XmasGens.genCard.forAll
      code = Route.renderQuery(card).stripPrefix("?")
    } yield Result.all(
      List(
        "?" + code + "&fbclid=a=b",
        "?utm_source=m=1&" + code,
        "https://a.b/gift?" + code + "#",
        "?" + code + "#:~:text=a",
        // The page moves the query there, because the Google tag sends the address of the page with its query.
        "https://a.b/gift#?" + code,
        "https://a.b/gift#?fbclid=x&" + code,
      )
        .map(address => Route.parse(address) ==== Route.Gift(card))
    )

  /** The visitor who moves to another page keeps the query, and only the part after # changes. */
  def hashFirst: Result = {
    val query = "?m=" + LinkCode.encode("""["Kevin"]""")
    Result.all(
      List(
        Route.parse(query) ==== forAnyone("Kevin"),
        Route.parse(query + "#/") ==== Route.Home,
        Route.parse(query + code("""["Emma"]""")) ==== forAnyone("Emma"),
      )
    )
  }

  def broken: Result = Result.all(
    List(
      "#/m/",
      "#/m/%%%",
      "#/m/abc",
      "#/m/__79",
      code("no json"),
      code("[]"),
      code("""[""]"""),
      code("""["",""]"""),
      code("""["","Emma"]"""),
      code("""["a",""]"""),
      code("[1,2]"),
      code("""{"a":1}"""),
      code("""["a","b","other"]"""),
      code("""["a","b","name","more"]"""),
      code("""["a","b","respectful"]"""),
      code("""["a","b","dear","ko"]"""),
      code("""["a","","to","ko"]"""),
      code("""["a","b","","ko"]"""),
      code("""["","","","ko"]"""),
      code("""["a","","","xx"]"""),
      code("""["a","b","to","ko","more"]"""),
      "?m=",
      "?m=%%%",
      "?m=abc",
      // The code after # is not a code for the query.
      "?m=WyJLZXZpbiIsIkVtbWEiXQ",
      "?m=" + LinkCode.encode("no json"),
      "?m=" + LinkCode.encode("""["a","b","other"]"""),
    ).map(hash => Route.parse(hash) ==== Route.BrokenGift)
  )

  def cutLink: Property =
    for {
      card <- XmasGens.genCard.forAll
      link = Route.render(Route.Gift(card))
      lost <- Gen.int(Range.linear(2, link.length - 4)).forAll
    } yield Route.parse(link.dropRight(lost)) ==== Route.BrokenGift

  def home: Result = Result.all(
    List("", "#", "#/", "#/x/abc", "#top", "?", "?x=1", "?am=1", "?test=A#/", "#?", "#?x=1").map(hash =>
      Route.parse(hash) ==== Route.Home
    )
  )
}
