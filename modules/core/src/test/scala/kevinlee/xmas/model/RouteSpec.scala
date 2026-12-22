package kevinlee.xmas.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens

import java.nio.charset.StandardCharsets
import java.util.Base64

object RouteSpec extends Properties {

  override def tests: List[Test] = List(
    property("a link gives back its card, with names in any script", roundTrip),
    property("a link has only characters that an address does not escape", plainAddress),
    example("the links that people already have stay readable", knownLinks),
    example("a broken link is a broken gift", broken),
    property("a link that lost its end is not a gift of other names", cutLink),
    example("each other address is the home page", home),
  )

  private def code(json: String): String =
    "#/m/" + Base64.getUrlEncoder.withoutPadding.encodeToString(json.getBytes(StandardCharsets.UTF_8))

  private def card(from: String, to: String, greeting: Greeting): Route =
    Route.Gift(GiftCard(PersonName.unsafeFrom(from), Receiver(PersonName.unsafeFrom(to), greeting).some))

  private def forAnyone(from: String): Route = Route.Gift(GiftCard(PersonName.unsafeFrom(from), none[Receiver]))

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
      Route.parse("#/m/WyJLZXZpbiIsIkVtbWEiXQ") ==== card("Kevin", "Emma", Greeting.Dear),
      Route.render(card("Kevin", "Emma", Greeting.Dear)) ==== "#/m/WyJLZXZpbiIsIkVtbWEiXQ",
      Route.parse("#/m/WyLsvIDruYgiLCJab8OrIPCfjoQiXQ") ==== card("케빈", "Zoë 🎄", Greeting.Dear),
      Route.parse(code("""["Kevin","Emma","name"]""")) ==== card("Kevin", "Emma", Greeting.NameOnly),
      Route.parse("#/m/WyJLZXZpbiJd") ==== forAnyone("Kevin"),
      Route.render(forAnyone("Kevin")) ==== "#/m/WyJLZXZpbiJd",
    )
  )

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
    ).map(hash => Route.parse(hash) ==== Route.BrokenGift)
  )

  def cutLink: Property =
    for {
      card <- XmasGens.genCard.forAll
      link = Route.render(Route.Gift(card))
      lost <- Gen.int(Range.linear(2, link.length - 4)).forAll
    } yield Route.parse(link.dropRight(lost)) ==== Route.BrokenGift

  def home: Result = Result.all(List("", "#", "#/", "#/x/abc", "#top").map(hash => Route.parse(hash) ==== Route.Home))
}
