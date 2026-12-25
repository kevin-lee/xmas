package kevinlee.xmas.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens

object GiftAddressSpec extends Properties {

  override def tests: List[Test] = List(
    property("each kind of link opens its gift", opensGift),
    property("only the link with the names in the query gives the gift to the web host", sentToHost),
    example("the kinds of links have their addresses", addresses),
    example("the address of the first page is the same on the page of a gift", base),
    example("the links of the test of issue 36 still open their gift", testLinks),
  )

  private val site: String = "https://xmas.kevinly.dev/"

  def opensGift: Property =
    for {
      card    <- XmasGens.genCard.forAll
      address <- Gen.elementUnsafe(GiftAddress.values.toList).forAll
    } yield Route.parse(address.of(site, card)) ==== Route.Gift(card)

  def sentToHost: Property =
    for {
      card    <- XmasGens.genCard.forAll
      address <- Gen.elementUnsafe(GiftAddress.values.toList).forAll
    } yield {
      val sent     = address.of(site, card).takeWhile(_ =!= '#')
      val expected = address match {
        case GiftAddress.Current => site
        case GiftAddress.InQuery => address.of(site, card)
      }
      sent ==== expected
    }

  def addresses: Result = {
    val card = GiftCard(PersonName.unsafeFrom("Kevin"), none[Receiver], kevinlee.xmas.i18n.Languages.English.language)
    GiftAddress.values.toList.map(_.of(site, card)) ==== List(
      "https://xmas.kevinly.dev/#/m/WyJLZXZpbiJd",
      "https://xmas.kevinly.dev/gift?m=eKLPZLudYWk4e64vPA",
    )
  }

  def base: Result =
    List("/", "/gift", "/xmas/", "/xmas/gift").map(GiftAddress.baseOf("https://a.b", _)) ====
      List("https://a.b/", "https://a.b/", "https://a.b/xmas/", "https://a.b/xmas/")

  /** People can have links that `/?test=A`, `B` and `C` made. */
  def testLinks: Result = {
    val english = kevinlee.xmas.i18n.Languages.English.language
    val card    =
      GiftCard(
        PersonName.unsafeFrom("Kevin"),
        Receiver(PersonName.unsafeFrom("Emma"), english.defaultGreeting).some,
        english,
      )
    List("gift?m=24JmhswJmquZ_uZ1cdDlB57V3Go", "gift#/m/WyJLZXZpbiIsIkVtbWEiXQ", "#/m/WyJLZXZpbiIsIkVtbWEiXQ")
      .map(link => Route.parse(site + link)) ==== List.fill(3)(Route.Gift(card))
  }
}
