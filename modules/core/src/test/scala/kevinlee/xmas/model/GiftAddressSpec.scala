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
    example("the name of a test starts it, and nothing else does", testNames),
    example(
      "test A has the names in the query, B has them after #, and C has the link of the site and of A",
      testLinks
    ),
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
        case GiftAddress.AfterHash => site + "gift"
        case GiftAddress.InQuery => address.of(site, card)
      }
      sent ==== expected
    }

  def addresses: Result = {
    val card = GiftCard(PersonName.unsafeFrom("Kevin"), none[Receiver], kevinlee.xmas.i18n.Languages.English.language)
    GiftAddress.values.toList.map(_.of(site, card)) ==== List(
      "https://xmas.kevinly.dev/#/m/WyJLZXZpbiJd",
      "https://xmas.kevinly.dev/gift?m=eKLPZLudYWk4e64vPA",
      "https://xmas.kevinly.dev/gift#/m/WyJLZXZpbiJd",
    )
  }

  def base: Result =
    List("/", "/gift", "/xmas/", "/xmas/gift").map(GiftAddress.baseOf("https://a.b", _)) ====
      List("https://a.b/", "https://a.b/", "https://a.b/xmas/", "https://a.b/xmas/")

  def testNames: Result = Result.all(
    List(
      List("?test=A", "?test=b", "?x=1&test=C").map(LinkTest.fromQuery) ====
        List(LinkTest.A.some, LinkTest.B.some, LinkTest.C.some),
      List("", "?", "?test", "?test=", "?test=1", "?test=AB", "?atest=A").map(LinkTest.fromQuery).flatten ==== Nil,
    )
  )

  def testLinks: Result =
    LinkTest.values.toList.map(test => (test.address, test.other)) ==== List(
      (GiftAddress.InQuery, none[GiftAddress]),
      (GiftAddress.AfterHash, none[GiftAddress]),
      (GiftAddress.Current, GiftAddress.InQuery.some),
    )
}
