package kevinlee.xmas.model

import cats.derived.*
import cats.{Eq, Show}

/** Where the link of a gift has the names, and which page of the site it opens. */
enum GiftAddress derives Eq, Show {

  /** The link of the site: the first page, with the names after `#`. */
  case Current

  /** The page [[GiftAddress.Page]], with the names in the query. The web host receives the names. */
  case InQuery

  /** The page [[GiftAddress.Page]], with the names after `#`. */
  case AfterHash
}

object GiftAddress {

  /** The page for the links of [[LinkTest]]. It is the same as the first page, but it does not tell an app that makes a
    * preview to open the first page (`og:url`). The web host finds `gift.html` with no extension.
    */
  val Page: String = "gift"

  /** The address of the first page, for a visitor on any page of the site. */
  def baseOf(origin: String, path: String): String = origin + path.stripSuffix(Page)

  extension (address: GiftAddress) {

    /** `base` is the address of the first page. */
    def of(base: String, card: GiftCard): String = address match {
      case GiftAddress.Current => base + Route.render(Route.Gift(card))
      case GiftAddress.InQuery => base + Page + Route.renderQuery(card)
      case GiftAddress.AfterHash => base + Page + Route.render(Route.Gift(card))
    }
  }
}

/** The place where the sender shares the link, in [[LinkTest.C]]. */
enum ShareTarget(val address: GiftAddress) derives Eq, Show {
  case SocialMedia extends ShareTarget(GiftAddress.InQuery)
  case PrivateMessage extends ShareTarget(GiftAddress.AfterHash)
}

object ShareTarget {
  val all: List[ShareTarget] = ShareTarget.values.toList
}

/** A test of the links on the real site, for issue 36: which links does the preview in each app open? `?test=A` in the
  * address of the form starts it. With no test, the site makes the links of [[GiftAddress.Current]].
  */
enum LinkTest(val address: GiftAddress, val target: Option[ShareTarget]) derives Eq, Show {
  case A extends LinkTest(GiftAddress.InQuery, None)
  case B extends LinkTest(GiftAddress.AfterHash, None)

  /** The sender chooses between the links of the other two. */
  case C extends LinkTest(ShareTarget.SocialMedia.address, Some(ShareTarget.SocialMedia))
}

object LinkTest {

  val Parameter: String = "test"

  /** The test in the query of an address, which starts with `?`. */
  def fromQuery(query: String): Option[LinkTest] =
    Route.parameterIn(Parameter, query).flatMap(name => LinkTest.values.find(_.toString.equalsIgnoreCase(name)))
}
