package kevinlee.xmas.model

import cats.derived.*
import cats.{Eq, Show}

/** Where the link of a gift has the names, and which page of the site it opens. */
enum GiftAddress derives Eq, Show {

  /** The link of the site: the first page, with the names after `#`. */
  case Current

  /** The page [[GiftAddress.Page]], with the names in the query. It is for the apps whose preview opens the first page
    * with the link of the site, for example LinkedIn and Discord. The web host receives the names.
    */
  case InQuery
}

object GiftAddress {

  /** The page of [[GiftAddress.InQuery]]. It is the same as the first page, but it does not tell an app that makes a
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
    }
  }
}
