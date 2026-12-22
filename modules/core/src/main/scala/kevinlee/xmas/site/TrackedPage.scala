package kevinlee.xmas.site

import cats.derived.*
import cats.{Eq, Show}

/** A page as Google Analytics sees it. The address and the title of the real gift page have the names of people, and
  * nobody may send those to Google. So this type has no place for a name, and the analytics get only its fixed texts.
  */
enum TrackedPage derives Eq, Show {

  /** The page that asks for the names. */
  case Form

  /** The page with the link and the QR code. */
  case Link

  /** The room with a gift. */
  case Gift

  /** The form, for a visitor whose link nobody can read. */
  case BrokenLink
}

object TrackedPage {

  val all: List[TrackedPage] = TrackedPage.values.toList

  extension (page: TrackedPage) {

    /** The last part of the address. No such page is on the web host, it is only a name for the reports. */
    def path: String = page match {
      case TrackedPage.Form => ""
      case TrackedPage.Link => "share"
      case TrackedPage.Gift => "gift"
      case TrackedPage.BrokenLink => "broken-link"
    }

    def title: String = page match {
      case TrackedPage.Form => Site.Title
      case TrackedPage.Link => "Share the link"
      case TrackedPage.Gift => "A gift"
      case TrackedPage.BrokenLink => "A broken link"
    }

    /** The address for the reports. `base` is the address of the site with no `#` part. */
    def address(base: String): String = base.take(base.lastIndexOf("/") + 1) + page.path
  }
}
