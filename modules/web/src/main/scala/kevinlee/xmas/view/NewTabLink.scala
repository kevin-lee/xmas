package kevinlee.xmas.view

import kevinlee.xmas.app.Msg
import tyrian.Html.*

object NewTabLink {

  /** The attributes of a link that opens `address` in a new tab.
    *
    * Tyrian stops the click on a link with no click handler of its own and opens the page later, and
    * Safari on iOS blocks a new tab that does not open from the tap itself. So the link has a
    * handler that does not stop the click, and `NewTabLinks` opens the page during the click.
    */
  def to(address: String): List[tyrian.Attr[Msg]] = List(
    href := address,
    target := "_blank",
    attribute("rel", "noopener noreferrer"),
    onClick(Msg.NoOp).noPreventDefault,
  )
}
