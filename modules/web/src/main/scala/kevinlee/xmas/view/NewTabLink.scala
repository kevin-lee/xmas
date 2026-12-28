package kevinlee.xmas.view

import kevinlee.xmas.app.Msg
import tyrian.Html.*

object NewTabLink {

  /** The attributes of a link that opens `address` in a new tab.
    *
    * Tyrian stops the click on a link with no `target` and gives its address to the router. This link has a `target`,
    * so Tyrian does not stop the click, and `NewTabLinks` opens the page during the click.
    */
  def to(address: String): List[tyrian.Attr[Msg]] = List(
    href := address,
    target := "_blank",
    attribute("rel", "noopener noreferrer"),
  )
}
