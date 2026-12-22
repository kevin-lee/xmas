package kevinlee.xmas.model

import cats.syntax.all.*

/** A click on a link, with only the values that decide who opens the page.
  *
  * @param button the mouse button: 0 is the main button. A tap on a touch screen is 0 too.
  * @param modifier true when the visitor holds Cmd, Ctrl, Shift or Alt.
  * @param prevented true when other code already stopped the normal action of the click.
  * @param target the `target` of the link, if it has one.
  * @param href the `href` of the link, if it has one.
  */
final case class LinkClick(
  button: Int,
  modifier: Boolean,
  prevented: Boolean,
  target: Option[String],
  href: Option[String],
)

object LinkClick {

  /** The address that the page opens with `window.open` in a new tab, or nothing when the browser
    * does its normal action.
    *
    * Safari on an iPhone does not open a link with `target="_blank"`, but it opens a new tab from
    * `window.open` during the click. So the page opens each such link itself. A click with a
    * modifier key or with another button keeps the normal action, so that the visitor can still
    * open the link in a background tab or a new window.
    */
  def newTabUrl(click: LinkClick): Option[String] =
    if (click.button === 0 && !click.modifier && !click.prevented && click.target.exists(_ === "_blank"))
      click.href.filter(href => href.startsWith("https://") || href.startsWith("http://"))
    else none[String]
}
