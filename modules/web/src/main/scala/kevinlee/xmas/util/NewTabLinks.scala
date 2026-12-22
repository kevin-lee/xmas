package kevinlee.xmas.util

import kevinlee.xmas.model.LinkClick
import org.scalajs.dom

import scala.scalajs.js

/** Opens each link with `target="_blank"` with `window.open`.
  *
  * Safari on an iPhone does not open a link with `target="_blank"`. Nothing happens on a tap. But
  * Safari opens a new tab when the page calls `window.open` during the tap. The tape label of the
  * Retro Room on a phone shows this: the scene calls `window.open` in the tap, and the page opens.
  *
  * The listener must be a native listener of the browser. A Tyrian `Cmd` runs after the click
  * event is over, and then Safari does not open the tab.
  */
object NewTabLinks {

  private val listener: js.Function1[dom.MouseEvent, Unit] = e =>
    e.target match {
      case element: dom.Element =>
        Option(element.closest("a[target]")).foreach { link =>
          val click = LinkClick(
            button = e.button,
            modifier = e.metaKey || e.ctrlKey || e.shiftKey || e.altKey,
            prevented = e.defaultPrevented,
            target = Option(link.getAttribute("target")),
            href = Option(link.getAttribute("href")),
          )
          LinkClick.newTabUrl(click).foreach { url =>
            e.preventDefault()
            val _ = dom.window.open(url, "_blank", "noopener")
          }
        }
      case _ => ()
    }

  /** Adds the listener to the document once, at the start of the app. The listener runs in the
    * capture phase, before Tyrian and the router see the click.
    */
  def install(): Unit =
    dom.document.addEventListener("click", listener, useCapture = true)
}
