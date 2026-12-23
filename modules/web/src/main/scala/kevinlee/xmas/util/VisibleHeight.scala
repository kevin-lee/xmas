package kevinlee.xmas.util

import org.scalajs.dom

import scala.scalajs.js

/** Gives the style sheet the height of the part of the page that the keyboard of a phone does not cover. The units of CSS,
  * for example `dvh`, do not change with the keyboard.
  */
object VisibleHeight {

  /** The name in the style sheet. */
  private val Property: String = "--visible-height"

  /** The value for the style sheet. A visitor who zooms in also sees a smaller part of the page, but then the pop-up must
    * not get smaller, so there is no value.
    */
  private[util] def valueOf(height: Double, scale: Double): String =
    if (scale > 1.01) "" else s"${Math.round(height)}px"

  /** Adds the listener once, at the start of the app. An old browser does not know the visible part. */
  def install(): Unit = {
    val viewport = js.Dynamic.global.window.visualViewport
    (viewport: Any) match {
      case target: dom.EventTarget =>
        val listener: js.Function1[dom.Event, Unit] = _ =>
          (viewport.height: Any, viewport.scale: Any) match {
            case (height: Double, scale: Double) => write(valueOf(height, scale))
            case _ => ()
          }
        target.addEventListener("resize", listener)
      case _ => ()
    }
  }

  /** An empty value removes the property. */
  private def write(value: String): Unit = dom.document.documentElement match {
    case root: dom.HTMLElement => root.style.setProperty(Property, value)
    case _ => ()
  }
}
