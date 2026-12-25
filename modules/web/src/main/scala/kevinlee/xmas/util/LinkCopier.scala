package kevinlee.xmas.util

import cats.syntax.all.*
import kevinlee.xmas.app.LinkCopy
import org.scalajs.dom

import scala.scalajs.js
import scala.util.Try

/** Copies the text of an input when the visitor presses a button with the attribute [[InputId]].
  *
  * Some browsers on a phone do not have the clipboard of the page or refuse it, for example with no HTTPS or inside
  * another app. An older way to copy then works, but a browser can allow it only during the tap. So the listener is a
  * native listener of the browser, as in [[NewTabLinks]], and it starts both ways before the tap is over. It tells the
  * result with an event on the document, which has the id of the input, and `Main` makes a message of it.
  */
object LinkCopier {

  /** The attribute of the button. Its value is the id of the input with the text. */
  val InputId: String = "data-copies"

  /** The events of the result. */
  val Copied: String   = "xmas-link-copied"
  val Selected: String = "xmas-link-selected"

  /** Starts both ways to copy at once. The text is the same, so it does no harm when both succeed. */
  private[util] def copy(modern: Option[() => js.Promise[Unit]], older: () => Boolean)(done: LinkCopy => Unit): Unit = {
    val copied  = Try(older()).getOrElse(false)
    val promise = modern.flatMap(start => Try(start()).toOption)
    promise.fold(done(if (copied) LinkCopy.Copied else LinkCopy.Selected)) { answer =>
      val accepted: js.Function1[Unit, Unit | js.Thenable[Unit]] = _ => done(LinkCopy.Copied)
      val refused: js.Function1[Any, Unit | js.Thenable[Unit]]   =
        _ => done(if (copied) LinkCopy.Copied else LinkCopy.Selected)
      val _                                                      = answer.`then`[Unit](accepted, refused)
    }
  }

  /** The clipboard of the browser. A page with no HTTPS and some browsers inside other apps do not have it. */
  private def clipboard(text: String): Option[() => js.Promise[Unit]] = {
    val value = js.Dynamic.global.navigator.clipboard
    Option
      .when(!js.isUndefined(value) && js.typeOf(value.writeText) === "function")(() =>
        value.writeText(text).asInstanceOf[js.Promise[Unit]] // scalafix:ok DisableSyntax.asInstanceOf
      )
  }

  /** Selects the text and copies the selection. */
  private def copySelection(input: dom.HTMLInputElement): Boolean = {
    input.focus()
    // Safari on an iPhone selects nothing with `select`.
    input.setSelectionRange(0, input.value.length)
    dom.document.execCommand("copy", showUI = false, value = "")
  }

  /** After a copy, the selection goes away. After a refusal it stays, so that the visitor can copy it by hand. */
  private def finish(input: dom.HTMLInputElement, result: LinkCopy): Unit = {
    if (result === LinkCopy.Copied) {
      input.setSelectionRange(0, 0)
      input.blur()
    } else ()
    tell(result, input.id)
  }

  private def tell(result: LinkCopy, inputId: String): Unit = {
    val name = result match {
      case LinkCopy.Copied => Copied.some
      case LinkCopy.Selected => Selected.some
      case LinkCopy.Ready => none[String]
    }
    name.foreach { event =>
      dom.document.dispatchEvent(new dom.CustomEvent(event, new dom.CustomEventInit { detail = inputId }))
    }
  }

  private val listener: js.Function1[dom.MouseEvent, Unit] = e =>
    e.target match {
      case element: dom.Element =>
        Option(element.closest("[" + InputId + "]"))
          .flatMap(button => Option(dom.document.getElementById(button.getAttribute(InputId))))
          .foreach {
            case input: dom.HTMLInputElement =>
              copy(clipboard(input.value), () => copySelection(input))(finish(input, _))
            case _ => ()
          }
      case _ => ()
    }

  /** Adds the listener to the document once, at the start of the app. */
  def install(): Unit = dom.document.addEventListener("click", listener)
}
