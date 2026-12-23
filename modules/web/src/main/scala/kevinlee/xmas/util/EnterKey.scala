package kevinlee.xmas.util

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.xmas.model.PersonName
import org.scalajs.dom

import scala.scalajs.js

/** Moves the focus to the next input of a form when the visitor presses Enter in an input that has a name in it, or in a
  * selected checkbox or greeting, and the attribute [[NextId]]. An input with [[NextIdWhenEmpty]] also moves it with no name in it. In
  * any other input, the browser submits the form as usual.
  *
  * The listener is a native listener of the browser, as in [[LinkCopier]], so the focus moves before the key event is
  * over. A phone can refuse to keep its keyboard open when the focus moves later.
  */
object EnterKey {

  /** The attribute of an input. Its value is the id of the next input. */
  val NextId: String = "data-enter-next"

  /** The attribute of an input that can stay empty. Its value is the id of the next input when no name is in it. */
  val NextIdWhenEmpty: String = "data-enter-next-empty"

  /** What Enter does in an input. */
  enum Action derives Eq, Show {

    /** The browser does what it does with Enter: it submits the form, or it finishes a letter of an input method. */
    case LeaveToBrowser
    case Ignore
    case MoveTo(id: String)
  }

  /** `composing` is true while an input method, for example the Korean one, makes a letter. Enter then finishes the
    * letter. `repeated` is true when the visitor holds the key down. It must not go through all inputs and submit the
    * form.
    */
  private[util] def actionOf(composing: Boolean, repeated: Boolean, next: Option[String]): Action =
    if (composing) Action.LeaveToBrowser
    else if (repeated) Action.Ignore
    else next.fold(Action.LeaveToBrowser)(Action.MoveTo.apply)

  /** The next input: `next` when `typed` has a name, and `whenEmpty` when it does not. The text comes from the input and
    * not from the model, because the visitor can press Enter before the application draws the page for the last letter.
    */
  private[util] def nextOf(next: Option[String], whenEmpty: Option[String], typed: String): Option[String] =
    if (PersonName.fromInput(typed).isDefined) next else whenEmpty

  /** Safari ends the composition before it sends the key event, but the event then has this old key code. */
  private val ComposingKeyCode: Int = 229

  /** Whether the key is for an input method, for example the Korean one, that makes a letter. */
  private[util] def isComposing(event: dom.KeyboardEvent): Boolean =
    event.isComposing || event.keyCode === ComposingKeyCode

  /** The text in an input. A checkbox always has a value, but it counts only when the checkbox is selected. */
  private def typedIn(input: dom.HTMLInputElement): String =
    if (input.`type` === "checkbox" && !input.checked) "" else input.value

  private def nextOf(input: dom.HTMLInputElement): Option[String] = nextOf(
    Option(input.getAttribute(NextId)),
    Option(input.getAttribute(NextIdWhenEmpty)),
    typedIn(input),
  )

  private def run(event: dom.KeyboardEvent, action: Action): Unit = action match {
    case Action.LeaveToBrowser => ()
    case Action.Ignore => event.preventDefault()
    case Action.MoveTo(id) =>
      event.preventDefault()
      // The greetings are not on the page until the application draws it with the name. Enter does nothing until then.
      dom.document.getElementById(id) match {
        case next: dom.HTMLElement => next.focus()
        case _ => ()
      }
  }

  private val listener: js.Function1[dom.KeyboardEvent, Unit] = e =>
    e.target match {
      case input: dom.HTMLInputElement if e.key === "Enter" && Option(input.form).isDefined =>
        run(e, actionOf(isComposing(e), e.repeat, nextOf(input)))
      // The browser clicks a button again and again while the visitor holds Enter down, also when the focus came to it
      // with the same press. That must not open the pop-up with the languages or submit the form.
      case button: dom.HTMLButtonElement if e.key === "Enter" && Option(button.form).isDefined =>
        run(e, actionOf(isComposing(e), e.repeat, none))
      case _ => ()
    }

  /** Adds the listener to the document once, at the start of the app. */
  def install(): Unit = dom.document.addEventListener("keydown", listener)
}
