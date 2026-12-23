package kevinlee.xmas.util

import cats.derived.*
import cats.{Eq, Show}
import org.scalajs.dom

/** The keys of a search field that has a list of results below it. The focus stays in the field. */
object ListKeys {

  /** What a key does in the search field. */
  enum Action derives Eq, Show {

    /** The browser does what it does with the key: it types a letter, or it closes the pop-up on Escape. */
    case LeaveToBrowser
    case Ignore
    case Move(steps: Int)
    case Choose
  }

  /** `composing` is true while an input method makes a letter. Its keys are not for the list. A visitor who holds Enter
    * down to open the list must not choose a language with the same key.
    */
  private[util] def actionOf(key: String, composing: Boolean, repeated: Boolean): Action =
    if (composing) Action.LeaveToBrowser
    else
      key match {
        case "ArrowDown" => Action.Move(1)
        case "ArrowUp" => Action.Move(-1)
        case "Enter" => if (repeated) Action.Ignore else Action.Choose
        case _ => Action.LeaveToBrowser
      }

  /** The action of a key event. The up and down keys then do not move the cursor in the field. */
  def handle(event: dom.KeyboardEvent): Action = {
    val action = actionOf(event.key, EnterKey.isComposing(event), event.repeat)
    action match {
      case Action.LeaveToBrowser => ()
      case Action.Ignore | Action.Move(_) | Action.Choose => event.preventDefault()
    }
    action
  }
}
