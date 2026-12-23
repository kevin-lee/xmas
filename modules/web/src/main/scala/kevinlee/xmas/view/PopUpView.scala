package kevinlee.xmas.view

import kevinlee.xmas.app.Msg
import org.scalajs.dom
import tyrian.{Elem, Html}
import tyrian.Html.*

/** The frame of a pop-up: a title, a close button and the content.
  *
  * The pop-up is a `<dialog>`. `Browser.showDialog` shows it as a modal dialog, so the page behind it gets no click and
  * no focus, and the browser closes it on Escape.
  */
object PopUpView {

  /** `classes` are the classes of this pop-up. `close` asks the browser to close it, and `closed` tells that the browser
    * did it.
    */
  final case class Frame(
    id: String,
    titleId: String,
    classes: String,
    title: String,
    closeLabel: String,
    close: Msg,
    closed: Msg,
  )

  def view(frame: Frame, logo: Option[Html[Msg]])(content: List[Elem[Msg]]): Html[Msg] =
    tag("dialog")(
      id := frame.id,
      cls := "pop-up " + frame.classes,
      attribute("aria-labelledby", frame.titleId),
      // The browser sends `close` each time the dialog closes, also after Escape.
      onEvent("close", (_: dom.Event) => frame.closed),
      onEvent("click", (e: dom.MouseEvent) => clickIn(e.target == e.currentTarget, frame.close)).noPreventDefault,
    )(
      div(cls := "pop-up-panel")(
        div(cls := "pop-up-head")(
          logo.toList ++ List(
            h2(id := frame.titleId)(text(frame.title)),
            button(
              cls := "pop-up-close",
              attribute("type", "button"),
              attribute("aria-label", frame.closeLabel),
              title := frame.closeLabel,
              onClick(frame.close),
            )(text("×")),
          )
        ) :: content
      )
    ).setKey(frame.id)

  /** A click in the dialog. `onDialog` is true when the click is on the dialog itself, which is the dark area around
    * the panel. Such a click closes the pop-up, and a click in the panel does not.
    */
  def clickIn(onDialog: Boolean, close: Msg): Msg = if (onDialog) close else Msg.NoOp
}
