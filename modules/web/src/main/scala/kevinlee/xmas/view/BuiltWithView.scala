package kevinlee.xmas.view

import cats.syntax.all.*
import kevinlee.xmas.app.{Model, Msg, Page, Welcome}
import kevinlee.xmas.site.{BuiltWith, StackGroup, StackItem}
import org.scalajs.dom
import tyrian.Html
import tyrian.Html.*

/** The button with the Scala logo, and the pop-up with Scala 3 and the libraries and tools that build the site.
  *
  * The pop-up is a `<dialog>`. `Browser.showDialog` shows it as a modal dialog, so the page behind it gets no click and
  * no focus, and the browser closes it on Escape.
  */
object BuiltWithView {

  /** The official Scala logo, with no changes. */
  private val ScalaLogo: String = "assets/scala-logo.svg"

  /** The button that opens the pop-up. On the gift page it is only the logo, so that it does not compete with the
    * message. The loading screen and the welcome screen have no button.
    */
  def opener(model: Model): Option[Html[Msg]] = model.shownPage.flatMap {
    case Page.Ask(_) | Page.Share(_) =>
      button("made-with", List(text(Texts.BuiltWithScala), small(text(Texts.BuiltWithStack)))).some
    case Page.Gift(_, _, _) =>
      Option.when(model.welcome =!= Welcome.Shown)(button("made-with logo-only", Nil))
  }

  private def button(classes: String, words: List[tyrian.Elem[Msg]]): Html[Msg] =
    tyrian
      .Html
      .button(
        id := Ids.BuiltWithButton,
        cls := classes,
        attribute("type", "button"),
        attribute("aria-label", Texts.BuiltWithHint),
        attribute("aria-haspopup", "dialog"),
        title := Texts.BuiltWithHint,
        onClick(Msg.OpenBuiltWith),
      )(logo :: (if (words.isEmpty) Nil else List(span(words))))
      .setKey(Ids.BuiltWithButton)

  // The text next to the logo and the label of the button tell its meaning.
  private val logo: Html[Msg] =
    img(cls := "scala-logo", src := ScalaLogo, attribute("alt", ""), attribute("draggable", "false"))

  def popUp(model: Model): Option[Html[Msg]] =
    Option.when(model.builtWithOpen)(
      tag("dialog")(
        id := Ids.BuiltWithDialog,
        cls := "built-with",
        attribute("aria-labelledby", Ids.BuiltWithTitle),
        // The browser sends `close` each time the dialog closes, also after Escape.
        onEvent("close", (_: dom.Event) => Msg.BuiltWithClosed),
        onEvent("click", (e: dom.MouseEvent) => clickIn(e.target == e.currentTarget)).noPreventDefault,
      )(
        div(cls := "built-with-panel")(
          div(cls := "built-with-head")(
            logo,
            h2(id := Ids.BuiltWithTitle)(text(Texts.BuiltWithScala)),
            tyrian
              .Html
              .button(
                cls := "built-with-close",
                attribute("type", "button"),
                attribute("aria-label", Texts.Close),
                title := Texts.Close,
                onClick(Msg.CloseBuiltWith),
              )(text("×")),
          ),
          p(text(Texts.BuiltWithIntro)),
          div(BuiltWith.byGroup.map { case (group, items) => groupView(group, items) }),
        )
      ).setKey(Ids.BuiltWithDialog)
    )

  private def groupView(group: StackGroup, items: List[StackItem]): Html[Msg] = {
    val titleId = Ids.BuiltWithDialog + "-" + group.code
    section(attribute("aria-labelledby", titleId))(
      h3(id := titleId)(text(group.label)),
      ul(items.map { item =>
        li(
          a(NewTabLink.to(item.link))(
            span(cls := "built-with-name")(text(item.name)),
            span(cls := "built-with-host")(text(item.host)),
          ),
          span(cls := "built-with-about")(text(item.about)),
        )
      }),
    )
  }

  /** A click in the dialog. `onDialog` is true when the click is on the dialog itself, which is the dark area around
    * the panel. Such a click closes the pop-up, and a click in the panel does not.
    */
  def clickIn(onDialog: Boolean): Msg = if (onDialog) Msg.CloseBuiltWith else Msg.NoOp
}
