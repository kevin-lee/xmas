package kevinlee.xmas.view

import cats.syntax.all.*
import kevinlee.xmas.app.{Model, Msg, Page, Welcome}
import kevinlee.xmas.i18n.SiteTexts
import kevinlee.xmas.site.{BuiltWith, Site, StackGroup, StackItem, StackLogo}
import tyrian.Html
import tyrian.Html.*

/** The button with the Scala logo, and the pop-up with Scala 3 and the libraries and tools that build the site. */
object BuiltWithView {

  /** The button that opens the pop-up. On the gift page it is only the logo, so that it does not compete with the
    * message. The loading screen and the welcome screen have no button.
    */
  def opener(model: Model): Option[Html[Msg]] = model.shownPage.flatMap {
    case Page.Ask(_) | Page.Share(_) =>
      val texts = model.site.texts.builtWith
      button(texts, "made-with", List(text(texts.name), small(text(BuiltWith.Stack)))).some
    case Page.Gift(_, _, _) =>
      Option.when(model.welcome =!= Welcome.Shown)(
        button(model.site.texts.builtWith, "made-with logo-only", Nil)
      )
  }

  private def button(texts: SiteTexts.BuiltWith, classes: String, words: List[tyrian.Elem[Msg]]): Html[Msg] =
    tyrian
      .Html
      .button(
        id := Ids.BuiltWithButton,
        cls := classes,
        attribute("type", "button"),
        attribute("aria-label", texts.hint),
        attribute("aria-haspopup", "dialog"),
        title := texts.hint,
        onClick(Msg.OpenBuiltWith),
      )(logo :: (if (words.isEmpty) Nil else List(span(words))))
      .setKey(Ids.BuiltWithButton)

  // The text next to the logo and the label of the button tell its meaning.
  private val logo: Html[Msg] =
    picture(StackLogo.Scala, "scala-logo")

  private def picture(logo: StackLogo, classes: String): Html[Msg] =
    img(cls := classes, src := logo.path, attribute("alt", ""), attribute("draggable", "false"))

  def popUp(model: Model): Option[Html[Msg]] = {
    val texts = model.site.texts.builtWith
    Option.when(model.builtWithOpen)(
      PopUpView.view(
        PopUpView.Frame(
          id = Ids.BuiltWithDialog,
          titleId = Ids.BuiltWithTitle,
          classes = "built-with",
          title = texts.name,
          closeLabel = texts.close,
          close = Msg.CloseBuiltWith,
          closed = Msg.BuiltWithClosed,
        ),
        logo.some,
      )(
        List(
          p(text(texts.intro)),
          sourceLink(texts),
          div(BuiltWith.byGroup.map { case (group, items) => groupView(model.site.texts, group, items) }),
        )
      )
    )
  }

  private def sourceLink(texts: SiteTexts.BuiltWith): Html[Msg] =
    a((cls := "built-with-source") :: NewTabLink.to(Site.Repository))(
      picture(StackLogo.GitHub, "built-with-source-logo"),
      span(text(texts.source)),
    )

  private def groupView(texts: SiteTexts, group: StackGroup, items: List[StackItem]): Html[Msg] = {
    val titleId = Ids.BuiltWithDialog + "-" + group.code
    section(attribute("aria-labelledby", titleId))(
      h3(id := titleId)(text(group.label(texts.builtWith))),
      ul(items.map { item =>
        li(
          a(NewTabLink.to(item.link))(
            picture(item.logo, "built-with-logo"),
            span(cls := "built-with-name")(text(item.name)),
            span(cls := "built-with-host")(text(item.host)),
          ),
          span(cls := "built-with-about")(text(item.about(texts.libraries))),
        )
      }),
    )
  }
}
