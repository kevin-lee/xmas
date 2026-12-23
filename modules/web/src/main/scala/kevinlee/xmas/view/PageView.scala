package kevinlee.xmas.view

import cats.syntax.all.*
import kevinlee.xmas.app.*
import kevinlee.xmas.message.{GiftBox, MessageLine}
import kevinlee.xmas.model.{GiftCard, Greeting}
import kevinlee.xmas.site.Site
import kevinlee.xmas.util.{EnterKey, LinkCopier}
import org.scalajs.dom
import tyrian.{Elem, Html}
import tyrian.Html.*

/** The pages of the site over the 3D room: the form, the link to share, and the gift. */
object PageView {

  def view(model: Model): Html[Msg] = {
    val flat = model.room === RoomState.Missing
    div(cls := (if (flat) "app flat" else "app"))(
      // The room stays while the pages change, so it has a stable key.
      (if (flat) tyrian.Empty
       else
         div(
           id := Ids.Room,
           attribute("role", "img"),
           attribute(
             "aria-label",
             "A living room at Christmas night, with a tree in the middle and a big gift box in front of it",
           ),
         )().setKey("room")),
      model.shownPage.fold[Elem[Msg]](tyrian.Empty) {
        case Page.Ask(broken) => ask(model.form, broken).setKey("ask")
        case Page.Share(link) => share(link, model.capabilities.exists(_.canShare)).setKey("share")
        case Page.Gift(card, _, _) if model.welcome === Welcome.Shown => welcome(card).setKey("welcome")
        case Page.Gift(card, box, settled) => gift(model, card, box, settled, flat).setKey("gift")
      },
      BuiltWithView.opener(model).getOrElse(tyrian.Empty),
      BuiltWithView.popUp(model).getOrElse(tyrian.Empty),
    )
  }

  // --- the form --------------------------------------------------------------------------------------

  private def ask(form: GiftForm, broken: Boolean): Html[Msg] = {
    val notice =
      if (broken)
        p(cls := "notice", attribute("role", "alert"))(
          text("This link is not complete. Ask the sender for the link again, or make a new gift here.")
        )
      else tyrian.Empty
    tag("form")(
      cls := "card",
      attribute("novalidate", ""),
      attribute("autocomplete", "off"),
      onEvent("submit", (_: dom.Event) => Msg.WrapGift).usePreventDefault,
    )(
      notice,
      h1(text("Send a Christmas message")),
      p(cls := "lead")(text("It waits in a gift box under the tree.")),
      field(
        Ids.From,
        "From",
        "Your name",
        form.from,
        Option.when(form.checked && form.sender.isEmpty)("Enter your name."),
        "next",
        Ids.To,
        Msg.FromTyped.apply,
      ),
      field(
        Ids.To,
        "To (optional)",
        "Their name",
        form.to,
        none[String],
        "done",
        Ids.greeting(form.greeting),
        Msg.ToTyped.apply,
      ),
      greetings(form),
      button(cls := "main", attribute("type", "submit"))(text("Wrap the gift")),
    )
  }

  /** `enterLabel` is the label of the Enter key on the keyboard of a phone. With a name in the field, Enter goes
    * to the input with the id `next`, see [[EnterKey]].
    */
  private def field(
    fieldId: String,
    name: String,
    hint: String,
    content: String,
    error: Option[String],
    enterLabel: String,
    next: String,
    msg: String => Msg,
  ): Html[Msg] = {
    val errorId    = fieldId + "-error"
    val attributes = List[tyrian.Attr[Msg]](
      id := fieldId,
      attribute("type", "text"),
      attribute("placeholder", hint),
      attribute("aria-describedby", errorId),
      attribute("aria-invalid", error.isDefined.toString),
      attribute("enterkeyhint", enterLabel),
      attribute(EnterKey.NextId, next),
      value := content,
      onInput(msg),
    )
    div(cls := "field")(
      label(attribute("for", fieldId))(text(name)),
      input(attributes),
      span(id := errorId, cls := "error", attribute("role", "alert"))(text(error.getOrElse(""))),
    )
  }

  /** The 2 ways to start the message, each with the real name. With no name there is no choice. */
  private def greetings(form: GiftForm): Html[Msg] = {
    val choices = form
      .receiver
      .fold(List(p(text("Merry Christmas"))))(name =>
        Greeting.all.map { greeting =>
          val radio = List[tyrian.Attr[Msg]](
            id := Ids.greeting(greeting),
            attribute("type", "radio"),
            attribute("name", "greeting"),
            value := greeting.code,
            checked(form.greeting === greeting),
            onChange(_ => Msg.GreetingChosen(greeting)),
          )
          label(input(radio), span(text(greeting.line(name.value))))
        }
      )
    fieldset(cls := "greet")(legend(text("The message starts with")) :: choices)
  }

  // --- the link ---------------------------------------------------------------------------------------

  private def share(link: SharedLink, canShare: Boolean): Html[Msg] =
    section(cls := "card", attribute("aria-labelledby", Ids.ShareTitle))(
      h1(id := Ids.ShareTitle, attribute("tabindex", "-1"))(text(Texts.ready(link.card))),
      p(cls := "lead")(text("Send the link, or let them scan the code.")),
      link
        .qr
        .fold[Html[Msg]](div(cls := "qr")())(picture =>
          img(cls := "qr", src := picture, attribute("alt", "QR code of the link"))
        ),
      div(cls := "link")(
        input(
          id := Ids.ShareUrl,
          attribute("type", "text"),
          attribute("readonly", ""),
          attribute("aria-label", "Link to share"),
          value := link.url,
        ),
        // `LinkCopier` copies the link during the click.
        button(attribute("type", "button"), attribute(LinkCopier.InputId, Ids.ShareUrl))(
          text(link.copy match {
            case LinkCopy.Ready => "Copy"
            case LinkCopy.Copied => "Copied"
            case LinkCopy.Selected => "Selected"
          })
        ),
      ),
      div(cls := "row")(
        List(button(attribute("type", "button"), onClick(Msg.SaveQr))(text("Save QR code"))) ++
          Option.when(canShare)(button(attribute("type", "button"), onClick(Msg.ShareLink))(text("Share"))).toList
      ),
      button(cls := "main", attribute("type", "button"), onClick(Msg.VisitGift))(text("See what they will see")),
      button(cls := "plain", attribute("type", "button"), onClick(Msg.ChangeNames))(text("Change the names")),
    )

  // --- the gift ----------------------------------------------------------------------------------------

  /** The first click of the visitor, anywhere on this screen, starts the music and shows the room. */
  private def welcome(card: GiftCard): Html[Msg] =
    div(cls := "welcome", onClick(Msg.EnterRoom))(
      List.fill(Site.SnowLayers)(div(cls := "wait-snow")()) ++ List(
        // The same tree as on the loading screen, see `loading.css`.
        div(cls := "wait-tree", attribute("aria-hidden", "true"))(
          span(cls := "wait-star")() :: List.fill(Site.TreeLights)(span(cls := "wait-light")())
        ),
        h1(text(Texts.christmasMessageFor(card))),
        button(attribute("type", "button"))(text("Enter")),
      )
    )

  private def gift(model: Model, card: GiftCard, box: GiftBox, settled: Boolean, flat: Boolean): Html[Msg] = {
    val lines = MessageLine.of(card).map(_.text)
    val done  = box.isOpen && settled
    div(cls := "gift")(
      tag("nav")(cls := "menu", attribute("aria-label", "Menu"))(
        if (model.preview.isDefined)
          button(attribute("type", "button"), onClick(Msg.BackToLink))(text("Back to the link"))
        else button(attribute("type", "button"), onClick(Msg.SendYourOwn))(text("Send your own message"))
      ) ::
        PlayerView.view(model).toList ++ List[Html[Msg]](
          // The letters are pictures in the 3D room, so a screen reader gets the message from here. With
          // no 3D room, this text is the page.
          div(cls := (if (flat) "card letter" else "sr"), attribute("aria-live", "polite"))(
            if (done) lines.map(line => p(text(line)))
            else if (flat) List(h1(text(Texts.christmasMessageFor(card))))
            else Nil
          ),
          tag("nav")(cls := "bar")(
            button(id := Ids.GiftButton, attribute("type", "button"), onClick(Msg.ToggleGift))(
              text(if (box.isOpen) "Put the message back" else "Open the gift")
            )
          ),
        )
    )
  }
}
