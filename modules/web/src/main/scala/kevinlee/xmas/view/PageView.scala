package kevinlee.xmas.view

import cats.syntax.all.*
import kevinlee.xmas.app.*
import kevinlee.xmas.i18n.{Language, Languages, SiteLanguage, SiteTexts}
import kevinlee.xmas.message.{GiftBox, MessageFont, MessageLine, TextRole}
import kevinlee.xmas.model.{GiftCard, PersonName}
import kevinlee.xmas.site.Site
import kevinlee.xmas.util.{EnterKey, LinkCopier}
import org.scalajs.dom
import tyrian.{Elem, Html}
import tyrian.Html.*

/** The pages of the site over the 3D room: the form, the link to share, and the gift. */
object PageView {

  def view(model: Model): Html[Msg] = {
    val flat  = model.room === RoomState.Missing
    val texts = model.site.texts
    div(cls := (if (flat) "app flat" else "app"))(
      // The room stays while the pages change, so it has a stable key.
      (if (flat) tyrian.Empty
       else
         div(
           id := Ids.Room,
           attribute("role", "img"),
           attribute("aria-label", texts.page.room),
         )().setKey("room")),
      model.shownPage.fold[Elem[Msg]](tyrian.Empty) {
        case Page.Ask(broken) => div(siteLanguages(model.site), ask(texts.form, model.form, broken)).setKey("ask")
        case Page.Share(link) =>
          div(siteLanguages(model.site), share(texts, link, model.capabilities.exists(_.canShare))).setKey("share")
        case Page.Gift(card, _, _) if model.welcome === Welcome.Shown => welcome(texts, card).setKey("welcome")
        case Page.Gift(card, box, settled) => gift(model, card, box, settled, flat).setKey("gift")
      },
      BuiltWithView.opener(model).getOrElse(tyrian.Empty),
      BuiltWithView.popUp(model).getOrElse(tyrian.Empty),
      LanguagesView.popUp(model).getOrElse(tyrian.Empty),
    )
  }

  // --- the languages ---------------------------------------------------------------------------------

  /** The switch for the language of the site. Each language has its own name. */
  private def siteLanguages(site: SiteLanguage): Html[Msg] =
    div(cls := "languages")(
      select(
        id := Ids.SiteLanguage,
        attribute("aria-label", site.texts.page.language),
        onChange(code => SiteLanguage.parse(code).fold(Msg.NoOp)(Msg.SiteLanguageChosen.apply)),
      )(
        Languages
          .sites
          .map(_.language)
          .map(language =>
            option(
              value := language.code,
              attribute("lang", language.code),
              selected(language === site.language),
            )(text(language.nativeName))
          )
      )
    )

  // --- the form --------------------------------------------------------------------------------------

  private def ask(texts: SiteTexts.Form, form: GiftForm, broken: Boolean): Html[Msg] = {
    val notice =
      if (broken)
        p(cls := "notice", attribute("role", "alert"))(
          text(texts.brokenLink)
        )
      else tyrian.Empty
    tag("form")(
      cls := "card",
      // The browser never opens this address. With no `action`, the address of the form is the address of the page. After
      // a link that nobody can read, that address still has the names, and the Google tag sends the address of a form.
      attribute("action", "./"),
      attribute("novalidate", ""),
      attribute("autocomplete", "off"),
      onEvent("submit", (_: dom.Event) => Msg.WrapGift).usePreventDefault,
    )(
      notice,
      h1(text(texts.title)),
      p(cls := "lead")(text(texts.lead)),
      field(
        Ids.From,
        texts.from,
        texts.fromHint,
        form.from,
        Option.when(form.checked && form.sender.isEmpty)(texts.fromMissing),
        // To is off when the gift has no name, and then it cannot get the focus.
        List(attribute(EnterKey.NextId, if (form.withoutName) Ids.WithoutName else Ids.To)),
        Msg.FromTyped.apply,
      )(),
      field(
        Ids.To,
        texts.to,
        texts.toHint,
        if (form.withoutName) "" else form.to,
        Option.when(form.checked && form.receiverMissing)(texts.toMissing),
        List(
          attribute(EnterKey.NextId, Ids.MessageLanguage),
          attribute(EnterKey.NextIdWhenEmpty, Ids.WithoutName),
          disabled(form.withoutName),
        ),
        Msg.ToTyped.apply,
      )(withoutName(texts, form.withoutName)),
      LanguagesView.opener(texts, form.language),
      greetings(texts, form),
      button(id := Ids.Wrap, cls := "main", attribute("type", "submit"))(text(texts.submit)),
    )
  }

  /** The sender selects it to send a gift with no name, so that nobody skips To by mistake. */
  private def withoutName(texts: SiteTexts.Form, selected: Boolean): Html[Msg] =
    label(cls := "without-name")(
      input(
        id := Ids.WithoutName,
        attribute("type", "checkbox"),
        attribute(EnterKey.NextId, Ids.MessageLanguage),
        checked(selected),
        onEvent("change", (event: dom.Event) => withoutNameIn(event)),
      ),
      span(text(texts.withoutName)),
    )

  private def withoutNameIn(event: dom.Event): Msg = event.target match {
    case box: dom.HTMLInputElement => Msg.WithoutNameSet(box.checked)
    case _ => Msg.NoOp
  }

  /** A name. `more` are the attributes of this input, for example where Enter goes, see [[EnterKey]]. `below` is between
    * the input and its error.
    */
  private def field(
    fieldId: String,
    name: String,
    hint: String,
    content: String,
    error: Option[String],
    more: List[tyrian.Attr[Msg]],
    msg: String => Msg,
  )(below: Html[Msg]*): Html[Msg] = {
    val errorId    = fieldId + "-error"
    val attributes = List[tyrian.Attr[Msg]](
      id := fieldId,
      attribute("type", "text"),
      attribute("placeholder", hint),
      attribute("aria-describedby", errorId),
      attribute("aria-invalid", error.isDefined.toString),
      // The label of the Enter key on the keyboard of a phone.
      attribute("enterkeyhint", "next"),
      value := content,
      onInput(msg),
    )
    div(cls := "field")(
      List(label(attribute("for", fieldId))(text(name)), input(attributes ++ more)) ++ below.toList ++
        List(span(id := errorId, cls := "error", attribute("role", "alert"))(text(error.getOrElse(""))))
    )
  }

  /** The language, the direction and the font of a text of a message. */
  private def written(language: Language, names: List[PersonName]): List[tyrian.Attr[Msg]] =
    List(
      attribute("lang", language.code),
      attribute("dir", language.direction.code),
      styles("font-family" -> MessageFont.of(language, names).stack),
    )

  /** The ways to start the message in its language, each with the real name. With no name there is no choice. */
  private def greetings(texts: SiteTexts.Form, form: GiftForm): Html[Msg] = {
    val attributes = written(form.language, form.sender.toList ++ form.receiver.toList)
    val choices    = form
      .receiver
      .fold(List(p(attributes)(text(form.language.message.christmas.plain))))(name =>
        form.language.message.greetings.toList.map { greeting =>
          val radio = List[tyrian.Attr[Msg]](
            id := Ids.greeting(greeting),
            attribute("type", "radio"),
            attribute("name", "greeting"),
            // The sender sees the whole form before the button submits it.
            attribute(EnterKey.NextId, Ids.Wrap),
            value := greeting.id,
            checked(form.greeting === greeting),
            onChange(_ => Msg.GreetingChosen(greeting)),
          )
          label(input(radio), span(attributes)(text(greeting.text.fill(name.value))))
        }
      )
    fieldset(cls := "greet")(legend(text(texts.greeting)) :: choices)
  }

  /** The style sheet gives To and From their colors. The other lines have the color of the page. */
  private def colorOf(role: TextRole): Option[tyrian.Attr[Msg]] = role match {
    case TextRole.To => (cls := "message-to").some
    case TextRole.From => (cls := "message-from").some
    case TextRole.Plain => none[tyrian.Attr[Msg]]
  }

  /** The title of a card about a gift. It is To when it has the name of the receiver. */
  private def title(card: GiftCard, words: String, more: List[tyrian.Attr[Msg]]): Html[Msg] =
    h1(more ++ colorOf(if (card.to.isDefined) TextRole.To else TextRole.Plain).toList)(text(words))

  // --- the link ---------------------------------------------------------------------------------------

  private def copyText(texts: SiteTexts.Link, copy: LinkCopy): String = copy match {
    case LinkCopy.Ready => texts.copy
    case LinkCopy.Copied => texts.copied
    case LinkCopy.Selected => texts.selected
  }

  /** The button that copies the other link, with the apps that it is for and its note. It is small text at the end of the
    * card, so that nobody takes it for the button that copies the link of the site. The address shows only when the
    * browser refused to copy it.
    */
  private def otherLink(texts: SiteTexts.Link, other: OtherLink): Html[Msg] =
    div(cls := "other-link")(
      input(
        id := Ids.OtherUrl,
        cls := (other.copy match {
          case LinkCopy.Selected => "other-url"
          case LinkCopy.Ready | LinkCopy.Copied => "sr"
        }),
        attribute("type", "text"),
        attribute("readonly", ""),
        attribute("tabindex", "-1"),
        attribute("aria-label", texts.previewOnly),
        value := other.url,
      ),
      p(id := Ids.OtherTitle, cls := "other-title")(text(texts.previewOnly)),
      button(
        attribute("type", "button"),
        attribute(LinkCopier.InputId, Ids.OtherUrl),
        attribute("aria-describedby", Ids.OtherTitle + " " + Ids.OtherNote),
      )(text(copyText(texts, other.copy))),
      p(id := Ids.OtherNote)(text(texts.previewNote)),
    )

  private def share(site: SiteTexts, link: SharedLink, canShare: Boolean): Html[Msg] = {
    val texts = site.link
    section(cls := "card", attribute("aria-labelledby", Ids.ShareTitle))(
      List[Html[Msg]](
        title(link.card, Texts.readyFor(site, link.card), List(id := Ids.ShareTitle, attribute("tabindex", "-1"))),
        p(cls := "lead")(text(texts.lead)),
        link
          .qr
          .fold[Html[Msg]](div(cls := "qr")())(picture =>
            img(cls := "qr", src := picture, attribute("alt", texts.qrCode))
          ),
        div(cls := "link")(
          input(
            id := Ids.ShareUrl,
            attribute("type", "text"),
            attribute("readonly", ""),
            attribute("aria-label", texts.address),
            value := link.url,
          ),
          // `LinkCopier` copies the link during the click.
          button(attribute("type", "button"), attribute(LinkCopier.InputId, Ids.ShareUrl))(
            text(copyText(texts, link.copy))
          ),
        ),
        div(cls := "row")(
          List(button(attribute("type", "button"), onClick(Msg.SaveQr))(text(texts.saveQrCode))) ++
            Option.when(canShare)(button(attribute("type", "button"), onClick(Msg.ShareLink))(text(texts.share))).toList
        ),
        button(cls := "main", attribute("type", "button"), onClick(Msg.VisitGift))(text(texts.visit)),
        button(cls := "plain", attribute("type", "button"), onClick(Msg.ChangeNames))(text(texts.changeNames)),
        otherLink(texts, link.other),
      )
    )
  }

  // --- the gift ----------------------------------------------------------------------------------------

  /** The first click of the visitor, anywhere on this screen, starts the music and shows the room. */
  private def welcome(texts: SiteTexts, card: GiftCard): Html[Msg] =
    div(cls := "welcome", onClick(Msg.EnterRoom))(
      List.fill(Site.SnowLayers)(div(cls := "wait-snow")()) ++ List(
        // The same tree as on the loading screen, see `loading.css`.
        div(cls := "wait-tree", attribute("aria-hidden", "true"))(
          span(cls := "wait-star")() :: List.fill(Site.TreeLights)(span(cls := "wait-light")())
        ),
        h1(text(Texts.headingFor(texts, card))),
        button(attribute("type", "button"))(text(texts.gift.enter)),
      )
    )

  private def gift(model: Model, card: GiftCard, box: GiftBox, settled: Boolean, flat: Boolean): Html[Msg] = {
    val texts = model.site.texts
    val lines = MessageLine.of(card)
    val done  = box.isOpen && settled
    div(cls := (if (box.isOpen) "gift open" else "gift"))(
      tag("nav")(cls := "menu", attribute("aria-label", texts.gift.menu))(
        if (model.preview.isDefined)
          button(attribute("type", "button"), onClick(Msg.BackToLink))(text(texts.gift.backToLink))
        else button(attribute("type", "button"), onClick(Msg.SendYourOwn))(text(texts.gift.sendYourOwn)),
        siteLanguages(model.site),
      ) ::
        PlayerView.view(model).toList ++ List[Html[Msg]](
          // The letters are pictures in the 3D room, so a screen reader gets the message from here. With
          // no 3D room, this text is the page.
          div(cls := (if (flat) "card letter" else "sr"), attribute("aria-live", "polite"))(
            if (done) {
              val attributes = written(card.language, card.from :: card.to.toList.map(_.name))
              lines.map(line => p(attributes ++ colorOf(line.role).toList)(text(line.text)))
            } else if (flat) List(title(card, Texts.headingFor(texts, card), Nil))
            else Nil
          ),
          tag("nav")(cls := "bar")(
            button(
              id := Ids.GiftButton,
              cls := "gift-button",
              attribute("type", "button"),
              onClick(Msg.ToggleGift),
            )(
              span(cls := "gift-icon", attribute("aria-hidden", "true"))(),
              text(if (box.isOpen) texts.gift.close else texts.gift.open),
            )
          ),
        )
    )
  }
}
