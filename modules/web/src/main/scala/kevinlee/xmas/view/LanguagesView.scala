package kevinlee.xmas.view

import cats.syntax.all.*
import kevinlee.xmas.app.*
import kevinlee.xmas.i18n.{Language, SiteTexts}
import kevinlee.xmas.util.{LanguageNames, ListKeys}
import org.scalajs.dom
import tyrian.{Elem, Html}
import tyrian.Html.*

/** The language of the message: the button in the form, and the pop-up with the search and the list.
  *
  * The focus stays in the search. The arrow keys move a mark in the list, and Enter chooses the language with the mark. A
  * screen reader follows the mark with `aria-activedescendant`. The pop-up is not in the form, so Enter in the search
  * does not submit the form.
  */
object LanguagesView {

  private val LabelId: String = Ids.MessageLanguage + "-label"

  /** A screen reader reads the label and then the chosen language. */
  def opener(texts: SiteTexts.Form, chosen: Language): Html[Msg] =
    div(cls := "choice")(
      label(id := LabelId, attribute("for", Ids.MessageLanguage))(text(texts.messageLanguage)),
      button(
        id := Ids.MessageLanguage,
        attribute("type", "button"),
        attribute("aria-haspopup", "dialog"),
        attribute("aria-labelledby", LabelId + " " + Ids.MessageLanguage),
        onClick(Msg.OpenLanguages),
      )(nativeName(chosen)),
    )

  private def nativeName(language: Language): Html[Msg] =
    span(cls := "native", attribute("lang", language.code))(text(language.nativeName))

  def popUp(model: Model): Option[Html[Msg]] = model.languagePicker.map { picker =>
    val texts = model.site.texts
    val found = picker.found(LanguageNames.in(model.site))
    PopUpView.view(
      PopUpView.Frame(
        id = Ids.LanguagesDialog,
        titleId = Ids.LanguagesTitle,
        classes = "languages-pop-up",
        title = texts.form.messageLanguage,
        closeLabel = texts.builtWith.close,
        close = Msg.CloseLanguages,
        closed = Msg.LanguagesClosed,
      ),
      none[Html[Msg]],
    )(
      List(
        search(texts.form, picker),
        ul(
          id := Ids.LanguageList,
          attribute("role", "listbox"),
          attribute("aria-labelledby", Ids.LanguagesTitle),
          // The arrow keys of the search move in the list, so the list itself needs no focus.
          attribute("tabindex", "-1"),
        )(found.map(named => option(named, picker.marked, model.form.language))),
        // It is always on the page, so that a screen reader sees the change of its text.
        p(cls := "no-language", attribute("role", "status"))(text(if (found.isEmpty) texts.form.noLanguage else "")),
      )
    )
  }

  private def search(texts: SiteTexts.Form, picker: LanguagePicker): Html[Msg] = {
    val attributes = List[tyrian.Attr[Msg]](
      id := Ids.LanguageSearch,
      attribute("type", "text"),
      attribute("role", "combobox"),
      attribute("aria-label", texts.searchLanguage),
      attribute("aria-autocomplete", "list"),
      attribute("aria-expanded", "true"),
      attribute("aria-controls", Ids.LanguageList),
      attribute("placeholder", texts.searchLanguage),
      attribute("autocomplete", "off"),
      attribute("autocapitalize", "none"),
      attribute("spellcheck", "false"),
      attribute("enterkeyhint", "done"),
      // The browser gives it the focus when the dialog opens.
      attribute("autofocus", ""),
      value := picker.query,
      onInput(Msg.LanguageSearched.apply),
      onEvent("keydown", (event: dom.KeyboardEvent) => msgOf(ListKeys.handle(event))).noPreventDefault,
    )
    val marked     = picker.marked.map(language => attribute("aria-activedescendant", Ids.messageLanguage(language)))
    input(attributes ++ marked.toList)
  }

  private[view] def msgOf(action: ListKeys.Action): Msg = action match {
    case ListKeys.Action.LeaveToBrowser | ListKeys.Action.Ignore => Msg.NoOp
    case ListKeys.Action.Move(steps) => Msg.LanguageMarkMoved(steps)
    case ListKeys.Action.Choose => Msg.MarkedLanguageChosen
  }

  /** `aria-selected` tells the mark, and `aria-current` tells the language of the message of now. */
  private def option(named: NamedLanguage, marked: Option[Language], chosen: Language): Html[Msg] = {
    val language                  = named.language
    val attributes                = List[tyrian.Attr[Msg]](
      id := Ids.messageLanguage(language),
      attribute("role", "option"),
      attribute("aria-selected", marked.contains(language).toString),
      onClick(Msg.MessageLanguageChosen(language)),
    )
    val current                   = Option.when(language === chosen)(attribute("aria-current", "true"))
    // For Korean on the Korean site, both names are the same.
    val siteName: List[Elem[Msg]] =
      if (named.siteName === language.nativeName) Nil else List(span(cls := "site-name")(text(named.siteName)))
    li(attributes ++ current.toList)(nativeName(language) :: siteName).setKey(language.code)
  }
}
