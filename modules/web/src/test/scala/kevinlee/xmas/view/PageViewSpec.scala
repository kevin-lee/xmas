package kevinlee.xmas.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.app.{Model, Msg, RoomState, Update}
import kevinlee.xmas.i18n.{Language, Languages, SiteLanguage}
import kevinlee.xmas.model.{GiftCard, PersonName, Receiver, Route}
import kevinlee.xmas.util.EnterKey

/** Tests of the HTML of the form. */
object PageViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form has the inputs From and To, and the greetings only with a name in To", inputs),
    example("the next input of From is To", afterFrom),
    example("the next input of To is the chosen greeting, and only that greeting is checked", afterTo),
    example("Enter in a greeting has no next input", afterGreeting),
    example("the keyboard of a phone shows Next in From and Done in To", keyLabels),
    example("the English pages have their texts", englishTexts),
    example("the Korean pages have no English text, and the message stays in its language", koreanTexts),
    example("each page but the welcome screen has the switch for the language of the site", switch),
    example("the greetings of a message have a font with all their letters", greetingFont),
    example("nobody sees the marks for the line breaks", noMarks),
    example("the form has each language of a message", messageLanguages),
  )

  private val home: Model =
    Model.initial("https://xmas.kevinly.dev/", Languages.English, Route.Home).copy(room = RoomState.Missing)

  /** The attributes of each input of the form after `msgs`, as text. */
  private def inputsAfter(msgs: Msg*): List[String] = {
    val (model, _) = Update.all(home, msgs.toList)
    "<input[^>]*>".r.findAllIn(PageView.view(model).toString).toList
  }

  private def attributeOf(name: String)(input: String): Option[String] =
    (" " + name + "=\"([^\"]*)\"").r.findFirstMatchIn(input).map(_.group(1))

  private def attributes(name: String, msgs: Msg*): List[Option[String]] =
    inputsAfter(msgs*).map(attributeOf(name))

  def inputs: Result = Result.all(
    List(
      attributes("type") ==== List("text".some, "text".some),
      attributes("id").take(2) ==== List(Ids.From.some, Ids.To.some),
      attributes("type", Msg.ToTyped("Emma")) ==== List("text".some, "text".some, "radio".some, "radio".some),
    )
  )

  def afterFrom: Result = Result.all(
    List(List.empty[Msg], List(Msg.FromTyped("Kevin"))).map(msgs =>
      attributes(EnterKey.NextId, msgs*).headOption ==== Ids.To.some.some
    )
  )

  def afterTo: Result = Result.all(
    Languages.English.language.message.greetings.toList.map { greeting =>
      val msgs = List(Msg.ToTyped("Emma"), Msg.GreetingChosen(greeting))
      Result.all(
        List(
          attributes(EnterKey.NextId, msgs*).lift(1).flatten ==== Ids.greeting(greeting).some,
          // The style sheet highlights the greeting with the attribute `checked`.
          inputsAfter(msgs*).filter(_.contains(" checked")).flatMap(attributeOf("id")) ====
            List(Ids.greeting(greeting)),
        )
      )
    }
  )

  def afterGreeting: Result =
    attributes(EnterKey.NextId, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma")).drop(2) ==== List(none, none)

  def keyLabels: Result =
    attributes("enterkeyhint", Msg.FromTyped("Kevin"), Msg.ToTyped("Emma")).take(2) ====
      List("next".some, "done".some)

  /** The texts of a page in their order, with the hints and the labels in the attributes. */
  private def textsOf(model: Model): List[String] = {
    // The lists of languages are not here, because they have their own tests.
    val html = PageView.view(model).toString.replaceAll("<select.*?</select>", "")
    ">([^<>]+)<|(?:placeholder|aria-label|alt)=\"([^\"]+)\""
      .r
      .findAllMatchIn(html)
      .flatMap(found => List(found.group(1), found.group(2)).flatMap(Option(_)))
      .toList
  }

  /** The badge at the end of the form and of the page with the link. */
  private val badge: List[String] =
    List("Built with Scala: show the libraries that build the site", "Built with Scala", "Scala 3 · Scala.js · Tyrian")

  private def after(model: Model, msgs: Msg*): Model = Update.all(model, msgs.toList)._1

  private def giftOf(link: String): Model =
    Model.initial("https://xmas.kevinly.dev/", Languages.English, Route.parse(link)).copy(room = RoomState.Missing)

  def englishTexts: Result = {
    val named = after(home, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"))
    val gift  = giftOf("#/m/WyJLZXZpbiIsIkVtbWEiXQ")
    Result.all(
      List(
        textsOf(after(home, Msg.WrapGift)) ==== List(
          "Send a Christmas message",
          "It waits in a gift box under the tree.",
          "From",
          "Your name",
          "Enter your name.",
          "To (optional)",
          "Their name",
          "Language of the message",
          "The message starts with",
          "Merry Christmas",
          "Wrap the gift",
        ) ++ badge,
        textsOf(named).slice(7, 10) ==== List("The message starts with", "Dear Emma,", "Emma,"),
        textsOf(after(home, Msg.RouteChanged(Route.BrokenGift))).take(1) ====
          List("This link is not complete. Ask the sender for the link again, or make a new gift here."),
        textsOf(after(named, Msg.WrapGift)) ==== List(
          "The gift for Emma is ready",
          "Send the link, or let them scan the code.",
          "Link to share",
          "Copy",
          "Save QR code",
          "See what they will see",
          "Change the names",
        ) ++ badge,
        textsOf(gift) ====
          List("Menu", "Send your own message", "A Christmas message for Emma", "Open the gift") ++ badge.take(1),
        textsOf(after(gift, Msg.ToggleGift)) ==== List(
          "Menu",
          "Send your own message",
          "Dear Emma,",
          "Merry Christmas",
          "and a Happy New Year!",
          "May your days be warm and bright.",
          "With warm wishes,",
          "Kevin",
          "Put the message back",
        ) ++ badge.take(1),
        textsOf(after(gift, Msg.MusicBlocked)) ==== List("A Christmas message for Emma", "Enter"),
      )
    )
  }

  private def hasNoEnglish(model: Model, names: String*): Result = {
    val texts = names
      .foldLeft(textsOf(model).mkString(" "))(_.replace(_, ""))
      .replace("QR", "")
      .replace("Scala.js · Tyrian", "")
      .replace("Scala", "")
    Result.assert(texts.nonEmpty && !texts.exists(letter => letter.toLower >= 'a' && letter.toLower <= 'z')).log(texts)
  }

  def koreanTexts: Result = SiteLanguage.parse("ko").fold(Result.failure) { korean =>
    val start = after(home, Msg.SiteLanguageChosen(korean))
    val named = after(start, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"))
    val gift  = after(giftOf("#/m/WyJLZXZpbiIsIkVtbWEiXQ"), Msg.SiteLanguageChosen(korean))
    val open  = PageView.view(after(gift, Msg.ToggleGift)).toString
    Result.all(
      List(
        hasNoEnglish(after(start, Msg.WrapGift)),
        hasNoEnglish(named, "Emma"),
        textsOf(named).slice(7, 11) ==== List("메시지의 첫 줄", "Emma에게,", "Emma께,", "Emma,"),
        hasNoEnglish(after(named, Msg.WrapGift), "Emma"),
        hasNoEnglish(gift, "Emma"),
        hasNoEnglish(after(gift, Msg.MusicBlocked), "Emma"),
        textsOf(after(gift, Msg.ToggleGift)) ==== List(
          "메뉴",
          "나도 메시지 보내기",
          "Dear Emma,",
          "Merry Christmas",
          "and a Happy New Year!",
          "May your days be warm and bright.",
          "With warm wishes,",
          "Kevin",
          "메시지 다시 넣기",
          "Scala로 만들었어요: 이 사이트를 만든 라이브러리 보기",
        ),
        // A screen reader reads the message in its own language.
        Result.assert("<p lang=\"en\"[^>]*Gochi Hand[^>]*>Merry Christmas</p>".r.findFirstIn(open).isDefined).log(open),
      )
    )
  }

  def greetingFont: Result = {
    val named                              = after(home, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"))
    def fontOf(model: Model): List[String] =
      "<span[^>]*font-family:\\s*'([^']*)'"
        .r
        .findAllMatchIn(PageView.view(model).toString)
        .map(_.group(1))
        .toList
        .distinct
    Result.all(
      List(
        fontOf(named) ==== List("Gochi Hand"),
        fontOf(after(named, Msg.ToTyped("Łukasz"))) ==== List("Playpen Sans"),
        Language.parse("pl").map(polish => fontOf(after(named, Msg.MessageLanguageChosen(polish)))) ====
          List("Playpen Sans").some,
      )
    )
  }

  def noMarks: Result = Language.parse("ja").fold(Result.failure) { japanese =>
    val form = after(home, Msg.FromTyped("Kevin"), Msg.MessageLanguageChosen(japanese))
    val card = GiftCard(PersonName.unsafeFrom("Kevin"), none[Receiver], japanese)
    val gift = after(
      Model.initial("https://xmas.kevinly.dev/", Languages.English, Route.Gift(card)).copy(room = RoomState.Missing),
      Msg.ToggleGift,
    )
    Result.all(
      List(
        Result.assert(textsOf(form).contains("メリークリスマス")).log(textsOf(form).toString),
        textsOf(gift).slice(2, 7) ====
          List("メリークリスマス", "そしてよいお年を！", "笑顔あふれる素敵な一年になりますように。", "心を込めて", "Kevinより"),
      )
    )
  }

  /** The options of a list: the code, the name, and whether it is the chosen one. */
  private def optionsOf(listId: String, model: Model): List[(String, String, Boolean)] =
    "<select([^>]*)>(.*?)</select>"
      .r
      .findAllMatchIn(PageView.view(model).toString)
      .filter(_.group(1).contains("id=\"" + listId + "\""))
      .flatMap(list => "<option([^>]*)>([^<]*)</option>".r.findAllMatchIn(list.group(2)))
      .map(found =>
        (attributeOf("lang")(found.group(1)).getOrElse(""), found.group(2), found.group(1).contains("selected"))
      )
      .toList

  /** The options that a list must have. */
  private def optionsWith(languages: List[Language], chosen: String): List[(String, String, Boolean)] =
    languages.map(language => (language.code, language.nativeName, language.code === chosen))

  def switch: Result = {
    val gift  = giftOf("#/m/WyJLZXZpbiIsIkVtbWEiXQ")
    val pages = List(home, after(home, Msg.FromTyped("Kevin"), Msg.WrapGift), gift)
    Result.all(
      pages.map(optionsOf(Ids.SiteLanguage, _) ==== optionsWith(Languages.sites.map(_.language), "en")) :+
        (optionsOf(Ids.SiteLanguage, after(gift, Msg.MusicBlocked)) ==== Nil) :+
        // The style sheet hides the list on a phone while the message shows.
        Result.assert(PageView.view(after(gift, Msg.ToggleGift)).toString.contains("class=\"gift open\"")) :+
        Result.assert(PageView.view(gift).toString.contains("class=\"gift\""))
    )
  }

  def messageLanguages: Result = SiteLanguage.parse("ko").fold(Result.failure) { korean =>
    optionsOf(Ids.MessageLanguage, after(home, Msg.MessageLanguageChosen(korean.language))) ====
      optionsWith(Languages.all, "ko")
  }
}
