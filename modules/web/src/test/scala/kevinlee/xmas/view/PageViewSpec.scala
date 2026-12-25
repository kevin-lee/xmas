package kevinlee.xmas.view

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.app.{LinkCopy, Model, Msg, RoomState, Update}
import kevinlee.xmas.i18n.{Language, Languages, SiteLanguage}
import kevinlee.xmas.model.{GiftCard, PersonName, Receiver, Route}
import kevinlee.xmas.util.{EnterKey, ListKeys}

/** Tests of the HTML of the form. */
object PageViewSpec extends Properties {

  override def tests: List[Test] = List(
    example("the form has the inputs From and To, and the greetings only with a name in To", inputs),
    example("the form has its own address with no names, also after a link that nobody can read", formAddress),
    example("the next input of From is To", afterFrom),
    example("the next input of To is the language, or the checkbox when To is empty", afterTo),
    example("only the chosen greeting is checked", checkedGreeting),
    example("the fields are in the order in which Enter goes through them", fieldOrder),
    example("To is off while the checkbox for a gift with no name is selected", withoutName),
    example("the form shows that To needs a name or the checkbox", missingReceiver),
    example("the next input of each greeting is the button that submits the form", afterGreeting),
    example("the keyboard of a phone shows Next in From and in To", keyLabels),
    example("the English pages have their texts", englishTexts),
    example("the Korean pages have no English text, and the message stays in its language", koreanTexts),
    example("each page but the welcome screen has the switch for the language of the site", switch),
    example("the button that opens and closes the gift has its own style and a gift icon", giftButton),
    example("the greetings of a message have a font with all their letters", greetingFont),
    example("nobody sees the marks for the line breaks", noMarks),
    example("a message from right to left has this direction in the form and in the letter with no room", rightToLeft),
    example("in the letter with no room, only the greeting is To and only the signature is From", letterRoles),
    example("a title with the name of the receiver is To, and a title with no name is not", titleRoles),
    example("the form has a button with the language of the message, outside of the search", languageButton),
    example("the pop-up has each language of a message, with its name in the language of the site", messageLanguages),
    example("the pop-up shows only the results of the search, or a text when there are none", searchResults),
    example("the link has a button that copies the other link, and a refused copy shows its address", otherLinkButton),
    example("the search has the name of the marked language for a screen reader", searchField),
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

  def otherLinkButton: Result = {
    val texts                         = Languages.English.texts.link
    def pageAfter(more: Msg*): String = {
      val msgs       = List(Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"), Msg.WrapGift) ++ more
      val (model, _) = Update.all(home, msgs)
      PageView.view(model).toString
    }
    val label                         = s"""<p id="${Ids.OtherTitle}" class="other-title">${texts.previewOnly}</p>"""
    val button                        = s">${texts.copy}</button>"
    val shared                        = pageAfter()
    val refused                       = pageAfter(Msg.OtherLinkCopied(LinkCopy.Selected))
    Result.all(
      List(
        Result.assert(shared.contains(button)).log(shared),
        // The label says which apps the link is for. It is before the button, and a screen reader reads it with the button.
        Result.assert(shared.indexOf(label) > 0 && shared.indexOf(label) < shared.lastIndexOf(button)).log(shared),
        Result.assert(shared.contains(s"""aria-describedby="${Ids.OtherTitle} ${Ids.OtherNote}"""")).log(shared),
        // The note is in the same box as the button.
        Result
          .assert(shared.contains(s"""$button<p id="${Ids.OtherNote}">${texts.previewNote}</p></div>"""))
          .log(shared),
        // It is the last thing on the card, away from the button that copies the link of the site.
        Result.assert(shared.indexOf(label) > shared.indexOf(s">${texts.changeNames}</button>")).log(shared),
        Result.assert(shared.contains("class=\"sr\"")).log(shared),
        Result.assert(refused.contains("class=\"other-url\"")).log(refused),
      )
    )
  }

  def inputs: Result = Result.all(
    List(
      attributes("type") ==== List("text".some, "text".some, "checkbox".some),
      attributes("id") ==== List(Ids.From.some, Ids.To.some, Ids.WithoutName.some),
      attributes("type", Msg.ToTyped("Emma")) ====
        List("text".some, "text".some, "checkbox".some, "radio".some, "radio".some),
    )
  )

  /** With no `action`, the address of the form is the address of the page, and the Google tag can send it. */
  def formAddress: Result = Result.all(
    List(home, Update.all(home, List(Msg.RouteChanged(Route.BrokenGift))) match { case (model, _) => model }).map {
      model =>
        val html = PageView.view(model).toString
        "<form[^>]*>".r.findAllIn(html).toList.map(attributeOf("action")) ==== List("./".some)
    }
  )

  def afterFrom: Result = Result.all(
    List(
      attributes(EnterKey.NextId).headOption ==== Ids.To.some.some,
      attributes(EnterKey.NextId, Msg.FromTyped("Kevin")).headOption ==== Ids.To.some.some,
      // To is off, and an input that is off cannot get the focus.
      attributes(EnterKey.NextId, Msg.WithoutNameSet(true)).headOption ==== Ids.WithoutName.some.some,
      // From cannot stay empty, so Enter submits the form, which shows what is missing.
      attributes(EnterKey.NextIdWhenEmpty).headOption ==== none[String].some,
    )
  )

  def afterTo: Result = Result.all(
    List(
      attributes(EnterKey.NextId, Msg.ToTyped("Emma")).slice(1, 3) ====
        List(Ids.MessageLanguage.some, Ids.MessageLanguage.some),
      attributes(EnterKey.NextIdWhenEmpty).slice(1, 3) ==== List(Ids.WithoutName.some, none),
    )
  )

  def checkedGreeting: Result = Result.all(
    Languages.English.language.message.greetings.toList.map { greeting =>
      // The style sheet highlights the greeting with the attribute `checked`.
      inputsAfter(Msg.ToTyped("Emma"), Msg.GreetingChosen(greeting))
        .filter(_.contains(" checked"))
        .flatMap(attributeOf("id")) ==== List(Ids.greeting(greeting))
    }
  )

  def afterGreeting: Result =
    attributes(EnterKey.NextId, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma")).drop(3) ====
      List(Ids.Wrap.some, Ids.Wrap.some)

  def keyLabels: Result = attributes("enterkeyhint").take(2) ==== List("next".some, "next".some)

  def withoutName: Result = {
    def boxAndTo(msgs: Msg*): List[(Boolean, Boolean, Option[String])] =
      inputsAfter(msgs*).slice(1, 3).map { input =>
        (input.contains(" disabled"), input.contains(" checked"), attributeOf("value")(input).filter(_.nonEmpty))
      }
    Result.all(
      List(
        boxAndTo(Msg.ToTyped("Emma")) ==== List((false, false, "Emma".some), (false, false, none)),
        boxAndTo(Msg.ToTyped("Emma"), Msg.WithoutNameSet(true)) ==== List((true, false, none), (false, true, none)),
        inputsAfter(Msg.ToTyped("Emma"), Msg.WithoutNameSet(true)).length ==== 3,
      )
    )
  }

  def missingReceiver: Result = {
    val missing = "Enter a name, or select “Send without a name”."
    val asked   = after(home, Msg.FromTyped("Kevin"), Msg.WrapGift)
    Result.all(
      List(
        textsOf(asked).filter(_ === missing) ==== List(missing),
        attributes("aria-invalid", Msg.FromTyped("Kevin"), Msg.WrapGift).take(2) ==== List("false".some, "true".some),
        textsOf(after(asked, Msg.ToTyped("Emma"))).filter(_ === missing) ==== Nil,
        textsOf(after(asked, Msg.WithoutNameSet(true))).filter(_ === missing) ==== Nil,
      )
    )
  }

  def fieldOrder: Result = {
    val page  = PageView.view(after(home, Msg.ToTyped("Emma"))).toString
    val ids   = List(Ids.From, Ids.To, Ids.WithoutName, Ids.MessageLanguage) ++
      Languages.English.language.message.greetings.toList.map(Ids.greeting) ++ List(Ids.Wrap)
    val found = ids.map(name => page.indexOf(" id=\"" + name + "\""))
    Result.assert(found.forall(_ >= 0) && found === found.sorted).log(found.show)
  }

  /** The texts of a page in their order, with the hints and the labels in the attributes. */
  private def textsOf(model: Model): List[String] = {
    // The list of the languages of the site is not here, because it has its own test.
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

  private def after(model: Model, msgs: Msg*): Model = {
    val (last, _) = Update.all(model, msgs.toList)
    last
  }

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
          "To",
          "Their name",
          "Send without a name",
          "Enter a name, or select “Send without a name”.",
          "Language of the message",
          "English",
          "The message starts with",
          "Merry Christmas",
          "Wrap the gift",
        ) ++ badge,
        textsOf(named).slice(9, 12) ==== List("The message starts with", "Dear Emma,", "Emma,"),
        textsOf(after(home, Msg.RouteChanged(Route.BrokenGift))).take(1) ====
          List("This link is not complete. Ask the sender for the link again, or make a new gift here."),
        textsOf(after(named, Msg.WrapGift)) ==== List(
          "The gift for Emma is ready",
          "Send the link, or let them scan the code.",
          "Link to share",
          "Copy link",
          "Save QR code",
          "See what they will see",
          "Change the names",
          // The label of the hidden address, and the label that shows.
          "Only for LinkedIn or Discord",
          "Only for LinkedIn or Discord",
          "Copy link",
          "This site's web host gets the names in this link.",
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
        textsOf(named).slice(9, 13) ==== List("메시지의 첫 줄", "Emma에게,", "Emma께,", "Emma,"),
        hasNoEnglish(after(named, Msg.WrapGift), "Emma", "LinkedIn", "Discord"),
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

  def rightToLeft: Result = Language.parse("ar").fold(Result.failure) { arabic =>
    def directionsOf(model: Model): List[String] =
      "<(?:p|span)[^>]*lang=\"(?:ar|en)\"[^>]*dir=\"([a-z]*)\""
        .r
        .findAllMatchIn(PageView.view(model).toString)
        .map(_.group(1))
        .toList
    val named                                    = after(home, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"))
    val card                                     = GiftCard(PersonName.unsafeFrom("Kevin"), none[Receiver], arabic)
    val gift                                     = after(
      Model.initial("https://xmas.kevinly.dev/", Languages.English, Route.Gift(card)).copy(room = RoomState.Missing),
      Msg.ToggleGift,
    )
    Result.all(
      List(
        directionsOf(named) ==== List.fill(2)("ltr"),
        directionsOf(after(named, Msg.MessageLanguageChosen(arabic))) ==== List.fill(6)("rtl"),
        directionsOf(gift) ==== List.fill(5)("rtl"),
      )
    )
  }

  def letterRoles: Result = {
    def classesOf(to: Option[Receiver]): List[(String, String)] = {
      val card = GiftCard(PersonName.unsafeFrom("Kevin"), to, Languages.English.language)
      val gift = after(
        Model.initial("https://xmas.kevinly.dev/", Languages.English, Route.Gift(card)).copy(room = RoomState.Missing),
        Msg.ToggleGift,
      )
      "<p([^>]*)>([^<]*)</p>"
        .r
        .findAllMatchIn(PageView.view(gift).toString)
        .map(found => (attributeOf("class")(found.group(1)).getOrElse(""), found.group(2)))
        .toList
    }
    val rest                                                    = List(
      ("", "Merry Christmas"),
      ("", "and a Happy New Year!"),
      ("", "May your days be warm and bright."),
      ("", "With warm wishes,"),
      ("message-from", "Kevin"),
    )
    val emma = Receiver(PersonName.unsafeFrom("Emma"), Languages.English.language.defaultGreeting)
    Result.all(
      List(
        classesOf(emma.some) ==== ("message-to", "Dear Emma,") :: rest,
        classesOf(none[Receiver]) ==== rest,
      )
    )
  }

  def titleRoles: Result = {
    def titlesOf(model: Model): List[(String, String)] =
      "<h1([^>]*)>([^<]*)</h1>"
        .r
        .findAllMatchIn(PageView.view(model).toString)
        .map(found => (attributeOf("class")(found.group(1)).getOrElse(""), found.group(2)))
        .toList
    def giftOf(to: Option[Receiver]): Model            = {
      val card = GiftCard(PersonName.unsafeFrom("Kevin"), to, Languages.English.language)
      Model.initial("https://xmas.kevinly.dev/", Languages.English, Route.Gift(card)).copy(room = RoomState.Missing)
    }
    val emma = Receiver(PersonName.unsafeFrom("Emma"), Languages.English.language.defaultGreeting)
    Result.all(
      List(
        titlesOf(home) ==== List(("", "Send a Christmas message")),
        titlesOf(after(home, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"), Msg.WrapGift)) ====
          List(("message-to", "The gift for Emma is ready")),
        titlesOf(after(home, Msg.FromTyped("Kevin"), Msg.WithoutNameSet(true), Msg.WrapGift)) ====
          List(("", "Your gift is ready")),
        titlesOf(giftOf(emma.some)) ==== List(("message-to", "A Christmas message for Emma")),
        titlesOf(giftOf(none[Receiver])) ==== List(("", "A Christmas message for you")),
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
    val pages = List(home, after(home, Msg.FromTyped("Kevin"), Msg.WithoutNameSet(true), Msg.WrapGift), gift)
    Result.all(
      pages.map(optionsOf(Ids.SiteLanguage, _) ==== optionsWith(Languages.sites.map(_.language), "en")) :+
        (optionsOf(Ids.SiteLanguage, after(gift, Msg.MusicBlocked)) ==== Nil) :+
        // The style sheet hides the list on a phone while the message shows.
        Result.assert(PageView.view(after(gift, Msg.ToggleGift)).toString.contains("class=\"gift open\"")) :+
        Result.assert(PageView.view(gift).toString.contains("class=\"gift\""))
    )
  }

  def giftButton: Result = {
    val gift                                       = giftOf("#/m/WyJLZXZpbiIsIkVtbWEiXQ")
    def buttonOf(model: Model): String             =
      ("<button[^>]*id=\"" + Ids.GiftButton + "\".*?</button>")
        .r
        .findFirstIn(PageView.view(model).toString)
        .getOrElse("")
    def check(model: Model, label: String): Result = {
      val html = buttonOf(model)
      Result.all(
        List(
          attributeOf("class")(html) ==== "gift-button".some,
          // The icon is only a picture, so a screen reader reads only the text.
          Result.assert(html.contains("<span class=\"gift-icon\" aria-hidden=\"true\"></span>" + label)).log(html),
        )
      )
    }
    Result.all(
      List(
        check(gift, "Open the gift"),
        check(after(gift, Msg.ToggleGift), "Put the message back"),
        check(after(gift, Msg.ToggleGift, Msg.ToggleGift), "Open the gift"),
      )
    )
  }

  /** The pop-up with the languages, or an empty text when it is closed. */
  private def popUpOf(model: Model): String =
    ("<dialog id=\"" + Ids.LanguagesDialog + "\".*?</dialog>")
      .r
      .findFirstIn(PageView.view(model).toString)
      .getOrElse("")

  /** The languages in the pop-up: the code, the texts, whether it has the mark, and whether it is the one of now. */
  private def resultsOf(model: Model): List[(String, List[String], Boolean, Boolean)] =
    "<li([^>]*)>(.*?)</li>"
      .r
      .findAllMatchIn(popUpOf(model))
      .map { found =>
        val item = found.group(1)
        (
          attributeOf("lang")(found.group(2)).getOrElse(""),
          ">([^<>]+)<".r.findAllMatchIn(found.group(2)).map(_.group(1)).toList,
          item.contains("aria-selected=\"true\""),
          item.contains("aria-current=\"true\""),
        )
      }
      .toList

  def languageButton: Result = Language.parse("ka").fold(Result.failure) { georgian =>
    val page   = PageView.view(after(home, Msg.MessageLanguageChosen(georgian))).toString
    val open   = PageView.view(after(home, Msg.OpenLanguages)).toString
    val button = ("<button id=\"" + Ids.MessageLanguage + "\"[^>]*>.*?</button>").r.findFirstIn(page).getOrElse("")
    val form   = "<form.*</form>".r.findFirstIn(open).getOrElse("")
    Result.all(
      List(
        Result.assert(button.contains("type=\"button\"")).log(button),
        Result.assert(button.contains("lang=\"ka\">ქართული<")).log(button),
        // The label and the language together are its name.
        attributeOf("aria-labelledby")(button) ==== "message-language-label message-language".some,
        Result.assert(page.contains("id=\"message-language-label\"")),
        popUpOf(home) ==== "",
        // Enter in an input of the form submits it.
        Result.assert(form.nonEmpty && !form.contains(Ids.LanguageSearch)).log(form),
      )
    )
  }

  def messageLanguages: Result = SiteLanguage.parse("ko").fold(Result.failure) { korean =>
    val chosen = resultsOf(after(home, Msg.MessageLanguageChosen(korean.language), Msg.OpenLanguages))
    val onSite = resultsOf(after(home, Msg.SiteLanguageChosen(korean), Msg.OpenLanguages))
    Result.all(
      List(
        chosen ==== Languages.all.map { language =>
          val now = language.code === "ko"
          (language.code, List(language.nativeName, language.englishName).distinct, now, now)
        },
        onSite.map { case (code, _, _, _) => code } ==== Languages.all.map(_.code),
        onSite.collectFirst { case ("ka", names, _, _) => names } ==== List("ქართული", "조지아어").some,
        onSite.collectFirst { case ("ko", names, _, _) => names } ==== List("한국어").some,
      )
    )
  }

  def searchResults: Result = {
    val open  = after(home, Msg.OpenLanguages)
    val none  = after(open, Msg.LanguageSearched("xyz"))
    val empty = "No language has this name."
    Result.all(
      List(
        resultsOf(after(open, Msg.LanguageSearched("ja"))) ==== List(
          ("ja", List("日本語", "Japanese"), true, false),
          ("az", List("Azərbaycan dili", "Azerbaijani"), false, false),
          ("gu", List("ગુજરાતી", "Gujarati"), false, false),
          ("pa-Guru", List("ਪੰਜਾਬੀ", "Punjabi (Gurmukhi)"), false, false),
          ("pa-Arab", List("پنجابی", "Punjabi (Shahmukhi)"), false, false),
        ),
        resultsOf(none) ==== Nil,
        Result.assert(popUpOf(none).contains(">" + empty + "<")),
        Result.assert(!popUpOf(open).contains(empty)),
        // The element is there before its text, so that a screen reader reads the text.
        Result.assert(popUpOf(open).contains("role=\"status\"")),
      )
    )
  }

  def searchField: Result = {
    val open                        = after(home, Msg.OpenLanguages)
    def field(model: Model): String = "<input[^>]*>".r.findFirstIn(popUpOf(model)).getOrElse("")
    def attribute(model: Model, name: String): Option[String] = attributeOf(name)(field(model))
    Result.all(
      List(
        attribute(open, "id") ==== Ids.LanguageSearch.some,
        attribute(open, "aria-label") ==== "Search for a language".some,
        attribute(open, "aria-controls") ==== Ids.LanguageList.some,
        attribute(open, "aria-activedescendant") ==== "message-language-en".some,
        attribute(after(open, Msg.LanguageMarkMoved(1)), "aria-activedescendant") ====
          "message-language-et".some,
        attribute(after(open, Msg.LanguageSearched("xyz")), "aria-activedescendant") ==== none,
        Result.assert(popUpOf(open).contains("id=\"message-language-en\"")),
        // The search is not a name, so Enter in it does not go to another input.
        attribute(open, EnterKey.NextId) ==== none,
        List(ListKeys.Action.Move(-1), ListKeys.Action.Choose, ListKeys.Action.Ignore, ListKeys.Action.LeaveToBrowser)
          .map(action => LanguagesView.msgOf(action).toString) ====
          List(Msg.LanguageMarkMoved(-1), Msg.MarkedLanguageChosen, Msg.NoOp, Msg.NoOp).map(_.toString),
      )
    )
  }
}
