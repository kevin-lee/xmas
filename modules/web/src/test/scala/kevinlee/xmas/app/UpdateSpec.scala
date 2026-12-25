package kevinlee.xmas.app

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.i18n.{Greeting, Language, Languages, SiteLanguage}
import kevinlee.xmas.message.GiftBox
import kevinlee.xmas.model.{GiftCard, LinkTest, PersonName, Receiver, Route}
import kevinlee.xmas.music.{MusicPlayer, PlayMode, Track, VolumeControl}
import kevinlee.xmas.room.{RecordPlayerPanel, RoomLamp}
import kevinlee.xmas.site.TrackedPage
import kevinlee.xmas.view.{Ids, Texts}

object UpdateSpec extends Properties {

  override def tests: List[Test] = List(
    example("a refused copy of the other link stays, and coming back from the gift ends it", otherLinkRefused),
    example("a test of the links changes the link of the form", linkTests),
    example("in test C, each link shows the result of its own copy", otherLinkCopy),
    property("the names and the greeting of the form come back from the shared link", wrapsGift),
    example("a name typed with separate accents or Korean letters gives the same link", composedNames),
    example("a gift with no receiver is for anyone", noReceiver),
    example("an empty sender keeps the form, shows what is missing and moves the focus there", missingNames),
    example("a sender with no name in To must choose a gift with no name", missingReceiver),
    example("a gift with no name keeps the typed name for later, and the tag changes at once", withoutName),
    example("the form of a link with no name has the checkbox selected", formOfNoName),
    example("the tag of the gift box shows the name while the sender types it", tagFollowsTyping),
    example("the picture of an older link does not replace the picture of the new link", lateQr),
    example("a gift link opens the gift page with a closed box", opensGiftPage),
    example("a broken link shows the form with a notice", brokenLink),
    property("each click on the box turns it, and the scene turns with it", togglesBox),
    example("the message is complete only when the letters are in it", settles),
    example("without the room, the message is there at once", noRoom),
    example("only the loading screen shows until the room is there or failed", loadingScreen),
    example("the box closes when another gift opens", otherGift),
    example("the music plays only on the gift page", musicOnlyOnGiftPage),
    example("the audio gets the stored volume and mute before the music plays", restoresSound),
    example("the mute button and the volume bar change the sound, and the browser remembers it", changesSound),
    example("Previous plays the track again after 3 seconds, and goes back before that", previous),
    example("the player folds each time the gift opens, also after the visitor opened it", playerMakesRoom),
    example("the welcome screen shows once, and only to a visitor whose browser blocks the music", welcomes),
    example("the sender comes back from the gift to the same link", backToLink),
    example("the gift page has the name and the link of its own gift, not of another one", ownGift),
    example("a click on a lamp turns it and keeps the choice", lamp),
    example("Send your own starts with an empty form", sendYourOwn),
    example("the button of the link shows the result of the copy, and gets its text back", copyLink),
    example("the start sends 1 page view, and the first address from the router sends no other one", firstPageView),
    example("each move to another page sends 1 page view", pageViews),
    property("no page view has a name or the code of a gift, and no title before the first one", privatePageViews),
    example("the switch changes the language of the site, and the browser keeps it", siteLanguage),
    example("the message follows the language of the site until the sender chooses another one", messageFollows),
    example("the message keeps the language that the sender chose, also when the site had the same one", messageStays),
    example("another language for the message changes the greeting and the tag", messageLanguage),
    example("the pop-up with the languages opens at the language of now, and the focus goes back", opensLanguages),
    example("the search moves the mark, and Enter chooses the language with the mark", searchesLanguage),
    example("after the choice of a language, the focus moves to the next input of the form", focusAfterLanguage),
    example("a search with no result chooses nothing", findsNoLanguage),
    example("the pop-up with the languages keeps the arrow keys, and closes on another page", languagesInFront),
    example("the language of a gift stays the one of its link", giftKeepsLanguage),
    example("the share sheet gets the title in the language of the site", shareTitle),
    example("the title of the browser gets the name after the Google tag is ready", titleGetsName),
    example("the arrow keys turn the camera", arrowsTurnCamera),
    example("the pop-up opens as a dialog, and the focus goes back to its button when it closes", builtWith),
    example("while the pop-up is open, the arrow keys do not turn the camera", arrowsInPopUp),
    example("a move to another page closes the pop-up", popUpOnOtherPage),
  )

  private val base: String = "https://xmas.kevinly.dev/"

  private val site: SiteLanguage = Languages.English
  private val english: Language  = site.language
  private val dear: Greeting     = english.defaultGreeting

  private val card: GiftCard =
    GiftCard(PersonName.unsafeFrom("Kevin"), Receiver(PersonName.unsafeFrom("Emma"), dear).some, english)

  private val home: Model = Model.initial(base, site, Route.Home)
  private val gift: Model = Model.initial(base, site, Route.Gift(card))

  private val player: MusicPlayer =
    MusicPlayer.start(playing = true, PlayMode.InOrder, 45, muted = false, 0)

  private def after(model: Model, msgs: Msg*): Model = {
    val (last, _) = Update.all(model, msgs.toList)
    last
  }

  private def effects(model: Model, msgs: Msg*): List[Effect] = {
    val (_, asked) = Update.all(model, msgs.toList)
    asked
  }

  private val genName: Gen[String] =
    Gen.element1("Kevin", "케빈", "Zoë 🎄", "王小明", "محمد", "O'Brien & \"Bob\"", "👩‍👩‍👧 Kim")

  def wrapsGift: Property =
    for {
      from     <- genName.forAll
      to       <- genName.forAll
      language <- Gen.elementUnsafe(Languages.all).forAll
      greeting <- Gen.elementUnsafe(language.message.greetings.toList).forAll
    } yield {
      val model =
        after(
          home,
          Msg.FromTyped("  " + from),
          Msg.ToTyped(to + " "),
          Msg.MessageLanguageChosen(language),
          Msg.GreetingChosen(greeting),
          Msg.WrapGift,
        )
      model.page match {
        case Page.Share(link) =>
          Result.all(
            List(
              Result.assert(link.url.startsWith(base + "#/m/")).log(link.url),
              Route.parse(link.url.stripPrefix(base)) ====
                Route.Gift(
                  GiftCard(PersonName.unsafeFrom(from), Receiver(PersonName.unsafeFrom(to), greeting).some, language)
                ),
            )
          )
        case Page.Ask(_) | Page.Gift(_, _, _) => Result.failure.log(model.show)
      }
    }

  def composedNames: Result = {
    def link(from: String, to: String): Option[String] =
      after(home, Msg.FromTyped(from), Msg.ToTyped(to), Msg.WrapGift).page match {
        case Page.Share(link) => link.url.some
        case Page.Ask(_) | Page.Gift(_, _, _) => none[String]
      }
    // "e" and U+0301, and the 3 letters U+1112 U+1161 U+11AB of the Korean syllable U+D55C.
    val separate = link("Jose" + 0x0301.toChar, List(0x1112, 0x1161, 0x11ab).map(_.toChar).mkString)
    Result.all(
      List(
        Result.assert(separate.isDefined),
        separate ==== link("Jos" + 0xe9.toChar, 0xd55c.toChar.toString),
      )
    )
  }

  def missingNames: Result = {
    val (both, bothAsked) = Update(home, Msg.WrapGift)
    val (one, oneAsked)   = Update.all(home, List(Msg.FromTyped("  "), Msg.ToTyped("Emma"), Msg.WrapGift))
    Result.all(
      List(
        both.form.checked ==== true,
        both.page ==== Page.Ask(broken = false),
        bothAsked ==== List(Effect.Focus(Ids.From)),
        one.page ==== Page.Ask(broken = false),
        oneAsked.lastOption ==== Effect.Focus(Ids.From).some,
      )
    )
  }

  def missingReceiver: Result = Result.all(
    List("", "  ").map { typed =>
      val (model, asked) = Update.all(home, List(Msg.FromTyped("Kevin"), Msg.ToTyped(typed), Msg.WrapGift))
      Result.all(
        List(
          model.page ==== Page.Ask(broken = false),
          model.form.checked ==== true,
          asked ==== List(Effect.Focus(Ids.To)),
        )
      )
    }
  )

  def withoutName: Result = {
    val typed            = after(home, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"))
    val (off, cleared)   = Update(typed, Msg.WithoutNameSet(true))
    val (back, restored) = Update(off, Msg.WithoutNameSet(false))
    Result.all(
      List(
        off.form.to ==== "Emma",
        off.receiver ==== none[PersonName],
        cleared ==== List(Effect.WriteGift(none, english, none)),
        linkOf(after(off, Msg.WrapGift)).map(_.card.to) ==== none[Receiver].some,
        back ==== typed,
        restored ==== List(Effect.WriteGift(PersonName.fromInput("Emma"), english, none)),
        // The checkbox is not the name of the sender.
        effects(home, Msg.WithoutNameSet(true), Msg.WrapGift) ==== List(Effect.Focus(Ids.From)),
      )
    )
  }

  def formOfNoName: Result = {
    val sent = after(home, Msg.FromTyped("Kevin"), Msg.WithoutNameSet(true), Msg.WrapGift, Msg.ChangeNames)
    Result.all(
      List(
        sent.form.withoutName ==== true,
        after(shared, Msg.ChangeNames).form.withoutName ==== false,
        // The form gives the same link again.
        Result.assert(linkOf(after(sent, Msg.WrapGift)).isDefined),
      )
    )
  }

  def noReceiver: Result = {
    val generic               = GiftCard(PersonName.unsafeFrom("Kevin"), none[Receiver], english)
    val (model, asked)        =
      Update.all(
        home,
        List(
          Msg.FromTyped("Kevin"),
          Msg.ToTyped("  "),
          Msg.WithoutNameSet(true),
          Msg.GreetingChosen(english.message.greetings.last),
          Msg.WrapGift
        )
      )
    val (opened, openedAsked) = Update(model, Msg.RouteChanged(Route.Gift(generic)))
    Result.all(
      List(
        linkOf(model).map(_.card) ==== generic.some,
        linkOf(model).map(_.url) ==== (base + Route.render(Route.Gift(generic))).some,
        Result.assert(asked.contains(Effect.WriteGift(none, english, none))),
        Result.assert(openedAsked.contains(Effect.WriteGift(none, english, generic.some))),
        Update.titleOf(opened) ==== "A Xmas message for you",
        Texts.shareTitleFor(site.texts, generic) ==== "A Christmas gift for you",
        Texts.shareTitleFor(site.texts, card) ==== "A Christmas gift for Emma",
        Texts.headingFor(site.texts, generic) ==== "A Christmas message for you",
        Texts.headingFor(site.texts, card) ==== "A Christmas message for Emma",
        Texts.readyFor(site.texts, generic) ==== "Your gift is ready",
        Texts.readyFor(site.texts, card) ==== "The gift for Emma is ready",
      )
    )
  }

  def tagFollowsTyping: Result =
    effects(home, Msg.ToTyped("E"), Msg.ToTyped("Em"), Msg.ToTyped("Em ")) ==== List(
      Effect.WriteGift(PersonName.fromInput("E"), english, none),
      Effect.WriteGift(PersonName.fromInput("Em"), english, none),
    )

  private val shared: Model = after(home, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"), Msg.WrapGift)

  private def linkOf(model: Model): Option[SharedLink] = model.page match {
    case Page.Share(link) => link.some
    case Page.Ask(_) | Page.Gift(_, _, _) => none[SharedLink]
  }

  def lateQr: Result = Result.all(
    List(
      linkOf(after(shared, Msg.QrDrawn("another", "old"))).flatMap(_.qr) ==== none[String],
      linkOf(after(shared, Msg.QrDrawn(linkOf(shared).fold("")(_.url), "new"))).flatMap(_.qr) ==== "new".some,
    )
  )

  def opensGiftPage: Result = {
    val (model, asked) = Update(shared, Msg.RouteChanged(Route.Gift(card)))
    Result.all(
      List(
        effects(shared, Msg.VisitGift) ==== List(Effect.Go(Route.Gift(card))),
        model.page ==== Page.Gift(card, GiftBox.Closed, settled = true),
        Result.assert(asked.contains(Effect.WriteGift(card.to.map(_.name), english, card.some))),
        Result.assert(asked.contains(Effect.SetTitle("A Xmas message for you"))),
      )
    )
  }

  def brokenLink: Result = after(gift, Msg.RouteChanged(Route.BrokenGift)).page ==== Page.Ask(broken = true)

  def togglesBox: Property =
    for {
      clicks <- Gen.int(Range.linear(1, 20)).forAll
    } yield {
      val (model, asked) = Update.all(gift, List.fill(clicks)(Msg.ToggleGift))
      val expected       = if (clicks % 2 === 1) GiftBox.Open else GiftBox.Closed
      Result.all(
        List(
          Update.boxOf(model) ==== expected.some,
          asked.length ==== clicks,
          asked.lastOption ==== Effect.TurnGift(expected).some,
        )
      )
    }

  private def settled(model: Model): Option[Boolean] = model.page match {
    case Page.Gift(_, _, done) => done.some
    case Page.Ask(_) | Page.Share(_) => none[Boolean]
  }

  def settles: Result = Result.all(
    List(
      settled(after(gift, Msg.ToggleGift)) ==== false.some,
      settled(after(gift, Msg.ToggleGift, Msg.LettersSettled(GiftBox.Closed))) ==== false.some,
      settled(after(gift, Msg.ToggleGift, Msg.LettersSettled(GiftBox.Open))) ==== true.some,
      settled(after(gift, Msg.ToggleGift, Msg.ToggleGift, Msg.LettersSettled(GiftBox.Open))) ==== false.some,
    )
  )

  def noRoom: Result = {
    val capabilities   = Capabilities(webgl = false, coarsePointer = false, canShare = false, VolumeControl.BarAndMute)
    val (model, asked) = Update(gift, Msg.CapabilitiesDetected(capabilities))
    Result.all(
      List(
        model.room ==== RoomState.Missing,
        Result.assert(!asked.contains(Effect.MountRoom(capabilities))),
        settled(after(model, Msg.ToggleGift)) ==== true.some,
      )
    )
  }

  def loadingScreen: Result = {
    val capabilities = Capabilities(webgl = true, coarsePointer = false, canShare = false, VolumeControl.BarAndMute)
    val pages        = List(home, gift, Model.initial(base, site, Route.BrokenGift))
    def ends(model: Model, msg: Msg): Result = {
      val (next, asked) = Update(model, msg)
      Result.all(
        List(
          next.shownPage ==== model.page.some,
          asked.count(_ === Effect.EndLoading) ==== 1,
        )
      )
    }
    Result.all(
      pages.flatMap { start =>
        val (building, asked) = Update(start, Msg.CapabilitiesDetected(capabilities))
        List(
          start.shownPage ==== none[Page],
          building.shownPage ==== none[Page],
          after(building, Msg.MusicLoaded(player), Msg.MusicBlocked).shownPage ==== none[Page],
          asked ==== List(Effect.MountRoom(capabilities)),
          ends(building, Msg.RoomMounted),
          ends(building, Msg.RoomFailed),
          ends(start, Msg.CapabilitiesDetected(capabilities.copy(webgl = false))),
        )
      }
    )
  }

  def otherGift: Result = {
    val other = card.copy(to = Receiver(PersonName.unsafeFrom("Noah"), dear).some)
    Update.boxOf(after(gift, Msg.ToggleGift, Msg.RouteChanged(Route.Gift(other)))) ==== GiftBox.Closed.some
  }

  def musicOnlyOnGiftPage: Result = Result.all(
    List(
      effects(home, Msg.MusicLoaded(player)) ==== List(Effect.SetSound(45, muted = false), Effect.Play(none)),
      effects(gift, Msg.MusicLoaded(player)) ====
        List(Effect.SetSound(45, muted = false), Effect.Play(Track.GoldenWindows.some)),
      after(gift, Msg.MusicLoaded(player), Msg.RouteChanged(Route.Home)).wantedTrack ==== none[Track],
      after(gift, Msg.MusicLoaded(player), Msg.ToggleMusic).wantedTrack ==== none[Track],
      after(gift, Msg.MusicLoaded(player), Msg.MusicNextRolled(0)).wantedTrack ==== Track.SnowyEveningTown.some,
    )
  )

  def restoresSound: Result =
    effects(gift, Msg.MusicLoaded(player.copy(volume = 20, muted = true))) ====
      List(Effect.SetSound(20, muted = true), Effect.Play(Track.GoldenWindows.some))

  def changesSound: Result = {
    val loaded                                                             = after(gift, Msg.MusicLoaded(player))
    def sound(volume: Int, muted: Boolean, msg: Msg, before: Msg*): Result = {
      val start         = after(loaded, before*)
      val (next, asked) = Update(start, msg)
      Result.all(
        List(
          next.music ==== start.music.map(_.copy(volume = volume, muted = muted)),
          next.wantedTrack ==== start.wantedTrack,
          asked.filter {
            case Effect.SetSound(_, _) | Effect.StoreSound(_, _) => true
            case _ => false
          } ==== List(Effect.SetSound(volume, muted), Effect.StoreSound(volume, muted)),
        )
      )
    }
    Result.all(
      List(
        sound(45, muted = true, Msg.ToggleMuted),
        sound(45, muted = false, Msg.ToggleMuted, Msg.ToggleMuted),
        sound(80, muted = false, Msg.SetVolume(80)),
        sound(80, muted = false, Msg.SetVolume(80), Msg.ToggleMuted),
        sound(0, muted = false, Msg.SetVolume(0)),
        sound(45, muted = false, Msg.ToggleMuted, Msg.SetVolume(0)),
        effects(gift, Msg.ToggleMuted, Msg.SetVolume(80)) ==== Nil,
      )
    )
  }

  def previous: Result = {
    val second = after(gift, Msg.MusicLoaded(player), Msg.MusicNextRolled(0))
    Result.all(
      List(
        effects(second, Msg.MusicPreviousAt(3.5)) ==== List(Effect.Seek(0.0)),
        after(second, Msg.MusicPreviousAt(1.0)).wantedTrack ==== Track.GoldenWindows.some,
      )
    )
  }

  def playerMakesRoom: Result = Result.all(
    List(
      gift.shownPlayer ==== RecordPlayerPanel.Auto,
      after(gift, Msg.ToggleGift).shownPlayer ==== RecordPlayerPanel.Collapsed,
      after(gift, Msg.ToggleGift, Msg.ToggleGift).shownPlayer ==== RecordPlayerPanel.Auto,
      after(gift, Msg.OpenPlayer, Msg.ToggleGift).shownPlayer ==== RecordPlayerPanel.Collapsed,
      after(gift, Msg.CollapsePlayer, Msg.OpenPlayer, Msg.ToggleGift).shownPlayer ==== RecordPlayerPanel.Collapsed,
      after(gift, Msg.CollapsePlayer, Msg.ToggleGift, Msg.ToggleGift).shownPlayer ==== RecordPlayerPanel.Collapsed,
      // The visitor can open it while the message shows, and it folds again the next time.
      after(gift, Msg.ToggleGift, Msg.OpenPlayer).shownPlayer ==== RecordPlayerPanel.Open,
      after(gift, Msg.ToggleGift, Msg.OpenPlayer, Msg.ToggleGift, Msg.ToggleGift).shownPlayer ====
        RecordPlayerPanel.Collapsed,
      // A click on the turntable while the player made room opens it.
      after(gift, Msg.ToggleGift, Msg.TogglePlayer(small = false)).shownPlayer ==== RecordPlayerPanel.Open,
      effects(home, Msg.TurntablePressed) ==== Nil,
    )
  )

  def welcomes: Result = {
    val blocked               = after(gift, Msg.MusicBlocked)
    val (inside, insideAsked) = Update(blocked, Msg.EnterRoom)
    val preview               = after(shared, Msg.VisitGift, Msg.RouteChanged(Route.Gift(card)))
    Result.all(
      List(
        gift.welcome ==== Welcome.NotNeeded,
        blocked.welcome ==== Welcome.Shown,
        inside.welcome ==== Welcome.Done,
        insideAsked ==== List(Effect.Focus(Ids.GiftButton)),
        after(inside, Msg.MusicBlocked).welcome ==== Welcome.Done,
        after(gift, Msg.ToggleGift, Msg.MusicBlocked).welcome ==== Welcome.NotNeeded,
        after(preview, Msg.MusicBlocked).welcome ==== Welcome.NotNeeded,
        after(home, Msg.MusicBlocked).welcome ==== Welcome.NotNeeded,
      )
    )
  }

  def backToLink: Result = {
    val visit          = List(Msg.VisitGift, Msg.RouteChanged(Route.Gift(card)))
    val drawn          = after(shared, Msg.QrDrawn(linkOf(shared).fold("")(_.url), "picture"))
    val (model, asked) = Update(after(drawn, visit*), Msg.RouteChanged(Route.Home))
    val noPicture      = effects(after(shared, visit*), Msg.RouteChanged(Route.Home))
    val url            = linkOf(shared).fold("")(_.url)
    Result.all(
      List(
        after(drawn, visit*).preview ==== linkOf(drawn),
        gift.preview ==== none[SharedLink],
        effects(gift, Msg.BackToLink) ==== List(Effect.Go(Route.Home)),
        model.page ==== drawn.page,
        Result.assert(asked.contains(Effect.Focus(Ids.ShareTitle))),
        // The browser can tell the same address twice.
        after(model, Msg.RouteChanged(Route.Home)).page ==== drawn.page,
        // The sender left before the picture was ready.
        Result.assert(noPicture.contains(Effect.DrawQr(url))),
        Result.assert(!asked.contains(Effect.DrawQr(url))),
        // A visitor has no link to go back to.
        after(gift, Msg.RouteChanged(Route.Home)).page ==== Page.Ask(broken = false),
      )
    )
  }

  def ownGift: Result = {
    val other = GiftCard(PersonName.unsafeFrom("Kevin"), Receiver(PersonName.unsafeFrom("Noah"), dear).some, english)
    val typed = after(home, Msg.ToTyped("Olivia"))
    Result.all(
      List(
        typed.receiver ==== PersonName.unsafeFrom("Olivia").some,
        after(typed, Msg.RouteChanged(Route.Gift(other))).receiver ==== PersonName.unsafeFrom("Noah").some,
        after(shared, Msg.VisitGift, Msg.RouteChanged(Route.Gift(card))).preview ==== linkOf(shared),
        // The sender opens the link of somebody else after they made their own gift.
        after(shared, Msg.VisitGift, Msg.RouteChanged(Route.Gift(other))).preview ==== none[SharedLink],
      )
    )
  }

  def lamp: Result = {
    val (model, asked) = Update(gift, Msg.LampPressed(RoomLamp.Floor))
    Result.all(
      List(
        Result.assert(model.lamps =!= gift.lamps),
        asked ==== List(
          Effect.SetLamps(model.lamps),
          Effect.StoreLamp(RoomLamp.Floor, model.lamps.of(RoomLamp.Floor)),
        ),
        after(model, Msg.LampPressed(RoomLamp.Floor)).lamps ==== gift.lamps,
      )
    )
  }

  def sendYourOwn: Result = Update(shared, Msg.SendYourOwn) match {
    case (model, asked) =>
      Result.all(List(model.form ==== GiftForm.empty(english), asked ==== List(Effect.Go(Route.Home))))
  }

  def copyLink: Result = Result.all(
    List(
      linkOf(after(shared, Msg.LinkCopied(LinkCopy.Copied))).map(_.copy) ==== LinkCopy.Copied.some,
      linkOf(after(shared, Msg.LinkCopied(LinkCopy.Selected))).map(_.copy) ==== LinkCopy.Selected.some,
      effects(shared, Msg.LinkCopied(LinkCopy.Copied)) ==== List(Effect.ResetCopy),
      effects(shared, Msg.LinkCopied(LinkCopy.Ready)) ==== Nil,
    )
  )

  private def viewsIn(effects: List[Effect]): List[TrackedPage] =
    effects.collect { case Effect.TrackPageView(_, page) => page }

  def firstPageView: Result = {
    val broken = Model.initial(base, site, Route.BrokenGift)
    Result.all(
      List(
        Update.start(home) ====
          List(Effect.ShowSiteLanguage(site), Effect.TrackPageView(base, TrackedPage.Form)),
        Update.start(gift) ====
          List(Effect.ShowSiteLanguage(site), Effect.TrackPageView(base, TrackedPage.Gift)),
        Update.start(broken) ====
          List(Effect.ShowSiteLanguage(site), Effect.TrackPageView(base, TrackedPage.BrokenLink)),
        // Tyrian sends the first address through the router too.
        viewsIn(effects(home, Msg.RouteChanged(Route.Home), Msg.RoomMounted)) ==== Nil,
        viewsIn(effects(gift, Msg.RouteChanged(Route.Gift(card)), Msg.RoomMounted)) ==== Nil,
      )
    )
  }

  def pageViews: Result = {
    val other = card.copy(to = none[Receiver])
    Result.all(
      List(
        // Typing and the QR code change the state, not the page.
        viewsIn(effects(home, Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"))) ==== Nil,
        viewsIn(effects(home, Msg.WrapGift)) ==== Nil,
        effects(home, Msg.FromTyped("Kevin"), Msg.WithoutNameSet(true), Msg.WrapGift).filter(effect =>
          viewsIn(List(effect)).nonEmpty
        ) ====
          List(Effect.TrackPageView(base, TrackedPage.Link)),
        viewsIn(
          effects(shared, Msg.QrDrawn(linkOf(shared).fold("")(_.url), "qr"), Msg.LinkCopied(LinkCopy.Copied))
        ) ==== Nil,
        viewsIn(effects(shared, Msg.VisitGift, Msg.RouteChanged(Route.Gift(card)), Msg.RouteChanged(Route.Home))) ====
          List(TrackedPage.Gift, TrackedPage.Link),
        viewsIn(effects(shared, Msg.ChangeNames)) ==== List(TrackedPage.Form),
        viewsIn(effects(gift, Msg.ToggleGift, Msg.LettersSettled(GiftBox.Open), Msg.ToggleGift)) ==== Nil,
        viewsIn(effects(gift, Msg.RouteChanged(Route.Gift(other)))) ==== List(TrackedPage.Gift),
        viewsIn(effects(gift, Msg.SendYourOwn, Msg.RouteChanged(Route.Home))) ==== List(TrackedPage.Form),
        viewsIn(effects(home, Msg.RouteChanged(Route.BrokenGift), Msg.RouteChanged(Route.Home))) ====
          List(TrackedPage.BrokenLink, TrackedPage.Form),
      )
    )
  }

  def titleGetsName: Result = {
    val sent   = after(gift, Msg.PageViewSent)
    val nobody = Model.initial(base, site, Route.Gift(card.copy(to = none[Receiver])))
    val other  = Route.Gift(card.copy(to = Receiver(PersonName.unsafeFrom("Noah"), dear).some))
    Result.all(
      List(
        Update.titleOf(gift) ==== "A Xmas message for you",
        effects(gift, Msg.PageViewSent) ==== List(Effect.SetTitle("A Xmas message for Emma")),
        effects(nobody, Msg.PageViewSent) ==== List(Effect.SetTitle("A Xmas message for you")),
        effects(home, Msg.PageViewSent) ==== List(Effect.SetTitle("Send a Christmas message")),
        // The later page views change nothing.
        effects(sent, Msg.PageViewSent) ==== Nil,
        Result.assert(effects(sent, Msg.RoomMounted).contains(Effect.SetTitle("A Xmas message for Emma"))),
        Result.assert(effects(sent, Msg.RouteChanged(other)).contains(Effect.SetTitle("A Xmas message for Noah"))),
        Update.titleOf(after(sent, Msg.RouteChanged(Route.Home))) ==== "Send a Christmas message",
      )
    )
  }

  private def sharedIn(test: Option[LinkTest], more: Msg*): Option[SharedLink] = {
    val msgs = List(Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"), Msg.WrapGift) ++ more
    linkOf(after(home.copy(linkTest = test), msgs*))
  }

  private val inQuery: String   = base + "gift?m=24JmhswJmquZ_uZ1cdDlB57V3Go"
  private val afterHash: String = base + "gift#/m/WyJLZXZpbiIsIkVtbWEiXQ"

  private val today: String = base + "#/m/WyJLZXZpbiIsIkVtbWEiXQ"

  def linkTests: Result =
    (none[LinkTest] :: LinkTest.values.toList.map(_.some)).map(sharedIn(_).map(link => (link.url, link.other))) ====
      List(
        (today, none[OtherLink]).some,
        (inQuery, none[OtherLink]).some,
        (afterHash, none[OtherLink]).some,
        (today, OtherLink(inQuery, LinkCopy.Ready).some).some,
      )

  private val sentInC: Model =
    after(home.copy(linkTest = LinkTest.C.some), Msg.FromTyped("Kevin"), Msg.ToTyped("Emma"), Msg.WrapGift)

  private def copiesOf(model: Model): Option[(LinkCopy, Option[LinkCopy])] =
    linkOf(model).map(link => (link.copy, link.other.map(_.copy)))

  def otherLinkCopy: Result = {
    val (copied, asked) = Update(sentInC, Msg.OtherLinkCopied(LinkCopy.Copied))
    Result.all(
      List(
        copiesOf(copied) ==== (LinkCopy.Ready, LinkCopy.Copied.some).some,
        asked ==== List(Effect.ResetOtherCopy),
        copiesOf(after(copied, Msg.OtherLinkCopied(LinkCopy.Ready))) ==== (LinkCopy.Ready, LinkCopy.Ready.some).some,
        copiesOf(after(sentInC, Msg.LinkCopied(LinkCopy.Copied))) ==== (LinkCopy.Copied, LinkCopy.Ready.some).some,
        // The QR code and the button Share keep the link of the site.
        effects(sentInC, Msg.SaveQr) ==== List(Effect.SaveQr(today)),
      )
    )
  }

  def otherLinkRefused: Result = {
    val (refused, asked) = Update(sentInC, Msg.OtherLinkCopied(LinkCopy.Selected))
    val card             = sentInC.form.card.fold[Route](Route.Home)(Route.Gift.apply)
    val back             = after(refused, Msg.VisitGift, Msg.RouteChanged(card), Msg.RouteChanged(Route.Home))
    Result.all(
      List(
        copiesOf(refused) ==== (LinkCopy.Ready, LinkCopy.Selected.some).some,
        asked ==== Nil,
        copiesOf(back) ==== (LinkCopy.Ready, LinkCopy.Ready.some).some,
      )
    )
  }

  def privatePageViews: Property =
    for {
      from <- genName.forAll
      to   <- genName.forAll
    } yield {
      val secret    = GiftCard(PersonName.unsafeFrom(from), Receiver(PersonName.unsafeFrom(to), dear).some, english)
      val route     = Route.Gift(secret)
      val asked     =
        Update.start(Model.initial(base, site, route)) ++
          effects(home, Msg.FromTyped(from), Msg.ToTyped(to), Msg.WrapGift, Msg.VisitGift, Msg.RouteChanged(route))
      val later     = effects(
        Model.initial(base, site, route),
        Msg.PageViewSent,
        Msg.RouteChanged(Route.Home),
        Msg.RouteChanged(route),
      )
      // The Google tag sends the title of the browser by itself when it starts.
      val titles    = asked.collect { case Effect.SetTitle(title) => title }
      val sent      = (asked ++ later).collect {
        case Effect.TrackPageView(address, page) => page.address(address) + " " + page.title
      }
      val forbidden = List(from, to, Route.render(route).stripPrefix("#/m/"), "#")
      Result.all(
        (sent.length ==== 5) :: Result.assert(titles.nonEmpty) ::
          (sent ++ titles).flatMap(text =>
            forbidden.map(part => Result.assert(!text.contains(part)).log(text + " has " + part))
          )
      )
    }

  /** Runs a test with the Korean site. */
  private def inKorean(test: SiteLanguage => Result): Result = SiteLanguage.parse("ko").fold(Result.failure)(test)

  def siteLanguage: Result = inKorean { korean =>
    val (model, asked) = Update(home, Msg.SiteLanguageChosen(korean))
    Result.all(
      List(
        model.site ==== korean,
        asked ==== List(
          Effect.ShowSiteLanguage(korean),
          Effect.StoreSiteLanguage(korean),
          Effect.SetTitle("크리스마스 메시지 보내기"),
          Effect.WriteGift(none, korean.language, none),
        ),
        Update.start(Model.initial(base, korean, Route.Home)).headOption ==== Effect.ShowSiteLanguage(korean).some,
        // It is the same page for the visitor.
        viewsIn(asked) ==== Nil,
        after(gift, Msg.SiteLanguageChosen(korean), Msg.PageViewSent).titleHasName ==== true,
        Update.titleOf(after(gift, Msg.SiteLanguageChosen(korean))) ==== "크리스마스 메시지가 왔어요",
        Update.titleOf(after(gift, Msg.SiteLanguageChosen(korean), Msg.PageViewSent)) ====
          "Emma, 크리스마스 메시지가 왔어요",
      )
    )
  }

  def messageFollows: Result = inKorean { korean =>
    val named = List(Msg.FromTyped("케빈"), Msg.ToTyped("지우"))
    Result.all(
      List(
        Model.initial(base, korean, Route.Home).form ==== GiftForm.empty(korean.language),
        // The names stay.
        after(home, (named :+ Msg.SiteLanguageChosen(korean))*).form ====
          GiftForm(
            "케빈",
            "지우",
            withoutName = false,
            korean.language,
            LanguageChoice.FollowsSite,
            korean.language.defaultGreeting,
            checked = false,
          ),
        after(home, Msg.SiteLanguageChosen(korean), Msg.MessageLanguageChosen(english), Msg.SiteLanguageChosen(site))
          .form
          .language ==== english,
        after(home, Msg.MessageLanguageChosen(korean.language), Msg.SiteLanguageChosen(korean)).form.language ====
          korean.language,
        after(
          Model.initial(base, korean, Route.Home),
          Msg.MessageLanguageChosen(english),
          Msg.SiteLanguageChosen(korean),
        ).form.language ==== english,
        after(gift, Msg.SiteLanguageChosen(korean), Msg.SendYourOwn).form ==== GiftForm.empty(korean.language),
      )
    )
  }

  def messageStays: Result = inKorean { korean =>
    val toKorean  = Msg.SiteLanguageChosen(korean)
    val toEnglish = Msg.SiteLanguageChosen(site)
    val chosen    = after(home, Msg.ToTyped("Emma"), Msg.MessageLanguageChosen(english))
    val nameOnly  = Msg.GreetingChosen(korean.language.message.greetings.last)
    Result.all(
      List(
        // The sender chose the language that the site has now.
        after(chosen, toKorean).form ==== chosen.form,
        after(
          Model.initial(base, korean, Route.Home),
          Msg.MessageLanguageChosen(english),
          toEnglish,
          toKorean,
        ).form.language ==== english,
        // The tag of the gift box does not change.
        effects(chosen, toKorean).filter {
          case Effect.WriteGift(_, _, _) => true
          case _ => false
        } ==== Nil,
        // A choice of the greeting is not a choice of the language.
        after(home, toKorean, nameOnly, toEnglish).form.language ==== english,
        // A new form follows the site again.
        after(chosen, Msg.SendYourOwn, toKorean).form ==== GiftForm.empty(korean.language),
        after(gift, Msg.RouteChanged(Route.Home), toKorean).form ==== GiftForm.empty(korean.language),
      )
    )
  }

  def messageLanguage: Result = inKorean { korean =>
    val language       = korean.language
    val nameOnly       = Msg.GreetingChosen(english.message.greetings.last)
    val (model, asked) = Update.all(home, List(Msg.ToTyped("지우"), Msg.MessageLanguageChosen(language)))
    Result.all(
      List(
        model.site ==== site,
        model.form.greeting ==== language.defaultGreeting,
        asked.lastOption ==== Effect.WriteGift(PersonName.fromInput("지우"), language, none).some,
        after(home, nameOnly, Msg.MessageLanguageChosen(language)).form.greeting ==== language.message.greetings.last,
        effects(model, Msg.MessageLanguageChosen(language)) ==== Nil,
      )
    )
  }

  def opensLanguages: Result = {
    val (open, shown)    = Update(home, Msg.OpenLanguages)
    val (asked, hidden)  = Update(open, Msg.CloseLanguages)
    val (closed, focus)  = Update(open, Msg.LanguagesClosed)
    // The browser can report the end of a pop-up that is already closed.
    val (again, nothing) = Update(closed, Msg.LanguagesClosed)
    Result.all(
      List(
        home.languagePicker ==== none[LanguagePicker],
        open ==== home.copy(languagePicker = LanguagePicker("", english.some, chosen = false).some),
        shown ==== List(Effect.ShowDialogAt(Ids.LanguagesDialog, "message-language-en")),
        asked ==== open,
        hidden ==== List(Effect.HideDialog(Ids.LanguagesDialog)),
        // The form does not change, so the message still follows the site.
        closed ==== home,
        focus ==== List(Effect.Focus(Ids.MessageLanguage)),
        again ==== home,
        nothing ==== Nil,
      )
    )
  }

  def focusAfterLanguage: Result = Language.parse("ja").fold(Result.failure) { japanese =>
    def focus(model: Model, choice: Msg*): List[Effect] =
      effects(after(model, (Msg.OpenLanguages :: choice.toList)*), Msg.LanguagesClosed)
    val named                                           = after(home, Msg.ToTyped("Emma"))
    Result.all(
      List(
        focus(named, Msg.MessageLanguageChosen(japanese)) ====
          List(Effect.FocusWhenDrawn(Ids.greeting(japanese.defaultGreeting))),
        // Enter keeps the language of now and moves on too.
        focus(named, Msg.MarkedLanguageChosen) ==== List(Effect.FocusWhenDrawn(Ids.greeting(dear))),
        focus(home, Msg.MarkedLanguageChosen) ==== List(Effect.FocusWhenDrawn(Ids.Wrap)),
        focus(named, Msg.WithoutNameSet(true), Msg.MarkedLanguageChosen) ====
          List(Effect.FocusWhenDrawn(Ids.Wrap)),
        focus(named, Msg.LanguageSearched("ja")) ==== List(Effect.Focus(Ids.MessageLanguage)),
      )
    )
  }

  def searchesLanguage: Result = {
    val open              = after(home, Msg.OpenLanguages)
    val (found, scrolled) = Update(open, Msg.LanguageSearched("ja"))
    val (chosen, asked)   = Update(found, Msg.MarkedLanguageChosen)
    val clicked           = Language.parse("ka").map(georgian => Update(found, Msg.MessageLanguageChosen(georgian)))
    Result.all(
      List(
        found.languagePicker.flatMap(_.marked).map(_.code) ==== "ja".some,
        scrolled ==== List(Effect.ScrollTo("message-language-ja")),
        effects(found, Msg.LanguageMarkMoved(1)) ==== List(Effect.ScrollTo("message-language-az")),
        // The language of the message changes only with the choice.
        found.form ==== home.form,
        chosen.form.language.code ==== "ja",
        chosen.form.languageChoice ==== LanguageChoice.Chosen,
        asked.lastOption ==== Effect.HideDialog(Ids.LanguagesDialog).some,
        clicked.map { case (model, _) => model.form.language.code } ==== "ka".some,
        clicked.flatMap { case (_, asked) => asked.lastOption } ==== Effect.HideDialog(Ids.LanguagesDialog).some,
        // The Korean site finds a Korean name.
        SiteLanguage
          .parse("ko")
          .map(korean =>
            after(home, Msg.SiteLanguageChosen(korean), Msg.OpenLanguages, Msg.LanguageSearched("조지아"))
              .languagePicker
              .flatMap(_.marked)
              .map(_.code)
          ) ==== "ka".some.some,
      )
    )
  }

  def findsNoLanguage: Result = {
    val open = after(home, Msg.OpenLanguages, Msg.LanguageSearched("xyz"))
    Result.all(
      List(
        Update(open, Msg.MarkedLanguageChosen) ==== ((open, Nil)),
        Update(open, Msg.LanguageMarkMoved(1)) ==== ((open, Nil)),
        // Late keys of a pop-up that is closed.
        effects(home, Msg.LanguageSearched("ja"), Msg.LanguageMarkMoved(1), Msg.MarkedLanguageChosen) ==== Nil,
      )
    )
  }

  def languagesInFront: Result = {
    val open = after(home, Msg.OpenLanguages)
    Result.all(
      List(
        Update(open, Msg.ArrowPressed(1)) ==== ((open, Nil)),
        after(open, Msg.RouteChanged(Route.Gift(card))).languagePicker ==== none[LanguagePicker],
      )
    )
  }

  def giftKeepsLanguage: Result = inKorean { korean =>
    val secret        = GiftCard(PersonName.unsafeFrom("케빈"), none[Receiver], korean.language)
    val opened        = Model.initial(base, site, Route.Gift(secret))
    val (next, asked) = Update(opened, Msg.SiteLanguageChosen(korean))
    val sent          = after(home, Msg.FromTyped("Kevin"), Msg.WithoutNameSet(true), Msg.WrapGift)
    val toKorean      = Msg.SiteLanguageChosen(korean)
    Result.all(
      List(
        opened.messageLanguage ==== korean.language,
        next.page ==== opened.page,
        // The letters in the room do not start again.
        asked ==== List(
          Effect.ShowSiteLanguage(korean),
          Effect.StoreSiteLanguage(korean),
          Effect.SetTitle("크리스마스 메시지가 왔어요"),
        ),
        after(sent, Msg.SiteLanguageChosen(korean)).page ==== sent.page,
        after(sent, Msg.SiteLanguageChosen(korean), Msg.ChangeNames).form.language ==== english,
        after(sent, Msg.VisitGift, Msg.RouteChanged(Route.Gift(sent.form.card.getOrElse(card))), toKorean).form ====
          sent.form,
        // A receiver who goes back from the gift gets a form in the language of the site.
        after(gift, toKorean, Msg.RouteChanged(Route.Home)).form ==== GiftForm.empty(korean.language),
      )
    )
  }

  def shareTitle: Result = inKorean { korean =>
    val url = linkOf(shared).fold("")(_.url)
    Result.all(
      List(
        effects(shared, Msg.ShareLink) ==== List(Effect.ShareLink("A Christmas gift for Emma", url)),
        effects(after(shared, Msg.SiteLanguageChosen(korean)), Msg.ShareLink) ====
          List(Effect.ShareLink("Emma, 크리스마스 선물이 도착했어요", url)),
      )
    )
  }

  def arrowsTurnCamera: Result =
    Update(gift, Msg.ArrowPressed(-1)) ==== ((gift, List(Effect.TurnCamera(-1))))

  def builtWith: Result = {
    val (open, shown)    = Update(home, Msg.OpenBuiltWith)
    val (asked, hidden)  = Update(open, Msg.CloseBuiltWith)
    val (closed, focus)  = Update(open, Msg.BuiltWithClosed)
    // The browser can report the end of a pop-up that is already closed.
    val (again, nothing) = Update(closed, Msg.BuiltWithClosed)
    Result.all(
      List(
        home.builtWithOpen ==== false,
        open ==== home.copy(builtWithOpen = true),
        shown ==== List(Effect.ShowDialog(Ids.BuiltWithDialog)),
        // The page cannot get the focus before the browser closed the dialog.
        asked ==== open,
        hidden ==== List(Effect.HideDialog(Ids.BuiltWithDialog)),
        closed ==== home,
        focus ==== List(Effect.Focus(Ids.BuiltWithButton)),
        again ==== home,
        nothing ==== Nil,
      )
    )
  }

  def arrowsInPopUp: Result = {
    val open = after(gift, Msg.OpenBuiltWith)
    Update(open, Msg.ArrowPressed(1)) ==== ((open, Nil))
  }

  def popUpOnOtherPage: Result =
    after(gift, Msg.OpenBuiltWith, Msg.RouteChanged(Route.Home)).builtWithOpen ==== false
}
