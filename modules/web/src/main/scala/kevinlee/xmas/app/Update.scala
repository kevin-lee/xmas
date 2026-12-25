package kevinlee.xmas.app

import cats.syntax.all.*
import kevinlee.xmas.i18n.{Language, SiteLanguage}
import kevinlee.xmas.message.GiftBox
import kevinlee.xmas.model.{GiftAddress, GiftCard, Route}
import kevinlee.xmas.music.MusicPlayer
import kevinlee.xmas.room.RecordPlayerPanel
import kevinlee.xmas.site.TrackedPage
import kevinlee.xmas.util.LanguageNames
import kevinlee.xmas.view.{Ids, Texts}

/** The decisions of the application, as pure functions. */
object Update {

  type Result = (Model, List[Effect])

  private def only(model: Model): Result = (model, Nil)

  /** The title of the browser tab. The Google tag sends it by itself when it starts, before it reads any command of the
    * page. So the title has no name until [[Msg.PageViewSent]]. After that, the tag sends the title of [[TrackedPage]].
    */
  def titleOf(model: Model): String = model.page match {
    case Page.Gift(card, _, _) =>
      if (model.titleHasName) Texts.tabTitleFor(model.site.texts, card) else model.site.texts.gift.tabTitleForAnyone
    case Page.Ask(_) | Page.Share(_) => model.site.texts.form.title
  }

  /** The page for Google Analytics, with no names. */
  def trackedPageOf(page: Page): TrackedPage = page match {
    case Page.Ask(false) => TrackedPage.Form
    case Page.Ask(true) => TrackedPage.BrokenLink
    case Page.Share(_) => TrackedPage.Link
    case Page.Gift(_, _, _) => TrackedPage.Gift
  }

  private def pageView(model: Model): Effect = Effect.TrackPageView(model.base, trackedPageOf(model.page))

  /** Whether both are the same page for the visitor. The QR code of a link or an open box does not make a new page. */
  private def samePage(before: Page, now: Page): Boolean = (before, now) match {
    case (Page.Gift(old, _, _), Page.Gift(card, _, _)) => old === card
    case _ => trackedPageOf(before) === trackedPageOf(now)
  }

  /** What the application does once, when it starts. */
  def start(model: Model): List[Effect] = List(Effect.ShowSiteLanguage(model.site), pageView(model))

  private def linkOf(model: Model, card: GiftCard): SharedLink = SharedLink(
    card,
    model.linkTest.fold(GiftAddress.Current)(_.address).of(model.base, card),
    model.linkTest.flatMap(_.other).map(other => OtherLink(other.of(model.base, card), LinkCopy.Ready)),
    none[String],
    LinkCopy.Ready,
  )

  /** What the scene and the music need for the page of now. */
  private def pageEffects(model: Model): List[Effect] = List(
    Effect.SetTitle(titleOf(model)),
    Effect.ResetGift,
    Effect.WriteGift(model.receiver, model.messageLanguage, model.giftCard),
    Effect.Play(model.wantedTrack),
  )

  private def linkOn(page: Page): Option[SharedLink] = page match {
    case Page.Share(link) => link.some
    case Page.Ask(_) | Page.Gift(_, _, _) => none[SharedLink]
  }

  private def openRoute(model: Model, route: Route): Result = {
    // The form and the link have the same address. The sender who comes back from the gift gets the link.
    val link    = route match {
      case Route.Home => model.preview.map(_.withNoCopy).orElse(linkOn(model.page))
      case Route.Gift(_) | Route.BrokenGift => none[SharedLink]
    }
    // The Back button of the browser can change the page while the pop-up is open.
    val updated = model.copy(
      page = link.fold(Model.pageOf(route))(Page.Share.apply),
      builtWithOpen = false,
      languagePicker = none[LanguagePicker],
    )
    val back    = link.toList.flatMap { shared =>
      Effect.Focus(Ids.ShareTitle) :: Option.when(shared.qr.isEmpty)(Effect.DrawQr(shared.url)).toList
    }
    (updated, pageEffects(updated) ++ back)
  }

  private def withForm(model: Model, form: GiftForm): Result = {
    val updated = model.copy(form = form)
    // The tag of the gift box shows the name while the sender types it, in the language of the message.
    val same    = updated.receiver === model.receiver && updated.messageLanguage === model.messageLanguage
    val effects = if (same) Nil else List(Effect.WriteGift(updated.receiver, updated.messageLanguage, none))
    (updated, effects)
  }

  /** The message in the form follows the language of the site, until the sender chooses a language for it. A gift and a
    * link do not change, because their language is in the link, and the form of a link keeps the language too.
    */
  private def withSite(model: Model, site: SiteLanguage): Result = {
    val (next, effects) = withForm(model.copy(site = site), model.form.withSite(site.language))
    (
      next,
      List(Effect.ShowSiteLanguage(site), Effect.StoreSiteLanguage(site), Effect.SetTitle(titleOf(next))) ++ effects,
    )
  }

  /** The languages in the pop-up, with a new search or a new mark. */
  private def withPicker(model: Model)(change: LanguagePicker => LanguagePicker): Result =
    model.languagePicker.fold(only(model)) { picker =>
      val next = change(picker)
      (
        model.copy(languagePicker = next.some),
        next.marked.map(language => Effect.ScrollTo(Ids.messageLanguage(language))).toList,
      )
    }

  /** The browser closes the pop-up and then sends [[Msg.LanguagesClosed]]. */
  private def chooseLanguage(model: Model, language: Language): Result = {
    val (next, effects) = withForm(model, model.form.withChosen(language))
    (
      next.copy(languagePicker = next.languagePicker.map(_.copy(chosen = true))),
      effects ++ model.languagePicker.as(Effect.HideDialog(Ids.LanguagesDialog)).toList,
    )
  }

  /** The focus after the pop-up with the languages closed. After a choice it goes to the next input of the form, because
    * Enter on the button would only open the pop-up again. With no choice it goes back to the button.
    */
  private def focusAfter(picker: LanguagePicker, form: GiftForm): Effect =
    if (picker.chosen) Effect.FocusWhenDrawn(form.receiver.fold(Ids.Wrap)(_ => Ids.greeting(form.greeting)))
    else Effect.Focus(Ids.MessageLanguage)

  private def withMusic(model: Model)(change: MusicPlayer => (MusicPlayer, List[Effect])): Result =
    model.music.fold(only(model)) { player =>
      val (next, effects) = change(player)
      val fresh           = next.track =!= player.track
      val updated         = model.copy(
        music = next.some,
        musicTime = if (fresh) 0.0 else model.musicTime,
        musicDuration = if (fresh) 0.0 else model.musicDuration,
      )
      (updated, effects :+ Effect.Play(updated.wantedTrack))
    }

  private def withSound(model: Model)(change: MusicPlayer => MusicPlayer): Result =
    withMusic(model) { player =>
      val next = change(player)
      (next, List(Effect.SetSound(next.volume, next.muted), Effect.StoreSound(next.volume, next.muted)))
    }

  private def withLink(model: Model)(change: SharedLink => (SharedLink, List[Effect])): Result = model.page match {
    case Page.Share(link) =>
      val (next, effects) = change(link)
      (model.copy(page = Page.Share(next)), effects)
    case Page.Ask(_) | Page.Gift(_, _, _) => only(model)
  }

  private def wrap(model: Model): Result = model.form.card match {
    case Some(card) =>
      val link = linkOf(model, card)
      // The form keeps the names as the receiver will see them.
      (
        model.copy(page = Page.Share(link), form = GiftForm.of(card)),
        List(
          Effect.DrawQr(link.url),
          Effect.WriteGift(card.to.map(_.name), card.language, none[GiftCard]),
          Effect.Focus(Ids.ShareTitle)
        ),
      )
    case None =>
      val missing = if (model.form.sender.isEmpty) Ids.From else Ids.To
      (model.copy(form = model.form.copy(checked = true)), List(Effect.Focus(missing)))
  }

  /** The next model and the effects. A move to another page also sends a page view. The first address comes through
    * the router too, but it is the page of the first model, so only [[start]] sends its page view.
    */
  def apply(model: Model, msg: Msg): Result = {
    val (next, effects) = decide(model, msg)
    (next, if (samePage(model.page, next.page)) effects else effects :+ pageView(next))
  }

  private def decide(model: Model, msg: Msg): Result = msg match {
    case Msg.NoOp => only(model)

    case Msg.CapabilitiesDetected(capabilities) =>
      val updated = model.copy(capabilities = capabilities.some)
      if (capabilities.webgl) (updated, List(Effect.MountRoom(capabilities)))
      else (updated.copy(room = RoomState.Missing), List(Effect.EndLoading, Effect.SetTitle(titleOf(updated))))

    case Msg.RoomMounted =>
      val updated = model.copy(room = RoomState.Ready)
      (updated, Effect.EndLoading :: Effect.RestoreLamps(updated.lamps) :: pageEffects(updated))

    case Msg.RoomFailed => (model.copy(room = RoomState.Missing), List(Effect.EndLoading))

    case Msg.RouteChanged(route) =>
      openRoute(model, route)

    case Msg.PageViewSent =>
      val updated = model.copy(titleHasName = true)
      if (model.titleHasName) only(model) else (updated, List(Effect.SetTitle(titleOf(updated))))

    case Msg.SiteLanguageChosen(site) => withSite(model, site)

    case Msg.FromTyped(text) => withForm(model, model.form.copy(from = text))
    case Msg.ToTyped(text) => withForm(model, model.form.copy(to = text))
    case Msg.WithoutNameSet(selected) => withForm(model, model.form.copy(withoutName = selected))
    case Msg.MessageLanguageChosen(language) => chooseLanguage(model, language)

    case Msg.OpenLanguages =>
      val current = model.form.language
      (
        model.copy(languagePicker = LanguagePicker.start(current).some),
        List(Effect.ShowDialogAt(Ids.LanguagesDialog, Ids.messageLanguage(current))),
      )
    case Msg.LanguageSearched(query) =>
      withPicker(model)(_.searched(query, LanguageNames.in(model.site), model.form.language))
    case Msg.LanguageMarkMoved(steps) => withPicker(model)(_.moved(steps, LanguageNames.in(model.site)))
    case Msg.MarkedLanguageChosen =>
      model.languagePicker.flatMap(_.marked).fold(only(model))(chooseLanguage(model, _))
    case Msg.CloseLanguages => (model, List(Effect.HideDialog(Ids.LanguagesDialog)))
    case Msg.LanguagesClosed =>
      model.languagePicker.fold(only(model)) { picker =>
        (model.copy(languagePicker = none[LanguagePicker]), List(focusAfter(picker, model.form)))
      }

    case Msg.GreetingChosen(greeting) => withForm(model, model.form.copy(greeting = greeting))
    case Msg.WrapGift => wrap(model)

    case Msg.QrDrawn(url, picture) =>
      // The picture of an older link can arrive late.
      withLink(model)(link => (if (link.url === url) link.copy(qr = picture.some) else link, Nil))

    case Msg.LinkCopied(result) =>
      withLink(model) { link =>
        (link.copy(copy = result), if (result === LinkCopy.Ready) Nil else List(Effect.ResetCopy))
      }

    case Msg.OtherLinkCopied(result) =>
      withLink(model) { link =>
        // After a refusal, the page shows the address, and it must stay there until the visitor copied it.
        val effects = result match {
          case LinkCopy.Copied => List(Effect.ResetOtherCopy)
          case LinkCopy.Ready | LinkCopy.Selected => Nil
        }
        (link.copy(other = link.other.map(_.copy(copy = result))), effects)
      }

    case Msg.SaveQr => withLink(model)(link => (link, List(Effect.SaveQr(link.url))))
    case Msg.ShareLink =>
      withLink(model)(link =>
        (link, List(Effect.ShareLink(Texts.shareTitleFor(model.site.texts, link.card), link.url)))
      )
    case Msg.VisitGift =>
      withLink(model.copy(sent = linkOn(model.page)))(link => (link, List(Effect.Go(Route.Gift(link.card)))))

    case Msg.ChangeNames =>
      (model.copy(page = Page.Ask(broken = false)), List(Effect.Focus(Ids.From)))

    case Msg.ToggleGift =>
      model.page match {
        case Page.Gift(card, box, _) =>
          val next  = box.toggled
          // The message needs the place of the player, so a player that the visitor opened folds again.
          val panel =
            if (next.isOpen && model.recordPlayer === RecordPlayerPanel.Open) RecordPlayerPanel.Auto
            else model.recordPlayer
          // Without the room there are no letters on a way, so the message is there at once.
          (
            model.copy(
              page = Page.Gift(card, next, settled = model.room === RoomState.Missing),
              recordPlayer = panel,
            ),
            List(Effect.TurnGift(next)),
          )
        case Page.Ask(_) | Page.Share(_) => only(model)
      }

    case Msg.LettersSettled(end) =>
      model.page match {
        // An end that the letters reached before the last click is old news.
        case Page.Gift(card, box, _) if box === end => only(model.copy(page = Page.Gift(card, box, settled = true)))
        case Page.Gift(_, _, _) | Page.Ask(_) | Page.Share(_) => only(model)
      }

    case Msg.SendYourOwn => (model.copy(form = GiftForm.empty(model.site.language)), List(Effect.Go(Route.Home)))
    case Msg.BackToLink => (model, List(Effect.Go(Route.Home)))
    case Msg.EnterRoom => (model.copy(welcome = Welcome.Done), List(Effect.Focus(Ids.GiftButton)))
    // The arrow keys scroll a pop-up while it is open.
    case Msg.ArrowPressed(steps) => (model, if (model.hasPopUp) Nil else List(Effect.TurnCamera(steps)))

    case Msg.OpenBuiltWith => (model.copy(builtWithOpen = true), List(Effect.ShowDialog(Ids.BuiltWithDialog)))
    case Msg.CloseBuiltWith => (model, List(Effect.HideDialog(Ids.BuiltWithDialog)))
    // Only now the page can get the focus: while the dialog shows, the browser refuses it.
    case Msg.BuiltWithClosed =>
      if (model.builtWithOpen) (model.copy(builtWithOpen = false), List(Effect.Focus(Ids.BuiltWithButton)))
      else only(model)

    case Msg.LampsLoaded(lamps) => (model.copy(lamps = lamps), List(Effect.RestoreLamps(lamps)))

    case Msg.LampPressed(lamp) =>
      val lamps = model.lamps.toggled(lamp)
      (model.copy(lamps = lamps), List(Effect.SetLamps(lamps), Effect.StoreLamp(lamp, lamps.of(lamp))))

    case Msg.MusicBlocked =>
      // The sender already clicked, and a visitor who opened the box is already in the room.
      val outside = model.welcome === Welcome.NotNeeded && model.preview.isEmpty && boxOf(model).exists(!_.isOpen)
      only(if (outside) model.copy(welcome = Welcome.Shown) else model)

    case Msg.MusicLoaded(player) =>
      val updated = model.copy(music = player.some)
      (updated, List(Effect.SetSound(player.volume, player.muted), Effect.Play(updated.wantedTrack)))

    case Msg.ToggleMusic =>
      withMusic(model) { player =>
        val next = player.togglePlaying
        (next, List(Effect.StorePlaying(next.playing)))
      }

    case Msg.MusicNext => (model, List(Effect.RollTrack))
    case Msg.MusicNextRolled(roll) => withMusic(model)(player => (player.next(roll), Nil))
    case Msg.MusicPrevious => (model, List(Effect.AskPosition))

    case Msg.MusicPreviousAt(seconds) =>
      // As in music apps: after the first seconds, Previous plays the current track again from the start.
      if (seconds > MusicPlayer.RestartAfterSeconds) (model, List(Effect.Seek(0.0)))
      else withMusic(model)(player => (player.previous, Nil))

    case Msg.ToggleMusicMode =>
      withMusic(model) { player =>
        val next = player.toggleMode
        (next, List(Effect.StoreMode(next.mode)))
      }

    case Msg.ToggleMuted => withSound(model)(_.toggleMuted)
    case Msg.SetVolume(percent) => withSound(model)(_.withVolume(percent))

    case Msg.SeekMusic(seconds) => (model.copy(musicTime = seconds), List(Effect.Seek(seconds)))

    case Msg.MusicProgress(seconds, duration) =>
      val known = if (duration.isNaN || duration.isInfinite) 0.0 else duration
      only(model.copy(musicTime = seconds, musicDuration = known))

    case Msg.TurntablePressed => (model, model.giftCard.as(Effect.AskSmallPage).toList)
    case Msg.TogglePlayer(small) => only(model.copy(recordPlayer = model.shownPlayer.toggled(small)))
    case Msg.OpenPlayer => (model.copy(recordPlayer = RecordPlayerPanel.Open), List(Effect.Focus(Ids.PlayerFold)))
    case Msg.CollapsePlayer =>
      (model.copy(recordPlayer = RecordPlayerPanel.Collapsed), List(Effect.Focus(Ids.PlayerTab)))
  }

  /** Runs `msgs` one after the other. */
  def all(model: Model, msgs: List[Msg]): Result = msgs.foldLeft(only(model)) {
    case ((current, effects), msg) =>
      val (next, more) = apply(current, msg)
      (next, effects ++ more)
  }

  /** The gift box of the page, when the gift shows. */
  def boxOf(model: Model): Option[GiftBox] = model.page match {
    case Page.Gift(_, box, _) => box.some
    case Page.Ask(_) | Page.Share(_) => none[GiftBox]
  }
}
