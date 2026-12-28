package kevinlee.xmas

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import kevinlee.xmas.app.*
import kevinlee.xmas.message.MessageFont
import kevinlee.xmas.model.{GiftAddress, Route}
import kevinlee.xmas.room.{ChristmasEvent, ChristmasQuality}
import kevinlee.xmas.three.ChristmasScene
import kevinlee.xmas.util.{
  Browser,
  EnterKey,
  FontService,
  LampService,
  LanguageService,
  LinkCopier,
  MusicService,
  NewTabLinks,
  QrCode,
  ReadableAddress,
  VisibleHeight
}
import kevinlee.xmas.view.{Ids, PageView}
import org.scalajs.dom as jsdom
import tyrian.classic.*
import tyrian.classic.syntax.fromEvent

import scala.concurrent.duration.*

/** The application. `Update` makes the decisions, and this object runs the effects in the browser. */
object Main extends TyrianIOApp[Msg, Model] {

  /** The scene of the room, after it is there. */
  private val scene: Ref[IO, Option[ChristmasScene]] = Ref.unsafe(none[ChristmasScene])

  def main(args: Array[String]): Unit = {
    ReadableAddress.install()
    NewTabLinks.install()
    LinkCopier.install()
    EnterKey.install()
    VisibleHeight.install()
    launch("app")
  }

  def router: Location => Msg =
    Routing.basic(
      internal => Msg.RouteChanged(Route.parse(internal)),
      _ => Msg.NoOp,
    )

  def init(flags: Map[String, String]): (Model, Cmd[IO, Msg]) = {
    val location = jsdom.window.location
    val model    =
      Model
        .initial(
          GiftAddress.baseOf(location.origin, location.pathname),
          LanguageService.siteLanguage(),
          Route.parse(location.href),
        )
    (
      model,
      Cmd.Batch[IO, Msg](
        Cmd.Run(LampService.load.map(Msg.LampsLoaded.apply)),
        Cmd.Run(MusicService.load.map(Msg.MusicLoaded.apply)),
        Cmd.Run(Browser.capabilities.map(Msg.CapabilitiesDetected.apply)),
        Cmd.Batch[IO, Msg](Update.start(model).map(run)),
      ),
    )
  }

  def update(model: Model): Msg => (Model, Cmd[IO, Msg]) = { msg =>
    val (next, effects) = Update(model, msg)
    (next, Cmd.Batch[IO, Msg](effects.map(run)))
  }

  def view(model: Model): Html[Msg] = PageView.view(model)

  def subscriptions(model: Model): Sub[IO, Msg] = {
    val audio                                = MusicService.element
    val progress: jsdom.Event => Option[Msg] = _ => Msg.MusicProgress(audio.currentTime, audio.duration).some
    Sub.Batch[IO, Msg](
      if (model.room === RoomState.Ready) sceneEvents else Sub.None,
      Sub.fromEvent[IO, jsdom.Event, Msg]("timeupdate", audio)(progress),
      Sub.fromEvent[IO, jsdom.Event, Msg]("durationchange", audio)(progress),
      Sub.fromEvent[IO, jsdom.Event, Msg](MusicService.Blocked, audio)(_ => Msg.MusicBlocked.some),
      Sub.fromEvent[IO, jsdom.Event, Msg]("ended", audio)(_ => Msg.MusicNext.some),
      Sub.fromEvent[IO, jsdom.CustomEvent, Msg](LinkCopier.Copied, jsdom.document)(copied(LinkCopy.Copied)),
      Sub.fromEvent[IO, jsdom.CustomEvent, Msg](LinkCopier.Selected, jsdom.document)(copied(LinkCopy.Selected)),
      Sub.fromEvent[IO, jsdom.KeyboardEvent, Msg]("keydown", jsdom.document)(arrowKey),
    )
  }

  /** The event has the id of the input with the link. */
  private def copied(result: LinkCopy)(event: jsdom.CustomEvent): Option[Msg] = event.detail match {
    case Ids.OtherUrl => Msg.OtherLinkCopied(result).some
    case _ => Msg.LinkCopied(result).some
  }

  private val sceneEvents: Sub[IO, Msg] =
    Sub.fromStream("scene-events", fs2.Stream.eval(scene.get).flatMap(_.fold(fs2.Stream.empty)(_.events)).map(msgOf))

  private def msgOf(event: ChristmasEvent): Msg = event match {
    case ChristmasEvent.GiftPressed => Msg.ToggleGift
    case ChristmasEvent.LettersSettled(box) => Msg.LettersSettled(box)
    case ChristmasEvent.TurntablePressed => Msg.TurntablePressed
    case ChristmasEvent.LampPressed(lamp) => Msg.LampPressed(lamp)
  }

  /** The left and right keys turn the camera, but not while the visitor types, moves a slider or chooses a language. */
  private def arrowKey(event: jsdom.KeyboardEvent): Option[Msg] = event.target match {
    case _: jsdom.HTMLInputElement | _: jsdom.HTMLSelectElement => none[Msg]
    case _ if event.ctrlKey || event.metaKey || event.altKey => none[Msg]
    case _ =>
      event.key match {
        case "ArrowLeft" => Msg.ArrowPressed(-1).some
        case "ArrowRight" => Msg.ArrowPressed(1).some
        case _ => none[Msg]
      }
  }

  // --- the effects --------------------------------------------------------------------------------------

  private def quiet(run: IO[Unit]): Cmd[IO, Msg] = Cmd.Run(run.as(Msg.NoOp))

  private def inScene(run: ChristmasScene => IO[Unit]): Cmd[IO, Msg] = quiet(scene.get.flatMap(_.traverse_(run)))

  private def run(effect: Effect): Cmd[IO, Msg] = effect match {
    case Effect.MountRoom(capabilities) => Cmd.Run(mountRoom(capabilities))
    case Effect.EndLoading => quiet(Browser.endLoading)
    case Effect.Go(route) =>
      Cmd.Batch[IO, Msg](Nav.pushUrl(Route.render(route)), Cmd.emit(Msg.RouteChanged(route)))
    case Effect.SetTitle(title) => quiet(Browser.setTitle(title))
    case Effect.ShowSiteLanguage(site) => quiet(LanguageService.show(site))
    case Effect.StoreSiteLanguage(site) => quiet(LanguageService.store(site))
    case Effect.TrackPageView(base, page) =>
      Cmd.Run(Browser.trackPageView(base, page).as(Msg.PageViewSent).handleError(_ => Msg.NoOp))
    case Effect.Focus(id) => quiet(Browser.focus(id))
    case Effect.FocusWhenDrawn(id) => quiet(Browser.focusWhenDrawn(id))
    case Effect.ShowDialog(id) => quiet(Browser.showDialog(id))
    case Effect.ShowDialogAt(id, shown) => quiet(Browser.showDialog(id) *> Browser.scrollTo(shown))
    case Effect.ScrollTo(id) => quiet(Browser.scrollTo(id))
    case Effect.HideDialog(id) => quiet(Browser.hideDialog(id))
    case Effect.WriteGift(to, language, card) =>
      // The form and the letter with no room need the font too.
      val font = MessageFont.of(language, to.toList ++ card.toList.map(_.from))
      Cmd.Batch[IO, Msg](quiet(FontService.load(font)), inScene(_.write(to, language, card)))
    case Effect.TurnGift(box) => inScene(_.turnGift(box))
    case Effect.ResetGift => inScene(_.resetGift)
    case Effect.TurnCamera(steps) => inScene(_.turn(steps))
    case Effect.SetLamps(lamps) => inScene(_.setLamps(lamps))
    case Effect.RestoreLamps(lamps) => inScene(_.restoreLamps(lamps))
    case Effect.StoreLamp(lamp, switch) => quiet(LampService.store(lamp, switch))
    case Effect.DrawQr(url) => Cmd.Run(QrCode.picture(url, QrCode.OnPage).map(Msg.QrDrawn(url, _)))
    case Effect.SaveQr(url) =>
      quiet(QrCode.picture(url, QrCode.InFile).flatMap(Browser.download("christmas-message-qr.png", _)))
    case Effect.ResetCopy => Cmd.Run(IO.sleep(1800.millis).as(Msg.LinkCopied(LinkCopy.Ready)))
    case Effect.ResetOtherCopy => Cmd.Run(IO.sleep(1800.millis).as(Msg.OtherLinkCopied(LinkCopy.Ready)))
    case Effect.ShareLink(title, url) => quiet(Browser.share(title, url))
    case Effect.Play(track) =>
      Cmd.Batch[IO, Msg](quiet(MusicService.play(track)), inScene(_.setMusic(track.isDefined)))
    case Effect.StorePlaying(playing) => quiet(MusicService.writePlaying(playing))
    case Effect.StoreMode(mode) => quiet(MusicService.writeMode(mode))
    case Effect.SetSound(volume, muted) => quiet(MusicService.setSound(volume, muted))
    case Effect.StoreSound(volume, muted) => quiet(MusicService.writeSound(volume, muted))
    case Effect.RollTrack => Cmd.Run(MusicService.roll.map(Msg.MusicNextRolled.apply))
    case Effect.AskPosition => Cmd.Run(MusicService.position.map(Msg.MusicPreviousAt.apply))
    case Effect.Seek(seconds) => quiet(MusicService.seek(seconds))
    case Effect.AskSmallPage => Cmd.Run(Browser.smallPage.map(Msg.TogglePlayer.apply))
  }

  private def mountRoom(capabilities: Capabilities): IO[Msg] =
    Browser
      .awaitElement(Ids.Room)
      .flatMap(ChristmasScene.create(_, ChristmasQuality.of(capabilities.coarsePointer)))
      .flatMap(made => scene.set(made.some))
      .as(Msg.RoomMounted)
      .handleErrorWith(error => IO.consoleForIO.errorln(error).as(Msg.RoomFailed))
}
