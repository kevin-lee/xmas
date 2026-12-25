package kevinlee.xmas.app

import cats.derived.*
import cats.{Eq, Show}
import kevinlee.xmas.i18n.{Language, SiteLanguage}
import kevinlee.xmas.message.GiftBox
import kevinlee.xmas.model.{GiftCard, PersonName, Route}
import kevinlee.xmas.music.{PlayMode, Track}
import kevinlee.xmas.room.{DeskLamp, RoomLamp, RoomLamps}
import kevinlee.xmas.site.TrackedPage

/** What the application asks the browser to do, as data. [[Update]] gives these values, and `Main`
  * runs them. So the tests of [[Update]] need no browser.
  */
enum Effect derives Eq, Show {
  case MountRoom(capabilities: Capabilities)

  /** Hides the loading screen that `index.html` shows from the start. */
  case EndLoading
  case Go(route: Route)
  case SetTitle(title: String)

  /** Tells the browser the language of the page, and changes the texts of the loading screen. */
  case ShowSiteLanguage(site: SiteLanguage)
  case StoreSiteLanguage(site: SiteLanguage)
  case Focus(id: String)

  /** Moves the focus after the browser drew the page with the last change, because the element can be new. */
  case FocusWhenDrawn(id: String)

  /** Shows a `<dialog>` in front of the page. The page behind it then gets no click and no focus. */
  case ShowDialog(id: String)

  /** Shows a `<dialog>`, and scrolls its list to the element `shown`. */
  case ShowDialogAt(id: String, shown: String)
  case HideDialog(id: String)

  /** Scrolls a list until the element is in view. */
  case ScrollTo(id: String)

  /** Sends a page view to Google Analytics. A [[TrackedPage]] has no names, so Google does not get them. */
  case TrackPageView(base: String, page: TrackedPage)

  // the scene
  case WriteGift(to: Option[PersonName], language: Language, card: Option[GiftCard])
  case TurnGift(box: GiftBox)
  case ResetGift
  case TurnCamera(steps: Int)
  case SetLamps(lamps: RoomLamps)
  case RestoreLamps(lamps: RoomLamps)
  case StoreLamp(lamp: RoomLamp, switch: DeskLamp)

  // the link
  case DrawQr(url: String)
  case SaveQr(url: String)
  case ResetCopy
  case ResetOtherCopy
  case ShareLink(title: String, url: String)

  // the music
  case Play(track: Option[Track])
  case StorePlaying(playing: Boolean)
  case StoreMode(mode: PlayMode)
  case SetSound(volume: Int, muted: Boolean)
  case StoreSound(volume: Int, muted: Boolean)
  case RollTrack
  case AskPosition
  case Seek(seconds: Double)
  case AskSmallPage
}
