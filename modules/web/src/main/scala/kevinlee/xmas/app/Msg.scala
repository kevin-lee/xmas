package kevinlee.xmas.app

import kevinlee.xmas.i18n.{Greeting, Language, SiteLanguage}
import kevinlee.xmas.message.GiftBox
import kevinlee.xmas.model.{Route, ShareTarget}
import kevinlee.xmas.music.MusicPlayer
import kevinlee.xmas.room.{RoomLamp, RoomLamps}

/** What the visitor or the browser did. */
enum Msg {
  case NoOp
  case CapabilitiesDetected(capabilities: Capabilities)
  case RoomMounted
  case RoomFailed
  case RouteChanged(route: Route)

  /** A page view is sent and the Google tag of each ID is ready, or the site has no Google tag. */
  case PageViewSent

  /** The visitor chose the language of the site. */
  case SiteLanguageChosen(site: SiteLanguage)

  // the form and the link
  case FromTyped(text: String)
  case ToTyped(text: String)

  /** The sender selected or cleared the checkbox for a gift with no name. */
  case WithoutNameSet(selected: Boolean)
  case MessageLanguageChosen(language: Language)
  case GreetingChosen(greeting: Greeting)
  case WrapGift
  case QrDrawn(url: String, picture: String)
  case LinkCopied(result: LinkCopy)
  case ShareTargetChosen(target: ShareTarget)
  case SaveQr
  case ShareLink
  case VisitGift
  case ChangeNames

  // the pop-up with the languages of a message
  case OpenLanguages
  case LanguageSearched(query: String)

  /** An arrow key moved the mark in the list, down with a positive number. */
  case LanguageMarkMoved(steps: Int)

  /** The Enter key in the search chose the language with the mark. */
  case MarkedLanguageChosen
  case CloseLanguages

  /** The browser closed the pop-up, after [[CloseLanguages]], a choice or the Escape key. */
  case LanguagesClosed

  // the gift
  case ToggleGift
  case LettersSettled(box: GiftBox)
  case SendYourOwn
  case BackToLink
  case EnterRoom
  case ArrowPressed(steps: Int)

  // the pop-up with the libraries of the site
  case OpenBuiltWith
  case CloseBuiltWith

  /** The browser closed the pop-up, after [[CloseBuiltWith]] or after the Escape key. */
  case BuiltWithClosed

  // the lamps and the music
  case LampsLoaded(lamps: RoomLamps)
  case LampPressed(lamp: RoomLamp)
  case MusicBlocked
  case MusicLoaded(player: MusicPlayer)
  case ToggleMusic
  case MusicNext
  case MusicNextRolled(roll: Int)
  case MusicPrevious
  case MusicPreviousAt(seconds: Double)
  case ToggleMusicMode
  case ToggleMuted
  case SetVolume(percent: Int)
  case SeekMusic(seconds: Double)
  case MusicProgress(seconds: Double, duration: Double)
  case TurntablePressed
  case TogglePlayer(small: Boolean)
  case OpenPlayer
  case CollapsePlayer
}
