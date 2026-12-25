package kevinlee.xmas.app

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.xmas.i18n.{Greeting, Language, SiteLanguage}
import kevinlee.xmas.message.GiftBox
import kevinlee.xmas.model.{GiftCard, LinkTest, PersonName, Receiver, Route}
import kevinlee.xmas.music.{MusicPlayer, Track, VolumeControl}
import kevinlee.xmas.room.{RecordPlayerPanel, RoomLamps}

import scala.scalajs.js.JSStringOps.*
import scala.scalajs.js.UnicodeNormalizationForm

/** What the browser can do. */
final case class Capabilities(
  webgl: Boolean,
  coarsePointer: Boolean,
  canShare: Boolean,
  volume: VolumeControl,
) derives Eq,
      Show

/** Who chose the language of the message in the form. */
enum LanguageChoice derives Eq, Show {

  /** Nobody chose it, so it is the language of the site, and it changes with it. */
  case FollowsSite

  /** The sender chose it, or the form is the one of a link. A change of the language of the site does not change it. */
  case Chosen
}

/** What the sender typed and chose. `language` is the language of the message, and `greeting` is one of its greetings.
  * `withoutName` is true when the sender
  * selected a gift with no name. The typed name stays in `to`, but the gift does not have it. `checked` is true after the sender pressed the button, and then the form shows what is missing.
  */
final case class GiftForm(
  from: String,
  to: String,
  withoutName: Boolean,
  language: Language,
  languageChoice: LanguageChoice,
  greeting: Greeting,
  checked: Boolean,
) derives Eq,
      Show

object GiftForm {

  /** A new form with no names. The message starts in `site`, the language of the site. */
  def empty(site: Language): GiftForm =
    GiftForm("", "", withoutName = false, site, LanguageChoice.FollowsSite, site.defaultGreeting, checked = false)

  /** The name in a typed text. Some devices type "é" as "e" and an accent, or "한" as 3 letters. The
    * composed form of Unicode (NFC) makes them 1 character, so the link is short and always the same.
    */
  private def nameOf(typed: String): Option[PersonName] =
    PersonName.fromInput(typed.normalize(UnicodeNormalizationForm.NFC))

  def of(card: GiftCard): GiftForm = GiftForm(
    card.from.value,
    card.to.fold("")(_.name.value),
    withoutName = card.to.isEmpty,
    card.language,
    LanguageChoice.Chosen,
    card.to.fold(card.language.defaultGreeting)(_.greeting),
    checked = false,
  )

  extension (form: GiftForm) {
    def sender: Option[PersonName]   = GiftForm.nameOf(form.from)
    def receiver: Option[PersonName] = if (form.withoutName) none[PersonName] else GiftForm.nameOf(form.to)

    /** Whether the sender still has to type a name in To or to select a gift with no name. */
    def receiverMissing: Boolean = form.receiver.isEmpty && !form.withoutName

    /** The card, when the form has everything that it needs. */
    def card: Option[GiftCard] =
      form
        .sender
        .filterNot(_ => form.receiverMissing)
        .map(GiftCard(_, form.receiver.map(Receiver(_, form.greeting)), form.language))

    private def in(next: Language): GiftForm = form.copy(language = next, greeting = next.greetingLike(form.greeting))

    /** The form after the sender chose a language for the message. */
    def withChosen(next: Language): GiftForm = form.in(next).copy(languageChoice = LanguageChoice.Chosen)

    /** The form after a change of the language of the site. */
    def withSite(next: Language): GiftForm = form.languageChoice match {
      case LanguageChoice.FollowsSite => form.in(next)
      case LanguageChoice.Chosen => form
    }
  }
}

/** The state of the button that copies the link. */
enum LinkCopy derives Eq, Show {
  case Ready
  case Copied

  /** The browser refused the clipboard. The link is selected then, so that the visitor can copy it. */
  case Selected
}

/** The link for the apps whose preview opens the first page with the link of the site. */
final case class OtherLink(url: String, copy: LinkCopy) derives Eq, Show

/** A link to share: the address, and the picture of its QR code when it is ready. `other` is there only when the page has a
  * second link.
  */
final case class SharedLink(
  card: GiftCard,
  url: String,
  other: Option[OtherLink],
  qr: Option[String],
  copy: LinkCopy,
) derives Eq,
      Show

object SharedLink {
  extension (link: SharedLink) {

    /** The link with no result of an older copy. */
    def withNoCopy: SharedLink =
      link.copy(copy = LinkCopy.Ready, other = link.other.map(_.copy(copy = LinkCopy.Ready)))
  }
}

enum Page derives Eq, Show {

  /** The form. `broken` is true when the visitor came with a link that nobody can read. */
  case Ask(broken: Boolean)

  /** The link and the QR code. */
  case Share(link: SharedLink)

  /** The gift. `settled` is true when all letters reached the end of their way. */
  case Gift(card: GiftCard, box: GiftBox, settled: Boolean)
}

/** The state of the 3D room. */
enum RoomState derives Eq, Show {
  case Loading
  case Ready

  /** The browser cannot draw the room. The pages then show without it, and the message is a text. */
  case Missing
}

/** The welcome screen before the gift. It is there only to get the first click of the visitor,
  * because a browser can block the music until then.
  */
enum Welcome derives Eq, Show {

  /** The browser did not block the music so far. */
  case NotNeeded
  case Shown

  /** The visitor came in. The welcome screen does not come back. */
  case Done
}

/** `site` is the language of the site. `titleHasName` is false until Google Analytics can no longer read the title of the
  * browser tab. `builtWithOpen` is true while the pop-up with the libraries of the site shows, and `languagePicker` is
  * there while the pop-up with the languages of a message shows. `linkTest` is the test of the links, when one runs.
  */
final case class Model(
  base: String,
  linkTest: Option[LinkTest],
  site: SiteLanguage,
  page: Page,
  sent: Option[SharedLink],
  welcome: Welcome,
  form: GiftForm,
  capabilities: Option[Capabilities],
  room: RoomState,
  music: Option[MusicPlayer],
  musicTime: Double,
  musicDuration: Double,
  recordPlayer: RecordPlayerPanel,
  lamps: RoomLamps,
  titleHasName: Boolean,
  builtWithOpen: Boolean,
  languagePicker: Option[LanguagePicker],
) derives Eq,
      Show

object Model {

  /** The first model. `base` is the address of the site with no query and no `#` part. */
  def initial(base: String, site: SiteLanguage, route: Route): Model = Model(
    base = base,
    linkTest = none[LinkTest],
    site = site,
    page = pageOf(route),
    sent = none[SharedLink],
    welcome = Welcome.NotNeeded,
    form = GiftForm.empty(site.language),
    capabilities = none[Capabilities],
    room = RoomState.Loading,
    music = none[MusicPlayer],
    musicTime = 0.0,
    musicDuration = 0.0,
    recordPlayer = RecordPlayerPanel.Default,
    lamps = RoomLamps.Default,
    titleHasName = false,
    builtWithOpen = false,
    languagePicker = none[LanguagePicker],
  )

  def pageOf(route: Route): Page = route match {
    case Route.Home => Page.Ask(broken = false)
    case Route.BrokenGift => Page.Ask(broken = true)
    case Route.Gift(card) => Page.Gift(card, GiftBox.Closed, settled = true)
  }

  extension (model: Model) {

    /** Whether a pop-up is in front of the page. */
    def hasPopUp: Boolean = model.builtWithOpen || model.languagePicker.isDefined

    /** The page that shows. Until the room is there or failed, the visitor sees only the loading screen. */
    def shownPage: Option[Page] = model.room match {
      case RoomState.Loading => none[Page]
      case RoomState.Ready | RoomState.Missing => model.page.some
    }

    /** The gift page, when it shows. */
    def giftCard: Option[GiftCard] = model.page match {
      case Page.Gift(card, _, _) => card.some
      case Page.Ask(_) | Page.Share(_) => none[GiftCard]
    }

    /** The link of the gift on the page, when the sender looks at their own gift. */
    def preview: Option[SharedLink] = model.giftCard.flatMap(card => model.sent.filter(_.card === card))

    /** The name on the tag of the gift box. While the sender types, the tag shows the name so far. */
    def receiver: Option[PersonName] = model.page match {
      case Page.Gift(card, _, _) => card.to.map(_.name)
      case Page.Ask(_) | Page.Share(_) => model.form.receiver
    }

    /** The language of the name tag and of the message: the one of the gift, or the one that the sender chose so far. */
    def messageLanguage: Language = model.giftCard.fold(model.form.language)(_.language)

    /** The track that must play now. The music plays only on the gift page. */
    def wantedTrack: Option[Track] = model.giftCard *> model.music.filter(_.playing).map(_.track)

    /** What the music player offers for the volume on this device. */
    def volumeControl: VolumeControl = model.capabilities.fold(VolumeControl.Default)(_.volume)

    /** How the music player shows. When the visitor did not choose, it makes room for the message. */
    def shownPlayer: RecordPlayerPanel = model.page match {
      case Page.Gift(_, GiftBox.Open, _) if model.recordPlayer === RecordPlayerPanel.Auto => RecordPlayerPanel.Collapsed
      case Page.Gift(_, _, _) | Page.Ask(_) | Page.Share(_) => model.recordPlayer
    }
  }
}
