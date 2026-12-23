package kevinlee.xmas.view

import kevinlee.xmas.model.GiftCard

/** The texts of the music player, and the texts with the name of the receiver. The site is in English only. */
object Texts {
  val MusicPlayer: String   = "Music player"
  val MusicPlay: String     = "Play"
  val MusicPause: String    = "Pause"
  val MusicPrevious: String = "Previous track"
  val MusicNext: String     = "Next track"
  val MusicMode: String     = "Play mode"
  val MusicShuffle: String  = "Shuffle"
  val MusicInOrder: String  = "In order"
  val MusicSeek: String     = "Track position"
  val MusicVolume: String   = "Volume"
  val MusicMute: String     = "Mute"
  val MusicUnmute: String   = "Unmute"
  val MusicMuted: String    = "Muted"
  val MusicUnfold: String   = "Show the music player"
  val MusicFold: String     = "Fold the music player"

  val BuiltWithScala: String = "Built with Scala"
  val BuiltWithStack: String = "Scala 3 · Scala.js · Tyrian"
  val BuiltWithHint: String  = "Built with Scala: show the libraries that build the site"
  val BuiltWithIntro: String =
    "This site is written in Scala 3. These are the languages, the libraries and the tools that build it. Each link opens in a new tab."
  val Close: String          = "Close"

  private val Anyone: String = "you"

  private def receiverOf(card: GiftCard): String = card.to.fold(Anyone)(_.name.value)

  /** The title of the browser tab of a gift, with no name. */
  val XmasMessage: String = "A Xmas message for " + Anyone

  /** The title of the browser tab of a gift, with the name of the receiver. */
  def xmasMessageFor(card: GiftCard): String = "A Xmas message for " + receiverOf(card)

  /** The heading of the welcome screen, and of the gift page with no room. */
  def christmasMessageFor(card: GiftCard): String = "A Christmas message for " + receiverOf(card)

  /** The title of the link in the share sheet of the device. */
  def christmasGiftFor(card: GiftCard): String = "A Christmas gift for " + receiverOf(card)

  /** The title of the page with the link. The sender reads it. */
  def ready(card: GiftCard): String =
    card.to.fold("Your gift is ready")(to => "The gift for " + to.name.value + " is ready")

  def openPlaylist(title: String): String = "Open the playlist " + title + " in a new tab"
}
