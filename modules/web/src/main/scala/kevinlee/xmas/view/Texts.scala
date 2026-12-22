package kevinlee.xmas.view

/** The texts of the music player. The site is in English only. */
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
  val MusicUnfold: String   = "Show the music player"
  val MusicFold: String     = "Fold the music player"

  def openPlaylist(title: String): String = "Open the playlist " + title + " in a new tab"
}
