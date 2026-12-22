package kevinlee.xmas.music

import cats.{Eq, Show}
import cats.derived.*

/** The record on the turntable: the album "It's Christmas Again". */
object Playlist {

  val Title: String = "It's Christmas Again"

  /** The folder of the audio files, relative to the site root. */
  val Folder: String = "assets/audio/its-christmas-again/"

  /** The page of the playlist, where a visitor can listen to all of it. */
  val Link: String = "https://www.flowmusic.app/playlist/bd1c9520-cd6d-49f8-a173-f36bf539e27f"
}

/** A track of the record, in the order of the playlist.
  *
  * To add a track: add a case here with its title, and put the audio file in the folder of the
  * playlist. The name of the file is the title in lower case with `and` in place of `&` and `-` in
  * place of the spaces, and `.mp3` (see `slug` and `path`).
  */
enum Track(val title: String) derives Eq, Show {
  case GoldenWindows extends Track("Golden Windows")
  case SnowyEveningTown extends Track("Snowy Evening Town")
  case PineAndCandlelight extends Track("Pine & Candlelight")
  case CobblestoneCarol extends Track("Cobblestone Carol")
  case HearthsideGlow extends Track("Hearthside Glow")
  case TinselAndStarlight extends Track("Tinsel & Starlight")
  case MidnightSleighbell extends Track("Midnight Sleighbell")
  case FiresideCarol extends Track("Fireside Carol")

  def slug: String = title.toLowerCase.replace("&", "and").replace(' ', '-')

  /** The path of the audio file, relative to the site root. */
  def path: String = Playlist.Folder + slug + ".mp3"

  /** The place of the track in the playlist, from 1. */
  def number: Int = Track.all.indexOf(this) + 1
}

object Track {

  val all: List[Track] = Track.values.toList
}
