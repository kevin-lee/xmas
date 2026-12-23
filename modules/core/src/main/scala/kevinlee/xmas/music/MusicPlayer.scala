package kevinlee.xmas.music

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*

/** How the player chooses the next track. */
enum PlayMode derives Eq, Show {

  /** A random track that is not the current track. */
  case Shuffle

  /** The next track in the playlist. After the last track, the first track plays. */
  case InOrder

  def code: String = this match {
    case PlayMode.Shuffle => "shuffle"
    case PlayMode.InOrder => "in-order"
  }

  def toggled: PlayMode = this match {
    case PlayMode.Shuffle => PlayMode.InOrder
    case PlayMode.InOrder => PlayMode.Shuffle
  }
}

object PlayMode {

  val Default: PlayMode = PlayMode.Shuffle

  def parse(code: String): Option[PlayMode] = PlayMode.values.find(_.code === code.trim)
}

/** The state of the music player. It has no audio in it. The web module plays what it says.
  *
  * A `roll` is a random number from outside. With it, all functions here are pure.
  *
  * @param playing true when the visitor wants the music to play
  * @param volume  the volume in percent, from 0 to 100
  * @param muted   true when the visitor muted the music
  * @param history the tracks that played before the current track, the newest first
  */
final case class MusicPlayer(
  playing: Boolean,
  mode: PlayMode,
  volume: Int,
  muted: Boolean,
  track: Track,
  history: List[Track],
) derives Eq,
      Show

object MusicPlayer {

  /** The music volume in percent when the visitor has not chosen one. */
  val DefaultVolume: Int = 45

  /** The number of tracks that the Previous button can go back. */
  val MaxHistory: Int = 50

  /** After this time in seconds, the Previous button plays the current track again from the start. */
  val RestartAfterSeconds: Double = 3.0

  /** The number of the tracks of the playlist. */
  val TrackCount: Int = Track.all.length

  /** The first state. */
  def start(playing: Boolean, mode: PlayMode, volume: Int, muted: Boolean, roll: Int): MusicPlayer =
    MusicPlayer(
      playing = playing,
      mode = mode,
      volume = clampVolume(volume),
      muted = muted,
      track = firstTrack(mode, roll),
      history = Nil,
    )

  /** The first track. In shuffle mode it is random, and in order it is the first in the list. */
  def firstTrack(mode: PlayMode, roll: Int): Track = mode match {
    case PlayMode.Shuffle => pick(Track.all, roll).getOrElse(Track.GoldenWindows)
    case PlayMode.InOrder => Track.GoldenWindows
  }

  /** The track at a place of the list. The place after the last one is the first one. */
  private def trackAt(current: Track, step: Int): Track =
    pick(Track.all, Track.all.indexOf(current) + step).getOrElse(current)

  def nextTrack(mode: PlayMode, current: Track, roll: Int): Track = mode match {
    case PlayMode.Shuffle => pick(Track.all.filterNot(_ === current), roll).getOrElse(current)
    case PlayMode.InOrder => trackAt(current, 1)
  }

  def trackBefore(current: Track): Track = trackAt(current, -1)

  /** A volume in percent from 0 to 100. */
  def clampVolume(percent: Int): Int = math.min(100, math.max(0, percent))

  /** A volume in percent from a stored value or from the value of the volume slider. */
  def parseVolume(text: String): Option[Int] =
    text.trim.toIntOption.map(clampVolume)

  /** A time in seconds as `m:ss`. A time that is not known yet shows as `0:00`. */
  def formatTime(seconds: Double): String = {
    val total = if (seconds.isNaN || seconds.isInfinite || seconds < 0.0) 0 else seconds.toInt
    (total / 60).toString + ":" + f"${total % 60}%02d"
  }

  /** One track of a list. A list with no tracks gives no track. */
  private def pick(tracks: List[Track], roll: Int): Option[Track] =
    if (tracks.isEmpty) none[Track] else tracks.lift(Math.floorMod(roll, tracks.length))

  extension (player: MusicPlayer) {

    /** Goes to the next track. A track that ends goes to the next track in the same way. */
    def next(roll: Int): MusicPlayer =
      player.copy(
        track = MusicPlayer.nextTrack(player.mode, player.track, roll),
        history = (player.track :: player.history).take(MusicPlayer.MaxHistory)
      )

    /** Goes back to the track that played before. With no history, it goes to the track before in the playlist. */
    def previous: MusicPlayer = player.history match {
      case before :: older => player.copy(track = before, history = older)
      case Nil => player.copy(track = MusicPlayer.trackBefore(player.track))
    }

    def togglePlaying: MusicPlayer = player.copy(playing = !player.playing)

    def toggleMode: MusicPlayer = player.copy(mode = player.mode.toggled)

    /** True when the visitor hears nothing, also while the music plays. */
    def isSilent: Boolean = player.muted || player.volume === 0

    /** Turns the sound off, or on again at the volume of before. A volume of 0 has no sound to come
      * back, so the sound then comes back at the default volume.
      */
    def toggleMuted: MusicPlayer =
      if (player.isSilent)
        player.copy(muted = false, volume = if (player.volume === 0) MusicPlayer.DefaultVolume else player.volume)
      else player.copy(muted = true)

    /** Changes the volume. It also turns the sound on, because the visitor wants to hear the new volume. */
    def withVolume(percent: Int): MusicPlayer = player.copy(volume = MusicPlayer.clampVolume(percent), muted = false)
  }
}
