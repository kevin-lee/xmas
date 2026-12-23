package kevinlee.xmas.util

import cats.effect.IO
import cats.syntax.all.*
import kevinlee.xmas.music.{MusicPlayer, PlayMode, Track}
import org.scalajs.dom

import scala.scalajs.js

/** Plays the Christmas music, and keeps the choices of the music player in localStorage.
  *
  * This object is the imperative audio boundary. It has one audio element. The element gets the
  * file of a track only when that track must play, so a visitor downloads only the tracks that they hear. The
  * pure state of the player is `MusicPlayer` in the core module.
  *
  * A browser can block audio until the visitor clicks or presses a key. The service then waits
  * for the first click, tap or key press and tries again, and tells the application with the event
  * [[MusicService.Blocked]] on the audio element. It also pauses the music while the
  * browser tab is hidden.
  */
object MusicService {

  /** The event on [[element]] when the browser blocks the music. */
  val Blocked: String = "xmas-blocked"

  private val PlayingKey = "xmas.music"
  private val ModeKey    = "xmas.music.mode"
  private val VolumeKey  = "xmas.music.volume"
  private val MutedKey   = "xmas.music.muted"

  /** The audio element. The application listens to its events: `timeupdate`, `durationchange` and `ended`. */
  val element: dom.HTMLAudioElement = {
    val audio =
      dom.document.createElement("audio").asInstanceOf[dom.HTMLAudioElement] // scalafix:ok DisableSyntax.asInstanceOf
    audio.preload = "auto"
    audio
  }

  /** The track whose file the audio element has now. */
  private var loaded: Option[Track] = none // scalafix:ok DisableSyntax.var

  /** The track that must play now, or `None` for silence. */
  private var wanted: Option[Track] = none // scalafix:ok DisableSyntax.var

  private var waitingForGesture: Boolean = false // scalafix:ok DisableSyntax.var

  private var visibilityListening: Boolean = false // scalafix:ok DisableSyntax.var

  // --- stored choices ----------------------------------------------------------------

  /** A random number from 0 for the choices of the shuffle mode. It comes from `Math.random()` of the browser. */
  val roll: IO[Int] =
    IO((js.Math.random() * Int.MaxValue.toDouble).toInt)

  /** The first state of the player from the stored choices. With no stored choices, the music plays in shuffle mode. */
  val load: IO[MusicPlayer] =
    for {
      playing <- Browser.read(PlayingKey).map(stored => !stored.contains("off"))
      mode    <- Browser.read(ModeKey).map(_.flatMap(PlayMode.parse).getOrElse(PlayMode.Default))
      volume  <- Browser.read(VolumeKey).map(_.flatMap(MusicPlayer.parseVolume).getOrElse(MusicPlayer.DefaultVolume))
      muted   <- Browser.read(MutedKey).map(_.contains("on"))
      r       <- roll
    } yield MusicPlayer.start(playing, mode, volume, muted, r)

  def writePlaying(playing: Boolean): IO[Unit] = Browser.write(PlayingKey, if (playing) "on" else "off")

  def writeMode(mode: PlayMode): IO[Unit] = Browser.write(ModeKey, mode.code)

  def writeSound(volume: Int, muted: Boolean): IO[Unit] =
    Browser.write(VolumeKey, volume.toString) *> Browser.write(MutedKey, if (muted) "on" else "off")

  // --- playback ----------------------------------------------------------------------

  /** Plays a track. A new track starts from the beginning, and the same track continues. `None` pauses the music. */
  def play(track: Option[Track]): IO[Unit] =
    IO {
      listenToVisibility()
      wanted = track
      sync()
    }

  /** Sets the volume in percent and the mute. iOS ignores the volume, but not the mute.
    *
    * A browser can play muted music before the first click of the visitor, and it can pause that
    * music when the sound comes on. So the music that must play then plays again.
    */
  def setSound(volume: Int, muted: Boolean): IO[Unit] =
    IO {
      element.volume = volume.toDouble / 100.0
      element.muted = muted
      if (!muted) sync() else ()
    }

  /** The time in seconds in the current track. */
  val position: IO[Double] = IO(element.currentTime)

  /** Moves to a time in seconds in the current track. */
  def seek(seconds: Double): IO[Unit] =
    IO {
      if (loaded.isDefined && !seconds.isNaN) element.currentTime = math.max(0.0, seconds)
      else ()
    }

  private def sync(): Unit =
    wanted match {
      case None =>
        if (!element.paused) element.pause() else ()
      case Some(track) =>
        if (!loaded.contains(track)) {
          loaded = track.some
          element.src = track.path
        } else ()
        if (dom.document.hidden) element.pause()
        else if (element.paused) {
          // Old browsers return no promise from `play()`.
          element.play().foreach { promise =>
            val _ = promise.`then`[Unit](onPlayed, js.defined(onPlayFailed))
          }
        } else ()
    }

  private val onPlayed: js.Function1[Unit, Unit | js.Thenable[Unit]] = _ => stopWaitingForGesture()

  private val onPlayFailed: js.Function1[Any, Unit | js.Thenable[Unit]] = {
    // The browser blocks audio until the visitor clicks or presses a key.
    case e: dom.DOMException if e.name === "NotAllowedError" =>
      waitForGesture()
      val _ = element.dispatchEvent(new dom.Event(Blocked))
    // A newer `pause()` or a new file cancels a pending `play()`. Nothing must happen then.
    case _ => ()
  }

  /** The events that a browser takes as an action of the visitor. For a finger, `pointerdown` is not
    * one of them. The service listens until the music plays, because browsers differ.
    */
  private val Gestures: List[String] = List("pointerup", "touchend", "click", "keydown")

  private val onGesture: js.Function1[dom.Event, Unit] = _ => sync()

  private def waitForGesture(): Unit =
    if (!waitingForGesture) {
      waitingForGesture = true
      Gestures.foreach(name => dom.window.addEventListener(name, onGesture, useCapture = true))
    } else ()

  private def stopWaitingForGesture(): Unit =
    if (waitingForGesture) {
      waitingForGesture = false
      Gestures.foreach(name => dom.window.removeEventListener(name, onGesture, useCapture = true))
    } else ()

  private val onVisibilityChange: js.Function1[dom.Event, Unit] = _ => sync()

  private def listenToVisibility(): Unit =
    if (!visibilityListening) {
      visibilityListening = true
      dom.document.addEventListener("visibilitychange", onVisibilityChange)
    } else ()
}
