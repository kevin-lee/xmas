package kevinlee.xmas.music

import cats.{Eq, Show}
import cats.derived.*

/** What the visitor can do with the volume of the music on their device. */
enum VolumeControl derives Eq, Show {

  /** The player has a volume bar and a mute button. */
  case BarAndMute

  /** The player has only a mute button. iOS ignores the volume that a page sets, so a volume bar
    * would move there and change nothing. The visitor uses the buttons of the device.
    */
  case MuteOnly
}

object VolumeControl {

  val Default: VolumeControl = VolumeControl.BarAndMute

  /** The control for a browser. All browsers on an iPhone or iPad have the same limit.
    *
    * The page cannot ask the audio element: on some versions of iOS, the volume reads back as the
    * page set it, and the sound does not change. An iPad says that it is a Mac, but no Mac has a
    * touch screen.
    */
  def of(userAgent: String, touchPoints: Int): VolumeControl = {
    val phone = List("iPhone", "iPad", "iPod").exists(userAgent.contains)
    val pad   = userAgent.contains("Macintosh") && touchPoints > 1
    if (phone || pad) VolumeControl.MuteOnly else VolumeControl.BarAndMute
  }
}
