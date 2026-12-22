package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.Motion

/** How far the camera is from its place in one frame, as if a hand holds it: `x` to the side and
  * `y` up in metres, and the turns `roll`, `pitch` and `yaw` in radians.
  */
final case class Sway(x: Double, y: Double, roll: Double, pitch: Double, yaw: Double) derives Eq, Show

object Sway {

  /** No sway: the camera is at its place. */
  val Still: Sway = Sway(0.0, 0.0, 0.0, 0.0, 0.0)
}

/** The small movement of the camera of the Christmas Living Room, as in a hand. */
object ChristmasSway {

  /** The largest movement to the side and up in metres, and the largest turns in radians. */
  val Side: Double = 0.014
  val Up: Double   = 0.011
  val Roll: Double = 0.0045
  val Turn: Double = 0.0028

  /** 3 slow waves with speeds that do not fit each other, so the movement does not repeat soon.
    * The result is from -1 to 1.
    */
  private def wave(seconds: Double, first: Double, second: Double, third: Double): Double =
    math.sin(seconds * first) * 0.5 + math.sin(seconds * second + 1.7) * 0.3 + math.sin(seconds * third + 4.1) * 0.2

  /** The sway at a time of the scene clock. With reduced motion the camera does not sway. */
  def at(seconds: Double, motion: Motion): Sway =
    motion match {
      case Motion.Reduced => Sway.Still
      case Motion.Full =>
        Sway(
          x = wave(seconds, 0.61, 1.13, 2.3) * Side,
          y = wave(seconds, 0.53, 0.97, 1.9) * Up,
          roll = wave(seconds, 0.43, 0.83, 1.6) * Roll,
          pitch = wave(seconds, 0.7, 1.21, 2.6) * Turn,
          yaw = wave(seconds, 0.37, 0.91, 2.1) * Turn,
        )
    }
}
