package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.Vec3

/** Where a log is, and how it lies. `position` is its middle. `turn` turns the log about the
  * vertical axis, in radians: at 0 the log lies from west to east.
  */
final case class LogPose(position: Vec3, turn: Double) derives Eq, Show

/** The places of the logs in the basket next to the hearth, and of the light of the fire. */
object LogPlace {

  /** The middle of the bottom of the basket. */
  val Basket: Vec3 = Vec3(ChristmasRoom.HalfWidth - 0.75, 0.0, 1.75)

  /** The logs in the basket, from the lowest one, as in the design. */
  val inBasket: List[LogPose] = List(
    (Vec3(0.0, 0.3, 0.0), 0.3),
    (Vec3(0.1, 0.36, 0.11), -0.2),
    (Vec3(-0.11, 0.36, -0.06), 0.6),
    (Vec3(0.02, 0.43, -0.1), -0.5),
    (Vec3(-0.05, 0.44, 0.1), 0.2),
  ).map { case (offset, turn) => LogPose(Basket + offset, turn) }

  /** The light of the fire is a point in front of the firebox, so that it lights the room. */
  val FireLight: Vec3 = Vec3(ChristmasRoom.HalfWidth - 0.95, 0.5, 0.0)
}
