package kevinlee.xmas.room

import kevinlee.xmas.model.Vec3

/** The firebox of the fireplace of the Christmas Living Room and the flue over it, as pure numbers
  * and functions (issue 126).
  *
  * The firebox has no ceiling. Its back wall and its side walls go up behind the lintel, into the
  * chimney, and the soot makes them black on the way up. The camera at the fireplace sits low, so
  * it looks under the lintel and sees the walls go up into the dark.
  */
object Firebox {

  /** The face of the chimney breast: the front of the opening. */
  val Face: Double = ChristmasRoom.HalfWidth - 0.5

  /** The face of the back wall of the firebox. */
  val Back: Double = ChristmasRoom.HalfWidth - 0.045

  /** The floor of the firebox, and the under side of the lintel: the top of the opening. */
  val Floor: Double  = 0.13
  val Lintel: Double = 0.95

  /** How thick the lintel is, from the face of the chimney breast to the flue. */
  val LintelDepth: Double = 0.1

  /** The top of the walls of the flue. The camera does not see this high. */
  val Top: Double = 1.63

  /** The soot starts at this height, and from this height the bricks are black. */
  val SootFrom: Double  = 0.45
  val SootBlack: Double = 1.0

  /** How black the soot makes the bricks at a height: 0 is clean bricks and 1 is black. */
  def soot(height: Double): Double = {
    val t = math.max(0.0, math.min(1.0, (height - SootFrom) / (SootBlack - SootFrom)))
    t * t * (3.0 - 2.0 * t)
  }

  /** The highest point of the back wall that an eye in front of the fireplace sees: the line from
    * the eye under the back edge of the lintel, to the back wall. An eye that is higher than the
    * lintel sees no part of the wall over the opening.
    */
  def seenUpTo(eye: Vec3): Double = {
    val edge = Face + LintelDepth
    Lintel + (Lintel - eye.y) * (Back - edge) / (edge - eye.x)
  }
}
