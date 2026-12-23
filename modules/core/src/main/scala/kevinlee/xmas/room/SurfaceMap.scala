package kevinlee.xmas.room

import cats.syntax.all.*
import kevinlee.xmas.model.Vec3

/** The numbers of the pictures that give a flat surface small bumps and matt places (issue 119).
  * The three.js boundary makes the pictures, one point after the other, with these functions.
  */
object SurfaceMap {

  private def byte(part: Double): Int = math.max(0, math.min(255, (part * 255.0).toInt))

  /** The direction of a surface at one point of a picture of heights, for a normal map. A height is
    * from 0 to 1, and a dark line of a picture is a groove. `left`, `right`, `up` and `down` are the
    * heights of the 4 points round the point. The first row of the picture is the top row.
    * `strength` makes the bumps higher.
    *
    * The result is 3 bytes in one number: red (to the right), green (up) and blue (out of the
    * surface). `0x7f7fff` is a flat place.
    */
  def normal(left: Double, right: Double, up: Double, down: Double, strength: Double): Int = {
    val dx     = (left - right) * strength
    val dy     = (down - up) * strength
    val length = math.sqrt(dx * dx + dy * dy + 1.0)
    (byte(dx / length * 0.5 + 0.5) << 16) | (byte(dy / length * 0.5 + 0.5) << 8) | byte(1.0 / length * 0.5 + 0.5)
  }

  /** The luminance below which a point of the picture of the floor boards is a gap between 2 boards. */
  private val Gap: Double = 0.16

  /** How matt one point of the varnished floor boards is, from 0 (a mirror) to 255 (matt).
    * `scuff` is the value of the picture of the scuffs and the worn places at that point, from 0 to
    * 255. `luminance` is the brightness of the picture of the boards there, from 0 to 1. A gap
    * between 2 boards is matt, and dark grain is a little more matt than light grain.
    */
  def boardRoughness(scuff: Int, luminance: Double): Int = {
    val more = if (luminance < Gap) 150.0 else (0.42 - luminance) * 70.0
    math.max(0, math.min(255, (scuff.toDouble + more).toInt))
  }
}

/** The haze of the room: far things are softer. `Density` is how fast the haze grows with the
  * distance. The haze is warm in the house and cold outside the north window.
  */
object ChristmasHaze {
  val Density: Double = 0.03
  val Warm: Tint      = Tint(0.05, 0.03, 0.016)
  val Cold: Tint      = Tint(0.022, 0.03, 0.055)
}

/** The contact shadows (ambient occlusion): dark lines where things touch, and darker corners. */
object ContactShadow {

  /** How much of the occlusion the picture gets, from 0 to 1. */
  val Strength: Double = 0.88

  /** How far the pass looks for things that hide the light, in metres. */
  val Radius: Double = 0.42
}

/** The mirror picture of the glossy floor. */
object FloorMirror {

  /** The strength of the mirror picture. It is more than physics gives, because the camera looks down
    * at the floor and a real varnished floor would show almost no reflection at that angle.
    */
  val Strength: Double = 2.2

  /** The part of the reflections of the photo studio that the floor keeps with the mirror picture. */
  val StudioShare: Double = 0.2
}

/** The light of the moon in the air of the room, between the north window and the floor. */
object MoonShaft {

  /** The strength and the colour of the light in the air. */
  val Strength: Double = 0.3
  val Colour: Tint     = Tint(0.3, 0.38, 0.62)

  /** The way that the light of the moon goes: down, to the south and a little to the east. */
  val Direction: Vec3 = (ChristmasLook.Design.moonDirection * -1.0).normalized

  /** The z of the plane of the window. */
  val WindowZ: Double = -ChristmasRoom.HalfDepth - 0.1

  /** The point of the window that the light for a point of the room comes through: across the
    * window from 0 (west) to 1 (east), and up the window from 0 (the sill) to 1 (the top). There is
    * no such point when the point is outside, under the floor, or when the light would have to come
    * through a wall. The pass that draws the shafts does the same steps for each pixel.
    */
  def windowPoint(point: Vec3): Option[(Double, Double)] = {
    val steps = (point.z - WindowZ) / Direction.z
    if (steps <= 0.0 || point.y <= 0.0) none[(Double, Double)]
    else {
      val through = point - (Direction * steps)
      val across  = (through.x + ChristmasRoom.WindowHalfWidth) / (ChristmasRoom.WindowHalfWidth * 2.0)
      val up      = (through.y - ChristmasRoom.Sill) / (ChristmasRoom.WindowTop - ChristmasRoom.Sill)
      Option.when(across > 0.0 && across < 1.0 && up > 0.0 && up < 1.0)((across, up))
    }
  }
}
