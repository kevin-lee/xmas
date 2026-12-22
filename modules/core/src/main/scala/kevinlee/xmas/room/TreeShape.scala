package kevinlee.xmas.room

import kevinlee.xmas.model.Vec3

/** The shape of the Christmas tree, as pure functions.
  *
  * A bearing is an angle round the tree in radians: the point at bearing `b` and distance `r` from
  * the trunk is (sin b * r, cos b * r) on the floor. `u` is a height on the tree from 0 (the lowest
  * branches) to 1 (the top).
  */
object TreeShape {

  /** The height of the lowest branches and of the top of the tree. */
  val Base: Double = 0.3
  val Top: Double  = 2.42

  /** The bearing of the first view of the room. The big gift box stands there. */
  val FirstBearing: Double = -0.52

  /** The tree has gifts on 5 sides. This is the angle between 2 sides. */
  val Step: Double = math.Pi * 2.0 / 5.0

  /** The radius of the tree at a height `u` from 0 to 1. */
  def radiusAt(u: Double): Double = 0.04 + 1.07 * math.pow(math.max(0.0, 1.0 - u), 0.92)

  /** The height above the floor of a height `u` on the tree. */
  def heightAt(u: Double): Double = Base + u * (Top - Base)

  /** The point at a bearing and a distance from the trunk, at a height above the floor. */
  def around(bearing: Double, distance: Double, height: Double): Vec3 =
    Vec3(math.sin(bearing) * distance, height, math.cos(bearing) * distance)

  /** A point on the surface of the tree. `scale` moves it in or out, and `drop` moves it down. */
  def onTree(bearing: Double, u: Double, scale: Double, drop: Double): Vec3 =
    around(bearing, radiusAt(u) * scale, heightAt(u) - drop)

  /** The part of the radius of the tree that is so full of branches that nothing shows through it. */
  val Solid: Double = 0.8

  /** The number of points on a line that [[hides]] looks at. */
  private val Samples: Int = 32

  /** True when a point is inside the full part of the tree. */
  def inside(point: Vec3): Boolean = {
    val u = (point.y - Base) / (Top - Base)
    u >= 0.0 && u <= 1.0 && math.hypot(point.x, point.z) < radiusAt(u) * Solid
  }

  /** True when the tree is between 2 points, so that a visitor at `from` cannot see `to`. */
  def hides(from: Vec3, to: Vec3): Boolean =
    (1 until Samples).exists(index => inside(from.lerp(to, index.toDouble / Samples.toDouble)))

  /** An angle as the same direction from -Pi to Pi. */
  def wrapped(angle: Double): Double = {
    val turn = angle % (math.Pi * 2.0)
    if (turn > math.Pi) turn - math.Pi * 2.0 else if (turn < -math.Pi) turn + math.Pi * 2.0 else turn
  }
}
