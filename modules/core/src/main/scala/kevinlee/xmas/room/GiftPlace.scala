package kevinlee.xmas.room

import kevinlee.xmas.model.Vec3

/** Where the gifts stand under the tree. The big gift box with the name is on the side of the first
  * view, and small gifts are on the 4 other sides.
  */
object GiftPlace {

  /** The size of the big gift box with no lid: its width, its height and its depth. */
  val Width: Double  = 0.7
  val Height: Double = 0.4
  val Depth: Double  = 0.6

  /** The bearing of the big gift box, and the distance from the trunk to its middle. */
  val Bearing: Double  = TreeShape.FirstBearing
  val Distance: Double = 1.47

  /** The middle of the bottom of the big gift box. */
  val Box: Vec3 = TreeShape.around(Bearing, Distance, 0.012)

  /** The distance from the trunk to the middle of a stack of small gifts. */
  val StackDistance: Double = 1.27

  /** The bearing of a side of the tree. Side 0 is the side of the big gift box. */
  def bearingOf(side: Int): Double = TreeShape.FirstBearing + side.toDouble * TreeShape.Step

  /** The place of the stack of small gifts on a side. */
  def stack(side: Int): Vec3 = TreeShape.around(bearingOf(side), StackDistance, 0.01)
}
