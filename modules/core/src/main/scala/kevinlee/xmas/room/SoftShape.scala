package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.Vec3

/** A soft block, such as a cushion: a ball that is pressed into the shape of a box.
  *
  *  - `width` (x), `height` (y) and `depth` (z) are the size of its box in metres.
  *  - `edge` makes the top and bottom edges round: 1 is a ball, and 0.2 is almost a box.
  *  - `corner` does the same for the 4 corners that an eye above the block sees.
  *  - `sag` presses the middle of the top down by this number of metres, as after someone sat on it.
  *  - `wrinkle` is the height of small folds on the top in metres.
  *  - `pinch` makes the block thin in `depth` at the edges of its front, from 0 to 1, as a pillow.
  */
final case class SoftShape(
  width: Double,
  height: Double,
  depth: Double,
  edge: Double,
  corner: Double,
  sag: Double,
  wrinkle: Double,
  pinch: Double,
) derives Eq,
      Show

object SoftShape {

  /** A soft block with no sag, no wrinkles and no pinch. */
  def block(width: Double, height: Double, depth: Double, edge: Double, corner: Double): SoftShape =
    SoftShape(width, height, depth, edge, corner, sag = 0.0, wrinkle = 0.0, pinch = 0.0)

  /** A pillow: its front is `width` by `height`, and it is thin at its 4 edges. */
  def pillow(width: Double, height: Double, depth: Double): SoftShape =
    block(width, height, depth, edge = 0.8, corner = 0.4).copy(pinch = 0.9)

  /** The numbers of points round the block and from its top to its bottom. */
  private val Around: Int = 40
  private val Down: Int   = 24

  /** A power that keeps the sign of the number. */
  private def power(value: Double, exponent: Double): Double =
    math.signum(value) * math.pow(math.abs(value), exponent)

  private def point(shape: SoftShape, row: Int, column: Int): Vec3 = {
    val down   = math.Pi * row.toDouble / Down.toDouble
    val around = math.Pi * 2.0 * column.toDouble / Around.toDouble
    val ring   = math.pow(math.max(0.0, math.sin(down)), shape.edge)
    val x      = power(math.cos(around), shape.corner) * ring * shape.width / 2.0
    val flatY  = power(math.cos(down), shape.edge) * shape.height / 2.0
    val flatZ  = power(math.sin(around), shape.corner) * ring * shape.depth / 2.0
    val u      = x / (shape.width / 2.0)
    val s      = flatZ / (shape.depth / 2.0)
    val y      =
      if (flatY > 0.0)
        flatY - shape.sag * math.exp(-(u * u + s * s) * 2.2) +
          math.sin(x * 23.0 + flatZ * 7.0) * math.sin(flatZ * 19.0) * shape.wrinkle
      else flatY
    val thin   = 1.0 - shape.pinch * math.pow(math.max(math.abs(u), math.abs(y / (shape.height / 2.0))), 2.2)
    Vec3(x, y, flatZ * thin)
  }

  private def cross(a: Vec3, b: Vec3): Vec3 = Vec3(a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x)

  /** The surface of a soft block, with its middle at the origin. Its directions are smooth: each
    * point has the mean direction of the triangles that use it.
    */
  def mesh(shape: SoftShape): Mesh = {
    def index(row: Int, column: Int): Int = row * Around + column % Around

    val positions = (for {
      row    <- 0 to Down
      column <- 0 until Around
    } yield point(shape, row, column)).toVector

    val triangles = (for {
      row    <- 0 until Down
      column <- 0 until Around
      a = index(row, column)
      b = index(row + 1, column)
      c = index(row + 1, column + 1)
      d = index(row, column + 1)
      corner <- List(a, d, b, b, d, c)
    } yield corner).toVector

    val sums = triangles
      .grouped(3)
      .foldLeft(Vector.fill(positions.length)(Vec3.zero)) { (acc, triangle) =>
        triangle match {
          case Vector(a, b, c) =>
            val normal = cross(positions(b) - positions(a), positions(c) - positions(a))
            acc.updated(a, acc(a) + normal).updated(b, acc(b) + normal).updated(c, acc(c) + normal)
          case _ => acc
        }
      }
    Mesh(positions, sums.map(_.normalized), triangles)
  }
}
