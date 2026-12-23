package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.Vec3

/** The kinds of the ornaments on the tree. `size` is the size of an ornament at the lowest row, in metres. */
enum OrnamentKind(val size: Double) derives Eq, Show {
  case Bauble extends OrnamentKind(0.078)
  case Drop extends OrnamentKind(0.062)
  case CandyCane extends OrnamentKind(0.082)
  case Gingerbread extends OrnamentKind(0.072)
  case Bell extends OrnamentKind(0.058)
  case Star extends OrnamentKind(0.07)
  case Snowflake extends OrnamentKind(0.082)
  case Icicle extends OrnamentKind(0.075)
  case Bow extends OrnamentKind(0.075)
}

/** One ornament: `hook` is the point where it hangs, `bearing` is the direction of its front, and
  * `phase` and `speed` are for its small swing. `index` chooses its colour.
  */
final case class HungOrnament(
  kind: OrnamentKind,
  index: Int,
  size: Double,
  hook: Vec3,
  bearing: Double,
  phase: Double,
  speed: Double,
) derives Eq,
      Show

object HungOrnament {
  extension (ornament: HungOrnament) {

    /** The middle of the ornament, and the distance that a plain ball keeps from it. */
    def middle: Vec3      = ornament.hook.copy(y = ornament.hook.y - ornament.size * 1.2)
    def clearance: Double = ornament.size * 1.9
  }
}

/** Where the ornaments hang: 7 rows round the tree, from the lowest to the highest. */
object OrnamentPlan {

  /** The rows: the height on the tree, from 0 to 1, and the number of the ornaments. */
  val Rows: List[(Double, Int)] =
    List((0.1, 13), (0.23, 12), (0.36, 10), (0.49, 8), (0.62, 6), (0.75, 5), (0.87, 3))

  /** The order round a row. The same kind is never next to itself. */
  private val Order: Vector[OrnamentKind] = Vector(
    OrnamentKind.Bauble,
    OrnamentKind.CandyCane,
    OrnamentKind.Drop,
    OrnamentKind.Gingerbread,
    OrnamentKind.Bauble,
    OrnamentKind.Snowflake,
    OrnamentKind.Bell,
    OrnamentKind.Bauble,
    OrnamentKind.Star,
    OrnamentKind.Icicle,
    OrnamentKind.Bauble,
    OrnamentKind.Bow,
    OrnamentKind.Drop,
  )

  /** The numbers from the generator for one ornament. */
  private val Rolls: Int = 5

  private val Seed: Int = 1224

  private def hang(
    rowIndex: Int,
    height: Double,
    count: Int,
    place: Int,
    index: Int,
    rolls: List[Double]
  ): HungOrnament = {
    def roll(which: Int): Double = rolls.lift(which).getOrElse(0.5)
    val kind                     = Order((index + rowIndex * 3) % Order.length)
    val u                        = height + (roll(0) - 0.5) * 0.05
    // The ornaments get smaller to the top, as on a real tree.
    val size                     = kind.size * (1.12 - height * 0.42) * (0.94 + roll(1) * 0.14)
    val shift                    = (rowIndex % 2).toDouble * 0.5
    val bearing                  = (place.toDouble + shift + (roll(2) - 0.5) * 0.24) / count.toDouble * math.Pi * 2.0
    HungOrnament(
      kind = kind,
      index = index,
      size = size,
      hook = TreeShape.onTree(bearing, u, 1.05, -size * 0.9),
      bearing = bearing,
      phase = roll(3) * math.Pi * 2.0,
      speed = 0.7 + roll(4) * 0.5,
    )
  }

  val all: List[HungOrnament] = {
    val places     = Rows.zipWithIndex.flatMap {
      case ((height, count), row) => (0 until count).toList.map(place => (row, height, count, place))
    }
    val (_, rolls) = Mulberry32(Seed).take(places.length * Rolls)
    places.zip(rolls.grouped(Rolls)).zipWithIndex.map {
      case (((row, height, count, place), own), index) => hang(row, height, count, place, index, own)
    }
  }
}
