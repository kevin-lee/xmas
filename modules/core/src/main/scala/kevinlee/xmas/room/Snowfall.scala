package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.Vec3

/** One snow flake at the start.
  *
  *  - `place` has its x and z in the garden. Its y is how far the flake has fallen at the start,
  *    from 0 to the height of the space.
  *  - `phase` is the start of its drift to the sides, in radians.
  *  - `speed` and `size` are factors of the speed and the size of the snowfall.
  *  - `bright` is its brightness from 0 to 1.
  */
final case class Snowflake(place: Vec3, phase: Double, speed: Double, size: Double, bright: Double) derives Eq, Show

/** A space in which snow falls. It starts at the x `west` and is `width` wide. Its top is at the
  * height `top` and it is `height` high. It starts at the z `near` and goes `depth` to the north.
  */
final case class SnowSpace(west: Double, width: Double, top: Double, height: Double, near: Double, depth: Double)
    derives Eq,
      Show

/** The snow that falls outside the Christmas Living Room (issue 122): in the garden and the street
  * outside the north window ([[Space]]), and behind the front door and the kitchen window of the
  * hall ([[HallSpace]]).
  *
  * The graphics card moves the flakes, so there can be many of them. The script gives each flake
  * its start one time ([[flakesIn]]).
  */
object Snowfall {

  val Space: SnowSpace = SnowSpace(-12.0, 24.0, 7.4, 7.8, -ChristmasRoom.HalfDepth - 0.45, 12.0)

  /** The space behind the south wall of the hall, in front of the painted street. It is as wide
    * as the kitchen window and the front door together, and it goes from below the floor to above
    * the top of the door.
    */
  val HallSpace: SnowSpace = SnowSpace(-4.6, 6.2, 3.4, 3.8, ChristmasRoom.HallEnd + 2.45, 2.15)

  /** The seeds of the random numbers of the flakes of the app: north of the room, and at the hall. */
  val Seed: Int     = 555
  val HallSeed: Int = 556

  /** The old snowfall had 620 flakes in a space of 16 m by 6.2 m by 7 m. */
  private val OldFlakes: Double = 620.0
  private val OldSpace: Double  = 16.0 * 6.2 * 7.0

  /** The number of flakes in a space that gives the same number in each cubic metre as the old snowfall. */
  def perUnit(space: SnowSpace): Int =
    math.round(OldFlakes * (space.width * space.height * space.depth) / OldSpace).toInt

  /** That number for [[Space]]. */
  val PerUnit: Int = perUnit(Space)

  /** The amount of snow of the approved mock-up: 10 times the flakes of the old snowfall in each cubic metre. */
  val Amount: Double = 10.0

  /** The size of a flake in metres, the speed of its fall and the speed of the wind to the east,
    * both in metres in 1 second. The old flakes had the size 0.055 and the speed 0.55.
    */
  val Size: Double  = 0.055 * 1.25
  val Speed: Double = 0.55 * 1.15
  val Wind: Double  = 0.5

  /** How much the snow in the air makes the houses and the far trees paler, from 0 to 1. */
  val Haze: Double = 0.45

  /** The lights of the 3 street lamps. A flake near one of them is warm and bright. */
  val Lamps: List[Vec3] = Garden.LampXs.map(x => Vec3(x, Garden.Ground + Garden.LampHeight, Garden.LampZ))

  /** The number of flakes in a space for a device. */
  def countIn(space: SnowSpace, quality: ChristmasQuality): Int =
    math.round(perUnit(space).toDouble * Amount * quality.flakes).toInt

  /** The number of flakes north of the room for a device. */
  def count(quality: ChristmasQuality): Int = countIn(Space, quality)

  /** `count` flakes north of the room for a seed. */
  def flakes(seed: Int, count: Int): Vector[Snowflake] = flakesIn(Space, seed, count)

  /** `count` flakes in a space for a seed. The same seed gives the same flakes. About 7 of 100 flakes are large. */
  def flakesIn(space: SnowSpace, seed: Int, count: Int): Vector[Snowflake] =
    Vector.unfold((Mulberry32(seed), 0)) {
      case (rng, made) =>
        Option.when(made < count) {
          val (after, numbers) = rng.take(8)
          val flake            = numbers match {
            case x :: y :: z :: large :: phase :: speed :: size :: bright :: _ =>
              Snowflake(
                Vec3(space.west + x * space.width, y * space.height, space.near - z * space.depth),
                phase * 6.283,
                0.6 + speed * 0.8,
                if (large > 0.93) 1.5 + size * 0.7 else 0.55 + size * 0.75,
                0.55 + bright * 0.45,
              )
            case _ => Snowflake(Vec3(space.west, 0.0, space.near), 0.0, 1.0, 1.0, 1.0)
          }
          (flake, (after, made + 1))
        }
    }
}
