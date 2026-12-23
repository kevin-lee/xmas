package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.data.State
import cats.derived.*
import cats.syntax.all.*
import kevinlee.xmas.model.Vec3

/** One bough of a spruce in the garden.
  *
  *  - `root` is where it leaves the trunk.
  *  - `yaw` turns it about the vertical axis. At 0 it points to +x, and a positive yaw turns it to -z.
  *  - `pitch` lifts its tip, and `roll` turns it about its own length. All 3 are in radians.
  *  - `length` and `width` are in metres.
  *  - `snow` is the size of the heap of snow on it, as a factor of the size of the bough. A bough
  *    with no snow has none.
  */
final case class SpruceBough(
  root: Vec3,
  yaw: Double,
  pitch: Double,
  roll: Double,
  length: Double,
  width: Double,
  snow: Option[Double],
) derives Eq,
      Show

object SpruceBough {
  extension (bough: SpruceBough) {

    /** The end of the bough when it is straight. A real bough hangs a little lower (see `GardenSpruce.sag`). */
    def tip: Vec3 =
      bough.root + (Vec3(
        math.cos(bough.yaw) * math.cos(bough.pitch),
        math.sin(bough.pitch),
        -math.sin(bough.yaw) * math.cos(bough.pitch)
      ) * bough.length)
  }
}

/** One spruce: the place of its trunk on the ground, its height, the reach of its lowest boughs,
  * and its boughs from the lowest whorl up.
  */
final case class GardenSpruce(foot: Vec3, height: Double, radius: Double, boughs: Vector[SpruceBough]) derives Eq, Show

/** The spruces in the garden outside the north window of the Christmas Living Room (issue 122).
  *
  * A spruce has whorls of boughs from near the ground to its top. A low bough is long and hangs
  * down, and a bough at the top is short and points up. Snow lies on the boughs, and more snow
  * makes the low boughs hang lower.
  *
  * From the camera of the room, the top of the window hides all of a near tree above about 3 m. So
  * 2 of the spruces are young, and they show their tops.
  */
object GardenSpruce {

  /** The place of a spruce: its x and z, the size of the conifer that stood there before, and how
    * tall the spruce is for that size.
    */
  final case class Site(x: Double, z: Double, size: Double, tall: Double) derives Eq, Show

  /** The seed of the random numbers of the spruces of the app. */
  val Seed: Int = 131

  val Sites: List[Site] = List(
    Site(-3.4, -6.2, 3.4, 1.3),
    Site(3.1, -7.4, 4.2, 1.35),
    Site(-0.4, -9.6, 4.6, 1.4),
    Site(5.6, -5.6, 2.8, 0.82),
    Site(-6.4, -8.4, 4.0, 1.3),
    Site(-9.2, -6.4, 3.6, 0.88),
    Site(9.0, -8.6, 4.4, 1.35),
  )

  /** The 2 sides of a bough hang lower than its middle: this is the drop for each unit of width. */
  val Tent: Double = 0.34

  private def clamp(value: Double, low: Double, high: Double): Double = math.max(low, math.min(high, value))

  private def lerp(from: Double, to: Double, t: Double): Double = from + (to - from) * t

  /** The outline of a bough from above, from its root (`t` = 0) to its tip (`t` = 1): the part of
    * its width that it has there, from 0 to 1.
    */
  def outline(t: Double): Double =
    math.pow(math.max(0.0, math.sin(math.Pi * math.pow(clamp(t, 0.0, 1.0), 0.72))), 0.75)

  /** How far a bough hangs down at `t` along its length, for a bough of length 1. The value is
    * negative. The tip turns up a little, so the bough hangs less steeply near its tip.
    */
  def sag(t: Double): Double = -0.2 * t * t + 0.08 * t * t * t

  /** How much of a bough the snow covers for a load, from 0 to 1. */
  private def covered(load: Double): Double = lerp(0.25, 1.0, clamp(load, 0.0, 1.0))

  /** The part of the width of a bough that the snow covers. */
  def snowCover(load: Double): Double = lerp(0.5, 0.97, covered(load))

  /** Where the snow starts on a bough, as a part of its length from the root. */
  def snowStart(load: Double): Double = lerp(0.3, 0.08, covered(load))

  /** The depth of the snow on a bough of length 1. */
  def snowDepth(load: Double): Double = lerp(0.04, 0.2, clamp(load, 0.0, 1.0))

  private type Rng[A] = State[Mulberry32, A]

  /** The next random number, from 0 (included) to 1 (not included). */
  private val next: Rng[Double] = State(_.next)

  /** One bough of a whorl. `f` is the height of the whorl on the tree from 0 to 1, and `reach` is
    * the length of a bough of that whorl.
    */
  private def bough(site: Site, height: Double, load: Double)(
    f: Double,
    y: Double,
    reach: Double,
    bearing: Double,
  ): Rng[SpruceBough] =
    for {
      long <- next
      lift <- next
      turn <- next
      wide <- next
      tilt <- next
      roll <- next
      pick <- next
      heap <- next
      length = reach * (0.76 + long * 0.42)
    } yield SpruceBough(
      Vec3(site.x, y + (lift - 0.5) * height * 0.025, site.z),
      bearing + (turn - 0.5) * 0.5,
      -0.42 + 1.4 * math.pow(f, 1.6) + (tilt - 0.5) * 0.22 - load * 0.2 * (1.0 - f),
      (roll - 0.5) * 0.3,
      length,
      length * (0.42 + wide * 0.2) + 0.05,
      // A light load leaves some boughs bare.
      Option.when(pick < lerp(0.55, 1.4, load))(0.9 + heap * 0.16),
    )

  private def spruce(site: Site, load: Double): Rng[GardenSpruce] =
    for {
      tall <- next
      wide <- next
      spin <- next
      height = site.size * site.tall * (0.95 + tall * 0.1)
      radius = height * (0.2 + wide * 0.05) + 0.12
      whorls = math.round(height * 3.1).toInt + 2
      boughs <- (0 until whorls).toList.flatTraverse { whorl =>
                  val f = whorl.toDouble / (whorls - 1).toDouble
                  for {
                    far   <- next
                    extra <- next
                    reach = (radius * math.pow(1.0 - f, 0.85) + 0.07) * (0.86 + far * 0.28)
                    count = math.max(4, math.round(12.0 - 7.0 * f + (extra - 0.5)).toInt)
                    made <- (0 until count).toList.traverse { index =>
                              bough(site, height, load)(
                                f,
                                Garden.Ground + height * (0.13 + 0.84 * f),
                                reach,
                                spin * 6.283 + (whorl + 1).toDouble * 2.4 + index.toDouble * 6.283 / count.toDouble,
                              )
                            }
                  } yield made
                }
    } yield GardenSpruce(Vec3(site.x, Garden.Ground, site.z), height, radius, boughs.toVector)

  /** The spruces for a seed and a load of snow from 0 to 1. The same seed gives the same spruces,
    * and the load changes only the snow and how far the boughs hang down.
    */
  def layout(seed: Int, load: Double): Vector[GardenSpruce] =
    Sites.traverse(spruce(_, clamp(load, 0.0, 1.0))).runA(Mulberry32(seed)).value.toVector
}
