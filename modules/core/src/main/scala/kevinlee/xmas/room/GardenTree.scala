package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.data.State
import cats.derived.*
import cats.syntax.all.*
import kevinlee.xmas.model.Vec3

/** One straight piece of a limb of a bare tree: where it starts, its direction (of length 1), its
  * length and the radius of its thick end.
  */
final case class TreeLimb(from: Vec3, direction: Vec3, length: Double, radius: Double) derives Eq, Show

object TreeLimb {
  extension (limb: TreeLimb) {
    def to: Vec3 = limb.from + (limb.direction * limb.length)

    def middle: Vec3 = limb.from + (limb.direction * (limb.length / 2.0))
  }
}

/** Snow on a limb: a long heap with a round top.
  *
  *  - `centre` is its middle.
  *  - `along` is the direction of the limb, and `up` is the direction from the limb to the snow.
  *    Both have the length 1, and `up` is across `along`.
  *  - `length` is its size along the limb, `depth` its size along `up`, and `width` its size across both.
  */
final case class LimbSnow(centre: Vec3, along: Vec3, up: Vec3, length: Double, depth: Double, width: Double)
    derives Eq,
      Show

/** One bare tree: the pieces of its limbs, the trunk first. */
final case class GardenTree(limbs: Vector[TreeLimb]) derives Eq, Show

/** The bare trees in the garden outside the north window of the Christmas Living Room (issue 122).
  *
  * A limb is 2 or 3 straight pieces with a bend between them, and it forks at its end into 2 or 3
  * thinner limbs. A tree forks 5 times. From the camera of the room, the top of the window hides
  * all of a near tree above about 3 m, so these trees fork low and grow wide, as an old apple tree does.
  */
object GardenTree {

  /** The place of a tree: its x and z, and the size of the tree that stood there before. */
  final case class Site(x: Double, z: Double, size: Double) derives Eq, Show

  /** The seed of the random numbers of the bare trees of the app. */
  val Seed: Int = 247

  val Sites: List[Site] = List(Site(-5.2, -5.2, 3.6), Site(1.2, -5.8, 3.2), Site(6.6, -8.2, 4.2))

  /** The number of times that a tree forks. */
  val Forks: Int = 5

  /** Each piece of a limb is this much thinner than the piece before it. */
  private val Taper: Double = 0.8

  /** The direction of the wind that pressed snow on the trunks: the snow is on the west side and a
    * little to the room, so that the visitor sees it.
    */
  private val Windward: Vec3 = Vec3(-0.75, 0.0, 0.66)

  private def lerp(from: Double, to: Double, t: Double): Double = from + (to - from) * t

  private def dot(a: Vec3, b: Vec3): Double = a.x * b.x + a.y * b.y + a.z * b.z

  private def cross(a: Vec3, b: Vec3): Vec3 =
    Vec3(a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x)

  private type Rng[A] = State[Mulberry32, A]

  private val next: Rng[Double] = State(_.next)

  /** The pieces of one limb, and the place, the direction and the radius at its end. */
  private def pieces(
    from: Vec3,
    direction: Vec3,
    length: Double,
    radius: Double,
    count: Int,
  ): Rng[(List[TreeLimb], Vec3, Vec3, Double)] =
    (0 until count)
      .toList
      .foldLeftM((List.empty[TreeLimb], from, direction, radius)) {
        case ((made, at, heading, thick), index) =>
          for {
            x <- next
            y <- next
            z <- next
            // The first piece keeps the direction of the limb. Each later piece bends, and a little up.
            bent  = if (index === 0) heading
                    else
                      Vec3(
                        heading.x + (x - 0.5) * 0.42,
                        heading.y + (y - 0.5) * 0.3 + 0.06,
                        heading.z + (z - 0.5) * 0.42,
                      ).normalized
            piece = TreeLimb(at, bent, length / count.toDouble, thick)
          } yield (piece :: made, piece.to, bent, thick * Taper)
      }
      .map { case (made, end, heading, thick) => (made.reverse, end, heading, thick) }

  /** A limb and all the limbs that grow from it. `forks` is the number of forks above it. */
  private def limb(from: Vec3, direction: Vec3, length: Double, radius: Double, forks: Int): Rng[List[TreeLimb]] =
    pieces(from, direction, length, radius, if (forks >= 4) 3 else 2).flatMap {
      case (own, end, heading, thick) =>
        if (forks === 0) own.pure[Rng]
        else
          for {
            third <- next
            turn  <- next
            count = 2 + (if (third < (if (forks >= 3) 0.45 else 0.2)) 1 else 0)
            // 2 directions across the limb, to turn the new limbs away from it
            side = (if (math.abs(heading.y) > 0.9) Vec3(1.0, 0.0, 0.0) else Vec3(heading.z, 0.0, -heading.x)).normalized
            across = cross(heading, side)
            grown <- (0 until count).toList.flatTraverse { index =>
                       // The first new limb goes on in the direction of the limb. The others grow to the sides.
                       val leader = index === 0
                       for {
                         swing <- next
                         open  <- next
                         long  <- next
                         angle   = turn * 6.283 + index.toDouble * 6.283 / count.toDouble + (swing - 0.5) * 0.6
                         spread  = if (leader) 0.2 + open * 0.3 else 0.6 + open * 0.5
                         out     = math.sin(spread)
                         towards = ((heading * math.cos(spread)) + (side * (math.cos(angle) * out)) +
                                     (across * (math.sin(angle) * out)) + Vec3(0.0, 0.04, 0.0)).normalized
                         made <- limb(
                                   end,
                                   towards,
                                   length * (if (leader) 0.76 + long * 0.12 else 0.62 + long * 0.24),
                                   thick * (if (leader) 1.0 else 0.8) * (if (count === 3) 0.9 else 1.0),
                                   forks - 1,
                                 )
                       } yield made
                     }
          } yield own ++ grown
    }

  private def tree(site: Site): Rng[GardenTree] =
    for {
      x     <- next
      z     <- next
      limbs <- limb(
                 Vec3(site.x, Garden.Ground - 0.05, site.z),
                 Vec3((x - 0.5) * 0.2, 1.0, (z - 0.5) * 0.2).normalized,
                 site.size * 0.27,
                 0.07 + site.size * 0.012,
                 Forks,
               )
    } yield GardenTree(limbs.toVector)

  /** The bare trees for a seed. The same seed gives the same trees. */
  def layout(seed: Int): Vector[GardenTree] = Sites.traverse(tree).runA(Mulberry32(seed)).value.toVector

  /** The snow that lies along the top of a piece of a limb, for a load from 0 to 1. A steep piece
    * has no snow, and with a light load a thin twig has none.
    */
  def lying(limb: TreeLimb, load: Double): Option[LimbSnow] = {
    val steep = lerp(0.62, 0.9, load)
    val thin  = lerp(0.016, 0.0045, load)
    Option.when(math.abs(limb.direction.y) < steep && limb.radius > thin) {
      val up    = (Vec3(0.0, 1.0, 0.0) - (limb.direction * limb.direction.y)).normalized
      val depth = (0.008 + limb.radius * 0.9) * lerp(0.5, 1.5, load)
      LimbSnow(
        limb.middle + (up * (limb.radius * 0.7 + depth * 0.3)),
        limb.direction,
        up,
        limb.length * 1.02,
        depth,
        limb.radius * 1.9 + 0.004,
      )
    }
  }

  /** The snow that the wind pressed on one side of a thick piece that grows up, such as a trunk.
    * A light load has none.
    */
  def pressed(limb: TreeLimb, load: Double): Option[LimbSnow] =
    Option.when(load > 0.4 && limb.direction.y > 0.8 && limb.radius > 0.05) {
      val out = (Windward - (limb.direction * dot(limb.direction, Windward))).normalized
      LimbSnow(
        limb.middle + (out * (limb.radius * 0.82)),
        limb.direction,
        out,
        limb.length * 0.9,
        limb.radius * 0.22 * load,
        limb.radius * 0.75,
      )
    }
}
