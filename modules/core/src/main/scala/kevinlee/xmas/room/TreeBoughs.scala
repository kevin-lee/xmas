package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.data.State
import cats.derived.*
import cats.syntax.all.*
import kevinlee.xmas.model.Vec3

/** Where a sprig is on its branch. */
enum BoughPart derives Eq, Show {

  /** At the tip of the branch. It points out of the tree. */
  case Tip

  /** At one of the 2 sides of the branch. */
  case Side

  /** Near the trunk. It is dark and fills the tree. */
  case Inner
}

/** One sprig of fir: a small bough with needles.
  *
  *  - `position` is its base in the room.
  *  - `yaw` turns it about the vertical axis. At 0 it points to +x.
  *  - `tilt` lifts its tip, and `roll` turns it about its own length. All 3 are in radians.
  *  - `length` and `width` are in metres.
  *  - `shade` is its brightness from 0 to 1, and `colour` is that brightness as a green that is a
  *    little different for each sprig.
  */
final case class BoughSprig(
  position: Vec3,
  yaw: Double,
  tilt: Double,
  roll: Double,
  length: Double,
  width: Double,
  shade: Double,
  colour: Tint,
  part: BoughPart,
) derives Eq,
      Show

/** The wood of one branch, from near the trunk to near its tip. `radius` is its thick end. */
final case class Limb(from: Vec3, to: Vec3, radius: Double) derives Eq, Show

/** The branches of the Christmas tree: the sprigs and the limbs of wood. */
final case class TreeBoughs(sprigs: Vector[BoughSprig], limbs: Vector[Limb]) derives Eq, Show

/** The layout of the branches of the Christmas tree (issue 119).
  *
  * The tree has branches in layers. Each branch has a limb of wood, a sprig at its tip, sprigs to its
  * 2 sides and dark sprigs near the trunk. So the layers have gaps and the tree has depth. The
  * outline is the outline of [[TreeShape]], so the ornaments, the beads and the lights fit.
  */
object TreeBoughs {

  /** The seed of the random numbers of the tree of the app. */
  val Seed: Int = 2027

  /** The number of layers of branches, and the number of sprigs of the shoot at the top. */
  val Layers: Int   = 17
  val TopShoot: Int = 7

  private type Rng[A] = State[Mulberry32, A]

  /** The next random number, from 0 (included) to 1 (not included). */
  private val next: Rng[Double] = State(_.next)

  /** The height `u` on the tree of a layer, from 0 (the lowest branches) to 1 (the top). */
  private def heightOf(layer: Int): Double = 0.015 + layer.toDouble / (Layers - 1).toDouble * 0.93

  /** The number of branches of a layer. Layer 0 is the lowest. */
  def branchesOf(layer: Int): Int = math.round(15.0 - 9.0 * heightOf(layer)).toInt

  private def sprig(
    position: Vec3,
    yaw: Double,
    tilt: Double,
    roll: Double,
    length: Double,
    width: Double,
    shade: Double,
    part: BoughPart,
  ): Rng[BoughSprig] =
    for {
      red  <- next
      blue <- next
    } yield BoughSprig(
      position,
      yaw,
      tilt,
      roll,
      length,
      width,
      shade,
      Tint(shade * (0.9 + red * 0.12), shade, shade * (0.8 + blue * 0.14)),
      part,
    )

  /** One branch of a layer: its limb and its sprigs. `index` is its number in the layer. */
  private def branch(layer: Int, index: Int): Rng[(Limb, List[BoughSprig])] = {
    val u     = heightOf(layer)
    val count = branchesOf(layer)
    // A low branch goes down to its tip, and a high branch goes up.
    val slope = -0.3 + u * 0.85
    for {
      turn  <- next
      reach <- next
      lift  <- next
      bearing = (index.toDouble + turn * 0.5) / count.toDouble * 6.283 + layer.toDouble * 2.4
      radius  = TreeShape.radiusAt(u) * (0.88 + reach * 0.11)
      top     = TreeShape.heightAt(u) + (lift - 0.5) * 0.04
      yaw     = bearing - math.Pi / 2.0
      length  = math.min(0.6, math.max(0.2, radius * 0.58))
      // The point of the branch at the part `f` of its length.
      at      = (f: Double) =>
                  Vec3(
                    math.sin(bearing) * radius * f,
                    top - math.sin(slope) * radius * (1.0 - f) * 0.9 + math.sin(f * 3.1) * 0.03,
                    math.cos(bearing) * radius * f,
                  )
      limb    = Limb(at(0.12), at(0.8), 0.006 + (1.0 - u) * 0.012)
      tipYaw   <- next
      tipTilt  <- next
      tipRoll  <- next
      tipShade <- next
      tip      <- sprig(
                    at(1.0 - length * math.cos(slope + 0.18) / radius * 0.96),
                    yaw + (tipYaw - 0.5) * 0.2,
                    slope + 0.18 + (tipTilt - 0.5) * 0.15,
                    (tipRoll - 0.5) * 0.5,
                    length,
                    length * 0.72,
                    0.56 + tipShade * 0.24,
                    BoughPart.Tip,
                  )
      pairs = if (radius > 0.45) 3 else if (radius > 0.22) 2 else 1
      sides <- (0 until pairs).toList.flatMap(pair => List((pair, -1.0), (pair, 1.0))).traverse {
                 case (pair, side) =>
                   for {
                     along <- next
                     long  <- next
                     turnY <- next
                     tilt  <- next
                     roll  <- next
                     shade <- next
                     f    = 0.3 + (pair.toDouble + along * 0.6) / pairs.toDouble * 0.5
                     size = math.min(length * (0.62 + long * 0.3), radius * (1.02 - f) * 1.35 + 0.08)
                     made <- sprig(
                               at(f),
                               yaw + side * (0.55 + turnY * 0.4),
                               slope * 0.6 + 0.08 + (tilt - 0.5) * 0.2,
                               side * 0.25 + (roll - 0.5) * 0.4,
                               size,
                               size * 0.75,
                               0.36 + f * 0.34 + shade * 0.1,
                               BoughPart.Side,
                             )
                   } yield made
               }
      inner <- (if (radius > 0.3) List(0, 1) else Nil).traverse { _ =>
                 for {
                   along <- next
                   up    <- next
                   turnY <- next
                   tilt  <- next
                   roll  <- next
                   shade <- next
                   base = at(0.18 + along * 0.2)
                   size = math.min(0.4, radius * 0.5)
                   made <- sprig(
                             Vec3(base.x, base.y + (up - 0.5) * 0.08, base.z),
                             yaw + (turnY - 0.5) * 2.6,
                             (tilt - 0.5) * 0.8,
                             roll * 6.28,
                             size,
                             size * 0.8,
                             0.2 + shade * 0.1,
                             BoughPart.Inner,
                           )
                 } yield made
               }
    } yield (limb, tip :: (sides ++ inner))
  }

  /** The shoot at the top of the tree: sprigs that point up, in a ring. */
  private val topShoot: Rng[List[BoughSprig]] =
    (0 until TopShoot).toList.traverse { index =>
      sprig(
        Vec3(0.0, TreeShape.Top - 0.2, 0.0),
        index.toDouble * 0.9,
        1.15 + (index % 2).toDouble * 0.2,
        0.0,
        0.3,
        0.16,
        0.9,
        BoughPart.Tip,
      )
    }

  /** The branches of the tree for a seed. The same seed gives the same tree. */
  def layout(seed: Int): TreeBoughs = {
    val all: Rng[TreeBoughs] =
      for {
        branches <- (0 until Layers)
                      .toList
                      .flatMap(layer => (0 until branchesOf(layer)).toList.map(index => (layer, index)))
                      .traverse { case (layer, index) => branch(layer, index) }
        top      <- topShoot
      } yield TreeBoughs(
        (branches.flatMap { case (_, sprigs) => sprigs } ++ top).toVector,
        branches.map { case (limb, _) => limb }.toVector,
      )
    all.runA(Mulberry32(seed)).value
  }
}
