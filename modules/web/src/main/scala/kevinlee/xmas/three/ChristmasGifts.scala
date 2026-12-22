package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.{GiftPlace, TreeShape}
import kevinlee.xmas.three.ChristmasPaint.Paper
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** One present of a gift stack: its size `w` by `h` by `d`, its place (`x`, `z`) in the stack and
  * its turn `turnY`. A `loose` present stands on the floor next to the stack.
  */
final private[three] case class Gift(
  w: Double,
  h: Double,
  d: Double,
  x: Double,
  z: Double,
  turnY: Double,
  loose: Boolean
)

/** The stacks of small gifts on 4 sides of the tree, and 3 smaller stacks between them. The big gift
  * box with the name ([[ChristmasGift]]) is on the other side.
  */
private[three] object ChristmasGifts {

  private def stacked(w: Double, h: Double, d: Double, x: Double, z: Double, turnY: Double): Gift =
    Gift(w, h, d, x, z, turnY, loose = false)

  private def loose(w: Double, h: Double, d: Double, x: Double, z: Double, turnY: Double): Gift =
    Gift(w, h, d, x, z, turnY, loose = true)

  /** The stacks, one for each side of the tree. Side 0 is the side of the big gift box. */
  private val Shapes: Vector[List[Gift]] = Vector(
    List(
      stacked(0.52, 0.3, 0.46, 0.0, 0.0, 0.1),
      stacked(0.36, 0.22, 0.32, 0.02, 0.0, -0.3),
      stacked(0.22, 0.15, 0.2, -0.02, 0.01, 0.5),
      loose(0.26, 0.2, 0.24, 0.5, 0.08, 0.7),
    ),
    List(
      stacked(0.46, 0.26, 0.42, 0.0, 0.0, -0.2),
      stacked(0.3, 0.3, 0.3, 0.0, 0.02, 0.35),
      loose(0.24, 0.16, 0.34, -0.46, 0.05, -0.5),
    ),
    List(
      stacked(0.5, 0.24, 0.5, 0.0, 0.0, 0.3),
      stacked(0.38, 0.2, 0.3, -0.03, 0.02, -0.1),
      stacked(0.2, 0.2, 0.2, 0.03, 0.0, 0.6),
      loose(0.3, 0.16, 0.22, 0.48, 0.1, -0.4),
    ),
    List(
      stacked(0.42, 0.34, 0.4, 0.0, 0.0, 0.15),
      stacked(0.26, 0.18, 0.26, 0.01, 0.01, -0.45),
      loose(0.2, 0.14, 0.3, 0.42, 0.1, 0.9),
    ),
    List(
      stacked(0.48, 0.22, 0.4, 0.0, 0.0, -0.1),
      stacked(0.34, 0.26, 0.3, 0.02, -0.02, 0.4),
      stacked(0.2, 0.13, 0.2, 0.0, 0.0, -0.2),
      loose(0.24, 0.24, 0.22, -0.46, 0.08, 0.3),
    ),
  )

  /** The ribbons of the stacks. */
  private val Ribbons: Vector[List[Int]] = Vector(
    List(0xe9c46a, 0xa8141e, 0xf2e8d6),
    List(0xe6e9ee, 0x2c5ab0, 0xe6e9ee),
    List(0xb3121d, 0xb3121d, 0xe9c46a),
    List(0xc9702a, 0x5a3420, 0xc9702a),
    List(0x6a4fb0, 0x6a4fb0, 0xf4f0ff),
  )

  /** The 3 smaller stacks: their place as a number of steps from the first bearing, and their presents. */
  private val Neutral: List[(Double, List[Gift])] = List(
    (0.5, List(stacked(0.3, 0.2, 0.26, 0.0, 0.0, 0.4), stacked(0.2, 0.14, 0.18, 0.0, 0.0, -0.2))),
    (2.5, List(stacked(0.26, 0.26, 0.26, 0.0, 0.0, 0.7))),
    (4.5, List(stacked(0.34, 0.16, 0.26, 0.0, 0.0, -0.3), stacked(0.2, 0.18, 0.2, 0.0, 0.0, 0.3))),
  )

  private val NeutralRibbons: List[Int] = List(0xf2e8d6, 0xd9a441, 0x8a6238)

  def build(kit: ChristmasKit): Unit = {
    val ribbons = scala.collection.mutable.Map.empty[Int, Obj]

    def ribbon(colour: Int): Obj =
      ribbons.getOrElseUpdate(
        colour,
        kit.stdWith(colour, 0.42, 0.15, js.Dynamic.literal(envMap = kit.environment, envMapIntensity = 0.4)),
      )

    def gift(gift: Gift, paper: Obj, rib: Int, y: Double, parent: Obj, bow: Boolean): Unit = {
      val g     = kit.group(gift.x, y + gift.h / 2.0, gift.z, gift.turnY, parent)
      val rm    = ribbon(rib)
      val small = math.min(gift.w, gift.d)
      val rw    = small * 0.16
      val _     = kit.box(gift.w, gift.h, gift.d, paper, 0.0, 0.0, 0.0, g)
      val _     = kit.box(rw, gift.h + 0.005, gift.d + 0.005, rm, 0.0, 0.0, 0.0, g, Shadow.Receive)
      val _     = kit.box(gift.w + 0.005, gift.h + 0.005, rw, rm, 0.0, 0.0, 0.0, g, Shadow.Receive)
      if (bow) {
        val knot = kit.greenery.bow(small * 0.62, 0.0, gift.h / 2.0 + small * 0.13, 0.0, 0.5, g, rm, tails = false)
        knot.rotation.x = -0.35
      } else ()
    }

    // The presents that are not loose stand one on the other. Only the top one and the loose ones have a bow.
    def stack(shape: List[Gift], papers: List[Obj], ribs: List[Int], parent: Obj): Unit = {
      val top = shape.count(!_.loose) - 1
      val _   = shape.zipWithIndex.foldLeft(0.0) {
        case (y, (one, k)) =>
          val paper = papers(k % papers.length)
          val rib   = ribs(k % ribs.length)
          if (one.loose) {
            gift(one, paper, rib, 0.0, parent, bow = true)
            y
          } else {
            gift(one, paper, rib, y, parent, bow = k === top)
            y + one.h
          }
      }
    }

    val p          = kit.paper
    val plaidRed   = kit.fabric(kit.plaid(Plaid.Red), 1.5, 1.5)
    val plaidGreen = kit.fabric(kit.plaid(Plaid.Green), 1.5, 1.5)
    val papers     = Vector(
      List(p(Paper.Dots, "#a8141e", "#f6efe0"), p(Paper.Bars, "#f2e8d6", "#a8141e"), plaidRed),
      List(
        p(Paper.Flakes, "#1e3a66", "#dfe9f6"),
        p(Paper.Stripes, "#dfe9f6", "#3a6ab0"),
        p(Paper.Dots, "#3a6ab0", "#f4f6fa")
      ),
      List(p(Paper.Stars, "#1f5a3c", "#e9c46a"), p(Paper.Trees, "#f2e8d6", "#2c6a44"), plaidGreen),
      List(
        p(Paper.Kraft, "#b98a55", "#8a6238"),
        p(Paper.Bars, "#c9702a", "#f2e0c0"),
        p(Paper.Dots, "#f2e0c0", "#c9702a")
      ),
      List(
        p(Paper.Dots, "#b9a8ea", "#ffffff"),
        p(Paper.Stars, "#efe9fb", "#8a74c9"),
        p(Paper.Stripes, "#8a74c9", "#efe9fb")
      ),
    )

    (1 until Shapes.length).foreach { side =>
      val at = GiftPlace.stack(side)
      val g  = kit.group(at.x, at.y, at.z, GiftPlace.bearingOf(side))
      stack(Shapes(side), papers(side), Ribbons(side), g)
    }

    val neutral = List(
      p(Paper.Kraft, "#c9a57b", "#a07c50"),
      p(Paper.Stars, "#f2e8d6", "#d9a441"),
      p(Paper.Bars, "#e9dfca", "#c9a57b"),
    )
    Neutral.foreach {
      case (steps, shape) =>
        val b = TreeShape.FirstBearing + steps * TreeShape.Step
        val g = kit.group(math.sin(b) * 1.08, 0.01, math.cos(b) * 1.08, b + 0.4)
        stack(shape, neutral, NeutralRibbons, g)
    }
  }
}
