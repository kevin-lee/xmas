package kevinlee.xmas.three

import kevinlee.xmas.room.Mulberry32
import org.scalajs.dom

import scala.scalajs.js

/** How a mesh takes part in the shadows of the room. */
private[three] enum Shadow {
  case Both
  case Cast
  case Receive
  case Neither
}

/** How a picture repeats on a surface. */
private[three] enum Wrap {
  case Repeat
  case Clamp
}

/** The random numbers of the design, as a thing that gives the next number on each call. The
  * design draws thousands of random marks in its pictures, so the three.js boundary keeps the
  * state of the generator here. The pure generator is [[Mulberry32]].
  */
final private[three] class RoomRandom(seed: Int) {

  // scalafix:off DisableSyntax.var
  private var rng: Mulberry32 = Mulberry32(seed)
  // scalafix:on DisableSyntax.var

  /** The next number, from 0 (included) to 1 (not included). */
  def next(): Double = {
    val (following, number) = rng.next
    rng = following
    number
  }

  /** The next whole number from 0 to `count` - 1. */
  def below(count: Int): Int = math.min(count - 1, (next() * count.toDouble).toInt)
}

/** Drawing helpers for the canvas pictures of the room. */
private[three] object CanvasPaint {

  type Ctx = dom.CanvasRenderingContext2D

  /** The font of the hand-written texts: a marker font for English and a hand-written font for Korean.
    * The marker font has small letters, so that a name such as `sbt Plugin` keeps its letters.
    */
  val Marker: String =
    "\"Gochi Hand\", \"Gaegu\", \"Marker Felt\", \"Chalkboard SE\", \"Comic Sans MS\", cursive"

  val Tau: Double = 6.283

  /** `count` small light and dark marks at random places. `alpha` is the largest opacity of a mark. */
  def speckle(g: Ctx, width: Double, height: Double, count: Int, random: RoomRandom, alpha: Double): Unit =
    (0 until count).foreach { _ =>
      g.fillStyle =
        if (random.next() < 0.5) "rgba(0,0,0," + (random.next() * alpha).toString + ")"
        else "rgba(255,255,255," + (random.next() * alpha).toString + ")"
      g.fillRect(random.next() * width, random.next() * height, 1.0 + random.next() * 1.5, 1.0 + random.next() * 1.5)
    }

  /** A soft round spot. `rgb` is a colour as 3 numbers with commas, such as `120,84,48`. */
  def blob(g: Ctx, x: Double, y: Double, radius: Double, rgb: String, alpha: Double): Unit = {
    val gradient = g.createRadialGradient(x, y, 0.0, x, y, radius)
    gradient.addColorStop(0.0, "rgba(" + rgb + "," + alpha.toString + ")")
    gradient.addColorStop(1.0, "rgba(" + rgb + ",0)")
    g.fillStyle = gradient
    g.fillRect(x - radius, y - radius, radius * 2.0, radius * 2.0)
  }

  /** The colour number of `#rrggbb`. A text that is not a colour gives black. */
  def number(hex: String): Int =
    scala.util.Try(Integer.parseInt(hex.stripPrefix("#"), 16)).getOrElse(0)

  /** The path of a rectangle with round corners. The caller fills it or strokes it. */
  def roundRect(g: Ctx, x: Double, y: Double, width: Double, height: Double, radius: Double): Unit = {
    g.beginPath()
    g.moveTo(x + radius, y)
    g.lineTo(x + width - radius, y)
    g.quadraticCurveTo(x + width, y, x + width, y + radius)
    g.lineTo(x + width, y + height - radius)
    g.quadraticCurveTo(x + width, y + height, x + width - radius, y + height)
    g.lineTo(x + radius, y + height)
    g.quadraticCurveTo(x, y + height, x, y + height - radius)
    g.lineTo(x, y + radius)
    g.quadraticCurveTo(x, y, x + radius, y)
    g.closePath()
  }
}
