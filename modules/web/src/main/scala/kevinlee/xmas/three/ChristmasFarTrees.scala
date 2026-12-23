package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.three.CanvasPaint.{blob, Ctx}

/** The painted trees of the street outside the room (issue 122): the far trees
  * behind the 3D houses of the north window (`ChristmasOutsidePaint.farView`), and the trees between
  * the painted houses that the hall shows behind its front door and its kitchen window
  * (`ChristmasOutsidePaint.street`).
  *
  * The trees stand in rows. A row that is farther away is paler, because snow is in the air
  * between the rows. A spruce has tiers with ragged edges, dark below and with snow on top. A bare
  * tree has limbs that fork, and a pale cloud where its twigs are too fine to see.
  *
  * The sizes are in metres, as in the painting.
  */
private[three] object ChristmasFarTrees {

  /** One row of trees: the number of trees, the least and the greatest height, how pale the row
    * is from 0 to 1, how far its ground is over the ground line, and how much of a bough of a
    * spruce the snow covers, from 0 (its upper edge) to 1 (almost all of it).
    */
  final private case class Row(count: Int, low: Double, high: Double, pale: Double, lift: Double, cover: Double)

  /** The 3 rows of the far view. They are far away, so they are pale. */
  private val FarRows: List[Row] =
    List(Row(44, 2.6, 4.2, 0.62, -1.15, 0.0), Row(36, 3.4, 5.8, 0.4, -0.75, 0.0), Row(26, 4.2, 7.6, 0.16, -0.3, 0.0))

  /** The 2 rows of the street of the hall: 46 trees between and behind its houses, as near as the
    * houses. A near spruce is clear and dark, so the snow covers most of each bough. With less
    * snow the boughs and the snow look like stripes in a small window.
    */
  private val StreetRows: List[Row] =
    List(Row(20, 3.0, 5.6, 0.32, -0.95, 0.8), Row(26, 3.4, 7.5, 0.08, -0.45, 0.8))

  /** The colour between 2 colours, as three.js mixes them. */
  private def mix(from: String, to: String, t: Double): String =
    "#" + Gl.colour(from).lerp(Gl.colour(to), t).getHexString().toString

  private def spruce(
    g: Ctx,
    r: RoomRandom,
    haze: String
  )(x: Double, base: Double, height: Double, pale: Double, cover: Double): Unit = {
    val tiers = 8 + r.below(5)
    val half  = height * (0.17 + r.next() * 0.05)
    val dark  = mix("#2f4a42", haze, pale)
    val light = mix("#4d6a62", haze, pale)
    val white = mix("#ffffff", haze, pale * 0.6)
    g.fillStyle = mix("#3a2c22", haze, pale)
    g.fillRect(x - height * 0.012, base - height * 0.2, height * 0.024, height * 0.2)
    (0 until tiers).foreach { k =>
      val f     = k.toDouble / tiers.toDouble
      val y     = base - height * (0.1 + 0.86 * f)
      val wide  = half * math.pow(1.0 - f, 0.9) + height * 0.012
      val thick = height * 0.9 / tiers.toDouble * 1.9
      List(-1.0, 1.0).foreach { side =>
        val reach = wide * (0.82 + r.next() * 0.36)
        val droop = thick * (0.1 + r.next() * 0.2)
        // the bough
        g.fillStyle = if (k % 2 === 1) dark else light
        g.beginPath()
        g.moveTo(x, y - thick)
        g.lineTo(x + side * reach * 0.45, y - thick * 0.42)
        g.lineTo(x + side * reach, y + droop)
        g.lineTo(x + side * reach * 0.6, y + droop * 0.4)
        g.lineTo(x, y + thick * 0.1)
        g.fill()
        // the snow on it
        g.fillStyle = white
        g.beginPath()
        g.moveTo(x, y - thick * 1.02)
        g.lineTo(x + side * reach * 0.5, y - thick * 0.5)
        g.lineTo(x + side * reach * 1.02, y + droop * 0.75)
        // the lower edge of the snow: more cover moves it down over the bough
        g.lineTo(x + side * reach * 0.62, y - thick * 0.12 + droop * 0.2 + cover * thick * 0.22)
        g.lineTo(x + side * reach * 0.2, y - thick * 0.52 + cover * thick * 0.38)
        g.lineTo(x, y - thick * 0.7 + cover * thick * 0.45)
        g.fill()
      }
    }
  }

  private def bareTree(
    g: Ctx,
    r: RoomRandom,
    haze: String
  )(x: Double, base: Double, height: Double, pale: Double): Unit = {
    val wood  = mix("#4a3c30", haze, pale + 0.1)
    val white = mix("#ffffff", haze, pale * 0.6)
    def fork(px: Double, py: Double, angle: Double, length: Double, width: Double, level: Int): Unit = {
      val ex = px + math.cos(angle) * length
      val ey = py - math.sin(angle) * length
      g.strokeStyle = wood
      g.lineWidth = width
      g.beginPath()
      g.moveTo(px, py)
      g.quadraticCurveTo((px + ex) / 2.0 + (r.next() - 0.5) * length * 0.2, (py + ey) / 2.0 - length * 0.05, ex, ey)
      g.stroke()
      // snow on a thick limb that is not steep
      if (level < 3 && math.abs(math.cos(angle)) > 0.5) {
        g.strokeStyle = white
        g.lineWidth = width * 0.5
        g.beginPath()
        g.moveTo(px, py - width * 0.5)
        g.lineTo(ex, ey - width * 0.5)
        g.stroke()
      } else ()
      if (level > 0) {
        val kids = 2 + (if (r.next() < 0.35) 1 else 0)
        (0 until kids).foreach { i =>
          fork(
            ex,
            ey,
            angle + (i.toDouble - (kids - 1).toDouble / 2.0) * (0.5 + r.next() * 0.3) + (r.next() - 0.5) * 0.25,
            length * (0.62 + r.next() * 0.16),
            math.max(0.012, width * 0.62),
            level - 1,
          )
        }
      } else ()
    }
    g.lineCap = "round"
    (0 until 9).foreach { _ =>
      blob(
        g,
        x + (r.next() - 0.5) * height * 0.5,
        base - height * (0.55 + r.next() * 0.35),
        height * (0.12 + r.next() * 0.1),
        "225,232,244",
        0.16,
      )
    }
    fork(x, base, math.Pi / 2.0 + (r.next() - 0.5) * 0.1, height * 0.34, height * 0.03, 6)
  }

  /** Paints the 3 rows of the far view. `width` is the width of the painting, `ground` is its ground
    * line, and `haze` is the colour of the sky near the ground, which the far rows go to.
    */
  def far(g: Ctx, width: Double, ground: Double, haze: String): Unit = rows(g, width, ground, haze, FarRows, 909)

  /** Paints the 2 rows of the street of the hall. The houses are painted over them. */
  def street(g: Ctx, width: Double, ground: Double, haze: String): Unit = rows(g, width, ground, haze, StreetRows, 910)

  private def rows(g: Ctx, width: Double, ground: Double, haze: String, all: List[Row], seed: Int): Unit = {
    val r = new RoomRandom(seed)
    all.foreach { row =>
      val trees = (0 until row.count).toList.map { i =>
        (
          (i.toDouble + r.next()) / row.count.toDouble * (width + 2.0) - 1.0,
          row.low + r.next() * (row.high - row.low),
          r.next()
        )
      }
      trees.foreach {
        case (x, height, kind) =>
          val base = ground + row.lift + r.next() * 0.3
          if (kind < 0.68) spruce(g, r, haze)(x, base, height, row.pale, row.cover)
          else bareTree(g, r, haze)(x, base, height * 0.85, row.pale)
      }
      // snow in the air between this row and the next
      g.fillStyle = "rgba(214,224,240,0.13)"
      g.fillRect(0.0, ground - 9.0, width, 9.6)
    }
  }
}
