package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.ChristmasRoom
import kevinlee.xmas.three.CanvasPaint.{blob, Ctx}

import scala.scalajs.js

/** The snow and the frost on the north window of the room (issue 122).
  *
  * Snow lies on the outer side of each of the 18 panes: it is deep in the 2 lower corners of a pane
  * and thin in the middle. The snow on the sill is deeper. Frost makes the edges of each pane
  * white, most in its 2 lower corners.
  */
private[three] object ChristmasFrost {

  private val HZ: Double   = ChristmasRoom.HalfDepth
  private val WX: Double   = ChristmasRoom.WindowHalfWidth
  private val Sill: Double = ChristmasRoom.Sill
  private val WTop: Double = ChristmasRoom.WindowTop

  /** The width of one of the 3 sashes, and the z of the middle of the frame. */
  private val SashW: Double  = WX * 2.0 / 3.0
  private val FrameZ: Double = -HZ - 0.1

  /** The number of points of the top line of the snow on a pane. */
  private val Steps: Int = 14

  /** The frost on one pane: a soft white edge that is widest in the 2 lower corners, and small
    * crystals of ice in it.
    */
  private def frost(g: Ctx, w: Double, h: Double): Unit = {
    val r = new RoomRandom(626)
    g.clearRect(0.0, 0.0, w, h)
    List((0.0, h, 190.0, 0.6), (w, h, 190.0, 0.6), (0.0, 0.0, 100.0, 0.4), (w, 0.0, 100.0, 0.4)).foreach {
      case (x, y, radius, alpha) => blob(g, x, y, radius, "255,255,255", alpha)
    }
    (0 until 44).foreach { i =>
      val u = i.toDouble / 43.0
      blob(g, u * w, h, 34.0 + r.next() * 26.0, "255,255,255", 0.3)
      blob(g, u * w, 0.0, 18.0 + r.next() * 14.0, "255,255,255", 0.2)
      blob(g, 0.0, u * h, 20.0 + r.next() * 16.0, "255,255,255", 0.22)
      blob(g, w, u * h, 20.0 + r.next() * 16.0, "255,255,255", 0.22)
    }
    g.lineCap = "round"
    (0 until 2600).foreach { _ =>
      val x    = r.next() * w
      val y    = r.next() * h
      // 0 at the frame of the pane
      val edge = List(x, w - x, y * 1.6, (h - y) * 0.7).min / w
      if (r.next() >= edge * 9.0) {
        val angle  = r.next() * 6.283
        val length = 2.0 + r.next() * 5.0
        g.strokeStyle = "rgba(255,255,255," + (0.12 + r.next() * 0.3).toString + ")"
        g.lineWidth = 0.8 + r.next() * 0.8
        // a crystal: 3 lines through one point
        (0 until 3).foreach { k =>
          val turn = angle + k.toDouble * 1.047
          g.beginPath()
          g.moveTo(x - math.cos(turn) * length, y - math.sin(turn) * length)
          g.lineTo(x + math.cos(turn) * length, y + math.sin(turn) * length)
          g.stroke()
        }
      } else ()
    }
  }

  def build(kit: ChristmasKit): Unit = {
    val scene = kit.scene
    val r     = kit.random(818)
    val winH  = WTop - Sill
    val paneH = winH / 3.0 - 0.036
    val snow  = ChristmasStreet.outdoor(0xf4f7ff, 0.95, 0.62)
    val ice   = Gl.basic(
      js.Dynamic
        .literal(
          map = kit.ctex(512, 512, Wrap.Clamp)(frost),
          transparent = true,
          depthWrite = false,
          opacity = 0.5,
          side = Gl.DoubleSide,
        )
    )
    for {
      sash   <- List(-1, 0, 1)
      column <- List(0, 1)
      row    <- List(0, 1, 2)
    } {
      val x0    = sash.toDouble * SashW - SashW / 2.0 + column.toDouble * SashW / 2.0 + 0.03
      val wide  = SashW / 2.0 - 0.06
      val y0    = Sill + winH * row.toDouble / 3.0 + (if (row === 0) 0.01 else 0.018)
      val left  = 0.05 + r.next() * 0.06
      val right = 0.05 + r.next() * 0.06
      val low   = 0.012 + r.next() * 0.014
      val heap  = Gl.shape()
      val _     = heap.moveTo(x0, y0)
      (0 to Steps).foreach { i =>
        val u      = i.toDouble / Steps.toDouble
        val corner = math.pow(math.abs(u * 2.0 - 1.0), 2.4)
        val _      = heap.lineTo(
          x0 + wide * u,
          y0 + low + (if (u < 0.5) left else right) * corner +
            0.004 * math.sin(u * 23.0 + sash.toDouble + column.toDouble * 3.0),
        )
      }
      val _     = heap.lineTo(x0 + wide, y0)
      val lying = Gl.mesh(Gl.shapeGeometry(heap, 12), snow)
      lying.position.z = FrameZ - 0.034
      val _     = kit.add(lying, scene, Shadow.Neither)
      val pane  = Gl.mesh(Gl.planeGeometry(wide, paneH), ice)
      val _     = pane.position.set(x0 + wide / 2.0, y0 + paneH / 2.0, FrameZ - 0.03)
      // Half of the panes show the picture of the frost the other way round.
      pane.scale.x = if (r.next() < 0.5) 1.0 else -1.0
      val _     = scene.add(pane)
    }
    // the deeper snow on the sill
    val _     = kit.box(4.3, 0.06, 0.13, snow, 0.0, 0.72, -HZ - 0.265, scene, Shadow.Neither)

    val tint = Gl.colourOf(0xffffff)
    kit.onLook { look =>
      val _ = tint.setRGB(look.sky.red, look.sky.green, look.sky.blue)
      val _ = ice.color.set(0xffffff).multiply(tint).multiplyScalar(2.2)
    }
  }
}
