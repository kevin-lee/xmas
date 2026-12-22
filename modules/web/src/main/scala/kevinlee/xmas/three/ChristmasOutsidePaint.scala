package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.three.CanvasPaint.{blob, Ctx}

/** The pictures of the winter street outside the north window of the room: the
  * street, which the look of the room tints to the colours of the night, and its lights. Both use the random numbers and the seeds of the approved
  * design, so the street looks the same.
  *
  * The sizes in the pictures are in metres. The street is 34 m wide and 17 m high, and the ground
  * line is at y = [[GroundY]].
  */
private[three] object ChristmasOutsidePaint {

  private val Tau: Double = 6.283

  /** The width of the street in metres. */
  private val Width: Double = 34.0

  /** The height of the street in metres. */
  private val Height: Double = 17.0

  /** The ground line of the street. */
  val GroundY: Double = 12.6

  /** One house of the street. `x` is its left side, `w` its width, `h` the height of its walls and
    * `roof` the height of its roof. A window is (x from the left side, height of its bottom over
    * the ground). `door` is the x of the door from the left side.
    */
  final private[three] case class House(
    x: Double,
    w: Double,
    h: Double,
    roof: Double,
    wall: String,
    roofColour: String,
    windows: List[(Double, Double)],
    door: Double,
  )

  private[three] val Houses: List[House] = List(
    House(
      4.2,
      5.2,
      3.4,
      2.6,
      "#8a5a44",
      "#4a3a36",
      List((0.7, 1.3), (2.2, 1.3), (3.8, 1.3), (0.9, 2.9), (3.4, 2.9)),
      2.25
    ),
    House(
      11.6,
      4.4,
      5.2,
      2.2,
      "#c9b08a",
      "#5a3a30",
      List((0.6, 1.4), (3.0, 1.4), (0.6, 3.5), (1.8, 3.5), (3.0, 3.5)),
      1.8
    ),
    House(
      18.6,
      6.0,
      3.6,
      2.8,
      "#7a3c34",
      "#3e3836",
      List((0.8, 1.3), (2.3, 1.3), (4.6, 1.3), (1.4, 3.0), (4.2, 3.0)),
      3.45
    ),
    House(26.4, 4.6, 4.6, 2.4, "#9aa48c", "#4a4038", List((0.6, 1.4), (3.2, 1.4), (0.6, 3.2), (3.2, 3.2)), 1.9),
  )

  /** The winter colours of the street. */
  private val Sky: List[String]    = List("#93a8c8", "#c9d5e8", "#eef2f8")
  private val Ground: List[String] = List("#f6f8fc", "#dfe6f0")
  private val Hills: List[String]  = List("#dfe6f0", "#cdd7e6")

  /** The values from `0` while they are below or equal to `end`, in steps of `step`. The design
    * adds the step to the last value each time, so this function does the same.
    */
  private def steps(step: Double, end: Double, inclusive: Boolean): List[Double] =
    Iterator.iterate(0.0)(_ + step).takeWhile(x => if (inclusive) x <= end else x < end).toList

  /** The painted street in winter: sky, clouds, hills, the trees of [[ChristmasFarTrees]], the snowy
    * ground, 4 houses, a fence and snow drifts.
    */
  def street(g: Ctx, w: Double, h: Double): Unit = paintStreet(Near.Shown)(g, w, h)

  /** The far view only: the sky, the hills and the far trees ([[ChristmasFarTrees]]), with no houses
    * and no fence. The houses and the garden in front of this picture are 3D models ([[ChristmasStreet]]).
    */
  def farView(g: Ctx, w: Double, h: Double): Unit = paintStreet(Near.Hidden)(g, w, h)

  /** The near things of the painted street: the houses, the fence and the street lamps. */
  private enum Near {
    case Shown
    case Hidden
  }

  private def paintStreet(near: Near)(g: Ctx, w: Double, h: Double): Unit = {
    val _      = h
    val scale  = w / Width
    val r      = new RoomRandom(404)
    g.save()
    g.scale(scale, scale)
    val sky    = g.createLinearGradient(0.0, 0.0, 0.0, GroundY)
    sky.addColorStop(0.0, Sky(0))
    sky.addColorStop(0.6, Sky(1))
    sky.addColorStop(1.0, Sky(2))
    g.fillStyle = sky
    g.fillRect(0.0, 0.0, Width, Height)
    (0 until 26).foreach { _ =>
      blob(g, r.next() * Width, 1.0 + r.next() * 7.0, 1.2 + r.next() * 2.6, "255,255,255", 0.2)
    }
    // far hills
    Hills.zipWithIndex.foreach {
      case (colour, k) =>
        g.fillStyle = colour
        g.beginPath()
        g.moveTo(0.0, Height)
        steps(0.5, Width, inclusive = true).foreach { x =>
          g.lineTo(
            x,
            GroundY - 2.6 + k.toDouble * 0.9 - math.sin(x * 0.31 + k.toDouble * 2.0) * 0.8 - math.sin(
              x * 0.77 + k.toDouble
            ) * 0.3,
          )
        }
        g.lineTo(Width, Height)
        g.fill()
    }
    // trees behind the houses
    near match {
      case Near.Shown => ChristmasFarTrees.street(g, Width, GroundY, Sky(1))
      case Near.Hidden => ChristmasFarTrees.far(g, Width, GroundY, Sky(1))
    }
    // ground
    val ground = g.createLinearGradient(0.0, GroundY - 0.4, 0.0, Height)
    ground.addColorStop(0.0, Ground(0))
    ground.addColorStop(1.0, Ground(1))
    g.fillStyle = ground
    g.beginPath()
    g.moveTo(0.0, Height)
    steps(0.5, Width, inclusive = true).foreach(x => g.lineTo(x, GroundY - 0.1 - math.sin(x * 0.5) * 0.12))
    g.lineTo(Width, Height)
    g.fill()
    g.fillStyle = "#e9eef6"
    near match {
      case Near.Shown =>
        // houses
        Houses.foreach(house => paintHouse(g, house))
        // a fence
        g.fillStyle = "#e9eef6"
        steps(0.34, Width, inclusive = false).foreach(x => g.fillRect(x, GroundY + 0.75, 0.14, 0.75))
        g.fillRect(0.0, GroundY + 0.95, Width, 0.08)
        g.fillRect(0.0, GroundY + 1.25, Width, 0.08)
      case Near.Hidden => ()
    }
    // snow drifts
    (0 until 40).foreach { _ =>
      blob(g, r.next() * Width, GroundY + 0.4 + r.next() * 4.0, 0.8 + r.next() * 1.6, "255,255,255", 0.7)
    }
    g.restore()
  }

  /** One house with snow on its roof and on its chimney. */
  private def paintHouse(g: Ctx, house: House): Unit = {
    val x   = house.x
    val y   = GroundY
    val top = y - house.h
    g.fillStyle = house.wall
    g.fillRect(x, top, house.w, house.h)
    g.fillStyle = "rgba(0,0,0,0.12)"
    Iterator.from(0).takeWhile(k => k.toDouble < house.h / 0.22).foreach { k =>
      g.fillRect(x, top + k.toDouble * 0.22, house.w, 0.03)
    }
    g.fillStyle = house.roofColour
    g.beginPath()
    g.moveTo(x - 0.4, top + 0.05)
    g.lineTo(x + house.w / 2.0, top - house.roof)
    g.lineTo(x + house.w + 0.4, top + 0.05)
    g.fill()
    g.fillStyle = "#5a4038"
    g.fillRect(x + house.w * 0.72, top - house.roof * 0.95, 0.5, house.roof * 0.7)
    g.fillStyle = "#f8fafe"
    g.beginPath()
    g.moveTo(x - 0.5, top + 0.02)
    g.lineTo(x + house.w / 2.0, top - house.roof - 0.14)
    g.lineTo(x + house.w + 0.5, top + 0.02)
    g.lineTo(x + house.w + 0.25, top + 0.12)
    g.lineTo(x + house.w / 2.0, top - house.roof + 0.42)
    g.lineTo(x - 0.25, top + 0.12)
    g.fill()
    g.fillRect(x + house.w * 0.72 - 0.06, top - house.roof * 0.95 - 0.14, 0.62, 0.2)
    g.fillStyle = "#f2ead8"
    g.fillRect(x - 0.05, top - 0.04, house.w + 0.1, 0.12)
    house.windows.foreach {
      case (wx, wy) =>
        g.fillStyle = "#f2ead8"
        g.fillRect(x + wx - 0.08, y - wy - 0.98, 0.96, 1.16)
        g.fillStyle = "#42506a"
        g.fillRect(x + wx, y - wy - 0.9, 0.8, 1.0)
        g.fillStyle = "#f2ead8"
        g.fillRect(x + wx + 0.37, y - wy - 0.9, 0.06, 1.0)
        g.fillRect(x + wx, y - wy - 0.43, 0.8, 0.06)
    }
    g.fillStyle = "#5a2a22"
    g.fillRect(x + house.door, y - 1.9, 0.9, 1.9)
    g.fillStyle = "#2f5a3c"
    g.beginPath()
    g.arc(x + house.door + 0.45, y - 1.35, 0.24, 0.0, Tau)
    g.fill()
  }

  /** The lights of the street at night on black: stars, the moon, the windows, the light strings
    * along the roofs, the lights over the doors and 3 street lamps. The scene adds this picture to
    * the street.
    */
  def lights(g: Ctx, w: Double, h: Double): Unit = paintLights(Near.Shown)(g, w, h)

  /** The lights of the far view only: the stars and the moon. */
  def farLights(g: Ctx, w: Double, h: Double): Unit = paintLights(Near.Hidden)(g, w, h)

  private def paintLights(near: Near)(g: Ctx, w: Double, h: Double): Unit = {
    val scale = w / Width
    val r     = new RoomRandom(515)
    g.fillStyle = "#000"
    g.fillRect(0.0, 0.0, w, h)
    g.save()
    g.scale(scale, scale)
    (0 until 420).foreach { _ =>
      g.fillStyle = "rgba(255,255,255," + (0.3 + r.next() * 0.7).toString + ")"
      val size = 0.02 + r.next() * 0.035
      g.fillRect(r.next() * Width, r.next() * 8.6, size, size)
    }
    blob(g, 24.5, 3.2, 2.6, "190,205,255", 0.5)
    g.fillStyle = "#f4f2e6"
    g.beginPath()
    g.arc(24.5, 3.2, 0.55, 0.0, Tau)
    g.fill()
    (near match {
      case Near.Shown => Houses
      case Near.Hidden => Nil
    }).zipWithIndex.foreach {
      case (house, hi) =>
        val x   = house.x
        val y   = GroundY
        val top = y - house.h
        house.windows.zipWithIndex.foreach {
          case ((wx, wy), wi) =>
            if ((hi + wi) % 4 === 3) ()
            else {
              blob(g, x + wx + 0.4, y - wy - 0.4, 1.5, "255,170,70", 0.5)
              g.fillStyle = if ((hi + wi) % 3 =!= 0) "#ffcf7a" else "#ffe2a8"
              g.fillRect(x + wx, y - wy - 0.9, 0.8, 1.0)
              g.fillStyle = "#7a4a1a"
              g.fillRect(x + wx + 0.37, y - wy - 0.9, 0.06, 1.0)
              g.fillRect(x + wx, y - wy - 0.43, 0.8, 0.06)
            }
        }
        // a string of warm lights along the roof
        (0 to 22).foreach { k =>
          val f  = k.toDouble / 22.0
          val lx =
            if (f < 0.5) x - 0.4 + (house.w / 2.0 + 0.4) * (f * 2.0)
            else x + house.w / 2.0 + (house.w / 2.0 + 0.4) * ((f - 0.5) * 2.0)
          val ly =
            if (f < 0.5) top + 0.1 - (house.roof + 0.05) * (f * 2.0)
            else top - house.roof + 0.05 + (house.roof + 0.05) * ((f - 0.5) * 2.0)
          blob(g, lx, ly + 0.08, 0.26, "255,214,140", 1.0)
        }
        blob(g, x + house.door + 0.45, y - 2.2, 0.9, "255,190,110", 0.9)
    }
    (near match {
      case Near.Shown => List(8.6, 16.6, 24.4)
      case Near.Hidden => Nil
    }).foreach { lx =>
      blob(g, lx, GroundY - 2.2, 1.7, "255,200,120", 0.85)
      blob(g, lx, GroundY - 2.2, 0.4, "255,240,210", 1.0)
    }
    g.restore()
  }
}
