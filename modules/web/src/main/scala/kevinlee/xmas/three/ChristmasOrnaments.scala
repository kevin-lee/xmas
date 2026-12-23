package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.model.Vec3
import kevinlee.xmas.room.{HungOrnament, OrnamentKind, OrnamentPlan}
import kevinlee.xmas.three.CanvasPaint.{Ctx, Tau}
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** The ornaments of the tree: painted baubles, glass drops, candy canes, gingerbread men, bells,
  * stars, snowflakes, icicles and bows. [[OrnamentPlan]] tells where each of them hangs.
  */
final private[three] class ChristmasOrnaments private (kit: ChristmasKit) {

  // --- materials -----------------------------------------------------------------------------------

  private val gold: Obj   = kit.shiny(0xd9a441, 0.25)
  private val red: Obj    = kit.shiny(0xb3121d, 0.25)
  private val icing: Obj  = lit(0xfff6e6, 0.7, 0.0, 0xfff0d8, 0.12)
  private val velvet: Obj = lit(0xb3121d, 0.8, 0.0, 0x3a0408, 0.5)
  private val ginger: Obj = lit(0xa9622c, 0.9, 0.0, 0x5a2c0c, 0.35)
  private val frost: Obj  = lit(0xf6fbff, 0.35, 0.2, 0xbcd4f0, 0.3)
  private val ice: Obj    = kit.stdWith(
    0xd6ecff,
    0.08,
    0.1,
    js.Dynamic
      .literal(
        transparent = true,
        opacity = 0.62,
        envMap = kit.environment,
        envMapIntensity = 1.2,
        emissive = 0x7fa8d8,
        emissiveIntensity = 0.18,
      ),
  )

  private val glass: Vector[Obj] =
    Vector(0x8a1220, 0x1f6a5a, 0x27509a, 0xb8782a, 0x6a2a7a).map(colour => kit.shiny(colour, 0.16))

  /** A material with a faint light of its own, so that the ornament shows on the dark side of the tree. */
  private def lit(colour: Int, roughness: Double, metalness: Double, light: Int, strength: Double): Obj =
    kit.stdWith(colour, roughness, metalness, js.Dynamic.literal(emissive = light, emissiveIntensity = strength))

  /** Shiny paint with a picture that also gives a little light. */
  private def painted(picture: Obj, roughness: Double, reflections: Double): Obj =
    kit.stdWith(
      0xffffff,
      roughness,
      0.12,
      js.Dynamic
        .literal(
          map = picture,
          envMap = kit.environment,
          envMapIntensity = reflections,
          emissive = 0xffffff,
          emissiveMap = picture,
          emissiveIntensity = 0.1,
        ),
    )

  private val cane: Obj = {
    val stripes = kit.ctex(128, 128, Wrap.Repeat) { (g, w, h) =>
      g.fillStyle = "#fffaf0"
      g.fillRect(0.0, 0.0, w, h)
      g.fillStyle = "#c4141f"
      List(-1.0, 0.0, 1.0).foreach(k => slant(g, k * w, 58.0, w, h))
    }
    painted(kit.tiled(stripes, 9.0, 1.0), 0.3, 0.4)
  }

  private val baubles: Vector[Obj] = ChristmasOrnaments
    .Paints
    .map {
      case (ground, draw) =>
        painted(
          kit.ctex(512, 256, Wrap.Repeat) { (g, w, h) =>
            g.fillStyle = ground
            g.fillRect(0.0, 0.0, w, h)
            draw(g, w, h)
            val r = kit.random(5)
            (0 until 500).foreach { _ =>
              g.fillStyle = "rgba(255,244,214," + (0.1 + r.next() * 0.3).toString + ")"
              g.fillRect(r.next() * w, r.next() * h, 1.5, 1.5)
            }
          },
          0.24,
          0.7,
        )
    }

  private def slant(g: Ctx, x: Double, width: Double, shift: Double, h: Double): Unit =
    ChristmasOrnaments.slant(g, x, width, shift, h)

  // --- shapes that many ornaments share ------------------------------------------------------------

  private val ball: Obj      = Gl.sphereGeometry(1.0, 32, 22)
  private val dot: Obj       = Gl.sphereGeometry(1.0, 10, 8)
  private val capShape: Obj  = Gl.cylinderGeometry(0.2, 0.22, 0.2, 14)
  private val ring: Obj      = Gl.torusGeometry(0.11, 0.026, 6, 16)
  private val smile: Obj     = Gl.torusGeometry(0.2, 0.03, 6, 14, math.Pi * 0.8)
  private val icicle: Obj    = Gl.coneGeometry(0.17, 2.7, 7)
  private val dropShape: Obj = Gl.latheGeometry(
    List(
      (0.0, -1.5),
      (0.05, -1.3),
      (0.12, -1.02),
      (0.46, -0.72),
      (0.7, -0.3),
      (0.74, 0.0),
      (0.6, 0.38),
      (0.3, 0.68),
      (0.16, 0.86),
      (0.13, 0.98),
      (0.0, 1.0),
    ),
    28,
  )
  private val bellShape: Obj = Gl.latheGeometry(
    List(
      (0.86, -0.74),
      (0.92, -0.7),
      (0.78, -0.52),
      (0.62, -0.1),
      (0.56, 0.3),
      (0.42, 0.58),
      (0.16, 0.74),
      (0.0, 0.76)
    ),
    28,
  )
  private val starShape: Obj = Gl.extrudeGeometry(
    kit.starShape,
    js.Dynamic.literal(depth = 0.16, bevelEnabled = true, bevelThickness = 0.12, bevelSize = 0.08, bevelSegments = 2),
  )

  /** The stick of a candy cane: straight, and then round the hook. */
  private val caneShape: Obj = {
    val stick = (0 to 8).toList.map(k => Vec3(0.34, -1.25 + k.toDouble * 0.2125, 0.0))
    val hook  = (1 to 8).toList.map { k =>
      val angle = k.toDouble * math.Pi / 8.0
      Vec3(math.cos(angle) * 0.34, 0.45 + math.sin(angle) * 0.38, 0.0)
    }
    Gl.tubeGeometry(Gl.curve(stick ++ hook :+ Vec3(-0.34, 0.22, 0.0)), 60, 0.13, 10)
  }

  private def part(geometry: Obj, material: Obj, parent: Obj, x: Double, y: Double, z: Double, size: Double): Obj = {
    val mesh = Gl.mesh(geometry, material)
    val _    = mesh.position.set(x, y, z)
    val _    = mesh.scale.setScalar(size)
    kit.add(mesh, parent, Shadow.Receive)
  }

  private def cap(g: Obj, y: Double, size: Double): Unit = {
    val _ = part(capShape, gold, g, 0.0, y, 0.0, size)
    val _ = part(ring, gold, g, 0.0, y + size * 0.18, 0.0, size)
  }

  // --- one ornament, that hangs from the middle of its group ----------------------------------------

  private def make(ornament: HungOrnament, g: Obj): Unit = {
    val s = ornament.size
    val k = ornament.index
    ornament.kind match {
      case OrnamentKind.Bauble =>
        val mesh = part(ball, baubles(k % baubles.length), g, 0.0, -s * 1.22, 0.0, s)
        mesh.rotation.y = ornament.phase
        mesh.castShadow = true
        cap(g, -s * 0.2, s)
      case OrnamentKind.Drop =>
        val _    = part(dropShape, glass(k % glass.length), g, 0.0, -s * 1.2, 0.0, s)
        val belt = part(ring, gold, g, 0.0, -s * 1.2, 0.0, s * 6.7)
        belt.rotation.x = math.Pi / 2.0
        cap(g, -s * 0.2, s * 0.8)
      case OrnamentKind.CandyCane =>
        val _   = part(caneShape, cane, g, 0.0, -s * 0.75, 0.0, s)
        val bow = kit.greenery.bow(s * 1.3, s * 0.34, -s * 1.15, s * 0.14, 0.0, g, velvet, tails = true)
        bow.scale.z = 0.7
      case OrnamentKind.Gingerbread => gingerbread(g, s)
      case OrnamentKind.Bell =>
        val _ = part(bellShape, gold, g, 0.0, -s * 1.1, 0.0, s)
        val _ = part(dot, gold, g, 0.0, -s * 1.86, 0.0, s * 0.2)
        val _ = kit.greenery.bow(s * 1.5, 0.0, -s * 0.28, s * 0.2, 0.0, g, velvet, tails = true)
      case OrnamentKind.Star =>
        val _ = part(starShape, gold, g, 0.0, -s * 1.1, 0.0, s)
        val _ = part(ring, gold, g, 0.0, s * 0.02, 0.0, s)
      case OrnamentKind.Snowflake => snowflake(g, s)
      case OrnamentKind.Icicle =>
        val mesh = part(icicle, ice, g, 0.0, -s * 1.4, 0.0, s)
        mesh.rotation.x = math.Pi
        val _    = part(dot, gold, g, 0.0, -s * 0.05, 0.0, s * 0.17)
      case OrnamentKind.Bow =>
        val _ = kit.greenery.bow(s * 2.3, 0.0, -s * 0.4, 0.0, 0.0, g, velvet, tails = true)
    }
  }

  private def gingerbread(g: Obj, s: Double): Unit = {
    val body  = kit.group(0.0, -s * 1.35, 0.0, 0.0, g)
    // the head, the belly, the arms and the legs: x, y, width, height, turn
    List(
      (0.0, 0.86, 0.46, 0.46, 0.0),
      (0.0, 0.0, 0.45, 0.62, 0.0),
      (-0.52, 0.2, 0.46, 0.2, -0.45),
      (0.52, 0.2, 0.46, 0.2, 0.45),
      (-0.27, -0.72, 0.22, 0.52, -0.22),
      (0.27, -0.72, 0.22, 0.52, 0.22),
    ).foreach {
      case (x, y, w, h, turn) =>
        val mesh = part(ball, ginger, body, x * s, y * s, 0.0, 1.0)
        val _    = mesh.scale.set(w * s, h * s, 0.17 * s)
        mesh.rotation.z = turn
    }
    List((-0.16, 0.95), (0.16, 0.95)).foreach {
      case (x, y) => val _ = part(dot, icing, body, x * s, y * s, 0.17 * s, 0.055 * s)
    }
    List(0.3, 0.06, -0.18).foreach(y => { val _ = part(dot, red, body, 0.0, y * s, 0.17 * s, 0.07 * s) })
    val mouth = part(smile, icing, body, 0.0, 0.86 * s, 0.165 * s, s)
    mouth.rotation.z = math.Pi * 1.1
    // the icing at the hands and the feet
    List((-0.78, 0.32, -0.45), (0.78, 0.32, 0.45), (-0.36, -1.06, 1.35), (0.36, -1.06, -1.35)).foreach {
      case (x, y, turn) =>
        val line = part(dot, icing, body, x * s, y * s, 0.1 * s, 1.0)
        val _    = line.scale.set(0.04 * s, 0.17 * s, 0.06 * s)
        line.rotation.z = turn
    }
    val _     = part(ring, gold, g, 0.0, -s * 0.04, 0.0, s)
  }

  private def snowflake(g: Obj, s: Double): Unit = {
    val body = kit.group(0.0, -s * 1.1, 0.0, 0.0, g)
    (0 until 3).foreach { k =>
      val arm = kit.box(0.12 * s, 2.1 * s, 0.09 * s, frost, 0.0, 0.0, 0.0, body, Shadow.Receive)
      arm.rotation.z = k.toDouble * math.Pi / 3.0
    }
    (0 until 6).foreach { k =>
      val arm = kit.group(0.0, 0.0, 0.0, 0.0, body)
      arm.rotation.z = k.toDouble * math.Pi / 3.0
      List(-1.0, 1.0).foreach { side =>
        val twig = kit.box(0.09 * s, 0.46 * s, 0.08 * s, frost, side * 0.15 * s, 0.78 * s, 0.0, arm, Shadow.Receive)
        twig.rotation.z = -side * 0.8
      }
    }
  }

  private def hang(tree: Obj): Unit = {
    val hung = OrnamentPlan.all.map { ornament =>
      val g = kit.group(ornament.hook.x, ornament.hook.y, ornament.hook.z, ornament.bearing, tree)
      make(ornament, g)
      (g, ornament)
    }
    // The warm air of the fire moves them a little.
    kit.onFrame { (seconds, _, _) =>
      hung.foreach {
        case (g, ornament) =>
          val lean = if (ornament.kind === OrnamentKind.CandyCane) ChristmasOrnaments.CaneLean else 0.0
          g.rotation.z = lean + math.sin(seconds * ornament.speed + ornament.phase) * ChristmasOrnaments.Swing
      }
    }
  }
}

private[three] object ChristmasOrnaments {

  /** How far an ornament swings, and how far a candy cane leans, in radians. */
  private val Swing: Double    = 0.035
  private val CaneLean: Double = 0.14

  def build(kit: ChristmasKit, tree: Obj): Unit = new ChristmasOrnaments(kit).hang(tree)

  // --- the paint of the baubles --------------------------------------------------------------------
  // The picture goes round the bauble: x is the way round, and y goes from the top to the bottom.

  private type Draw = (Ctx, Double, Double) => Unit

  private def band(g: Ctx, w: Double, y: Double, height: Double, colour: String): Unit = {
    g.fillStyle = colour
    g.fillRect(0.0, y, w, height)
  }

  private def shape(g: Ctx, colour: String, points: List[(Double, Double)]): Unit = {
    g.fillStyle = colour
    g.beginPath()
    points.foreach { case (x, y) => g.lineTo(x, y) }
    g.fill()
  }

  /** A stripe that goes down and to the side. */
  private def slant(g: Ctx, x: Double, width: Double, shift: Double, h: Double): Unit = {
    g.beginPath()
    g.moveTo(x, 0.0)
    g.lineTo(x + width, 0.0)
    g.lineTo(x + width + shift, h)
    g.lineTo(x + shift, h)
    g.fill()
  }

  private def star(g: Ctx, x: Double, y: Double, size: Double, colour: String): Unit =
    shape(
      g,
      colour,
      (0 until 10).toList.map { k =>
        val angle  = k.toDouble * math.Pi / 5.0 - math.Pi / 2.0
        val radius = if (k % 2 === 1) size * 0.42 else size
        (x + math.cos(angle) * radius, y + math.sin(angle) * radius)
      },
    )

  private def line(g: Ctx, x0: Double, y0: Double, x1: Double, y1: Double): Unit = {
    g.beginPath()
    g.moveTo(x0, y0)
    g.lineTo(x1, y1)
    g.stroke()
  }

  private def flake(g: Ctx, x: Double, y: Double, size: Double): Unit = {
    g.strokeStyle = "#fff6e6"
    g.lineWidth = 5.0
    g.lineCap = "round"
    (0 until 6).foreach { k =>
      val angle = k.toDouble * Tau / 6.0 + Tau / 12.0
      val ux    = math.cos(angle)
      val uy    = math.sin(angle)
      line(g, x, y, x + ux * size, y + uy * size)
      for {
        part <- List(0.5, 0.75)
        side <- List(-1.0, 1.0)
      } line(
        g,
        x + ux * size * part,
        y + uy * size * part,
        x + ux * size * part + math.cos(angle + side) * size * 0.28,
        y + uy * size * part + math.sin(angle + side) * size * 0.28,
      )
    }
  }

  private def zigzag(g: Ctx, w: Double, y: Double): Unit = {
    g.strokeStyle = "#e9c46a"
    g.lineWidth = 8.0
    g.beginPath()
    (0 to 24).foreach(i => g.lineTo(i.toDouble * w / 24.0, y + (if (i % 2 === 1) 16.0 else -16.0)))
    g.stroke()
  }

  private def snowflakes(g: Ctx, w: Double, h: Double): Unit = {
    (0 until 5).foreach(i => flake(g, (i.toDouble + 0.5) * w / 5.0, h / 2.0, 40.0))
    List(66.0, 184.0).foreach(y => band(g, w, y, 6.0, "#e9c46a"))
  }

  private def candy(g: Ctx, w: Double, h: Double): Unit = {
    g.fillStyle = "#b3121d"
    // The stripes go on at the other side of the picture, so that the bauble has no seam.
    (-12 until 12).foreach(i => slant(g, i.toDouble * w / 12.0, 21.0, 90.0, h))
  }

  private def nordic(g: Ctx, w: Double, h: Double): Unit = {
    zigzag(g, w, h / 2.0 - 24.0)
    zigzag(g, w, h / 2.0 + 24.0)
    band(g, w, h / 2.0 - 4.0, 8.0, "#fff6e6")
    List(60.0, 192.0).foreach(y => band(g, w, y, 5.0, "#e9c46a"))
  }

  private def night(g: Ctx, w: Double, h: Double): Unit = {
    (0 until 7).foreach { i =>
      star(g, (i.toDouble + 0.5) * w / 7.0, h / 2.0 + (if (i % 2 === 1) -24.0 else 22.0), 20.0, "#f2d488")
    }
    List(58.0, 194.0).foreach(y => band(g, w, y, 5.0, "#dfe9f6"))
  }

  private def diamonds(g: Ctx, w: Double, h: Double): Unit = {
    band(g, w, 92.0, 72.0, "#8e0e16")
    (0 until 9).foreach { i =>
      val x = (i.toDouble + 0.5) * w / 9.0
      val y = h / 2.0
      shape(g, "#fff0cc", List((x, y - 26.0), (x + 18.0, y), (x, y + 26.0), (x - 18.0, y)))
    }
  }

  private def forest(g: Ctx, w: Double, h: Double): Unit = {
    (0 until 6).foreach { i =>
      val x = (i.toDouble + 0.5) * w / 6.0
      (0 until 3).foreach { k =>
        val top  = 78.0 + k.toDouble * 22.0
        val half = 14.0 + k.toDouble * 6.0
        shape(g, "#2c6a44", List((x, top), (x + half, top + 34.0), (x - half, top + 34.0)))
      }
      g.fillStyle = "#6a4428"
      g.fillRect(x - 4.0, 156.0, 8.0, 12.0)
      star(g, x, 74.0, 9.0, "#d9a441")
    }
    band(g, w, h * 0.7, 6.0, "#b3121d")
  }

  /** The colour of the ground and the drawing of each kind of bauble. */
  private val Paints: Vector[(String, Draw)] = Vector(
    ("#a8141e", snowflakes),
    ("#f4ead4", candy),
    ("#1d5a3c", nordic),
    ("#1e3a6e", night),
    ("#d9a441", diamonds),
    ("#eef2f6", forest),
  )
}
