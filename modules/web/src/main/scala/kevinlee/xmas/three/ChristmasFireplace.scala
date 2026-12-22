package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.model.Vec3
import kevinlee.xmas.room.{ChristmasRoom, Firebox, LogPlace, MinorLamps}
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js
import scala.scalajs.js.typedarray.Float32Array

/** The fireplace of the room at the east wall: the chimney breast of stone, the
  * firebox with the logs and the flames, the hearth, the mantel with the garland, the candles, the
  * small trees and the stockings, the wreath over the mantel, the fire tools, 2 lanterns and the
  * log basket.
  */
private[three] object ChristmasFireplace {

  private val HX: Double = ChristmasRoom.HalfWidth
  private val H: Double  = ChristmasRoom.Height

  /** The face of the chimney breast. */
  private val FX: Double = HX - 0.5

  def build(kit: ChristmasKit): Unit = {
    val fp       = kit.group(0.0, 0.0, 0.0)
    val emberTex = embers(kit)
    breast(kit, fp)
    fire(kit, fp, emberTex)
    hearth(kit, fp)
    mantel(kit, fp)
    stockings(kit, fp)
    // The candles light the stone over the mantel.
    kit.quality.minorLamps match {
      case MinorLamps.On =>
        val light = Gl.pointLight("#ffb060", 1.1, 3.2, 1.8)
        val _     = light.position.set(FX - 0.5, 1.75, 0.0)
        val _     = kit.scene.add(light)
      case MinorLamps.Off => ()
    }
    // The wreath on the chimney breast.
    val _        = kit.greenery.wreath(FX - 0.02, 2.02, 0.0, -math.Pi / 2.0, 0.34, 21)
    logBasket(kit)
    logs(kit)
  }

  /** One tongue of flame: its mesh, its material, the height of its bottom, its height and its brightness. */
  final private case class Flame(mesh: Obj, material: Obj, bottom: Double, height: Double, strength: Double)

  /** The picture of embers: dark wood with orange and yellow spots, and black cracks. */
  private def embers(kit: ChristmasKit): Obj =
    kit.ctex(256, 64, Wrap.Repeat) { (g, w, h) =>
      val r = kit.random(91)
      g.fillStyle = "#1a0e08"
      g.fillRect(0.0, 0.0, w, h)
      (0 until 90).foreach { _ =>
        val x      = r.next() * w
        val y      = r.next() * h
        val radius = 4.0 + r.next() * 14.0
        val rgb    = if (r.next() < 0.5) "255,96,16" else "255,170,40"
        CanvasPaint.blob(g, x, y, radius, rgb, 0.55)
      }
      (0 until 40).foreach { _ =>
        g.strokeStyle = "rgba(10,5,2,0.8)"
        g.lineWidth = 1.0 + r.next() * 3.0
        g.beginPath()
        val x = r.next() * w
        g.moveTo(x, 0.0)
        g.lineTo(x + (r.next() - 0.5) * 30.0, h)
        g.stroke()
      }
    }

  /** Field stones that repeat once on each 1.5 metres. */
  private def st(kit: ChristmasKit, w: Double, h: Double): Obj = kit.stone(w / 1.5, h / 1.5)

  /** The chimney breast of stone, and the firebox of dark bricks. The firebox has no ceiling: the
    * breast over the opening is only a lintel, and the walls of the firebox go up behind it, into
    * the chimney (`Firebox`).
    */
  private def breast(kit: ChristmasKit, fp: Obj): Unit = {
    val _      = kit.box(0.5, H, 0.68, st(kit, 0.68, H), HX - 0.25, H / 2.0, -0.84, fp)
    val _      = kit.box(0.5, H, 0.68, st(kit, 0.68, H), HX - 0.25, H / 2.0, 0.84, fp)
    val over   = H - Firebox.Lintel
    val lintel = Firebox.LintelDepth
    val _      = kit.box(lintel, over, 1.0, st(kit, 1.0, over), FX + lintel / 2.0, (H + Firebox.Lintel) / 2.0, 0.0, fp)
    val _      = kit.box(0.5, Firebox.Floor, 1.0, st(kit, 1.0, 0.2), HX - 0.25, Firebox.Floor / 2.0, 0.0, fp)
    // The under side of the lintel is black with soot.
    val under  = Gl.mesh(Gl.planeGeometry(lintel, 1.0), kit.std(0x0d0907, 1.0))
    val _      = under.position.set(FX + lintel / 2.0, Firebox.Lintel - 0.001, 0.0)
    under.rotation.x = math.Pi / 2.0
    val _      = kit.add(under, fp, Shadow.Neither)
    // The firebox and the flue: dark bricks at the back and at the sides.
    flueWall(kit, 0.03, 1.0, 10.0, HX - 0.03, 0.0, fp)
    flueWall(kit, 0.44, 0.03, 4.4, HX - 0.25, -0.485, fp)
    flueWall(kit, 0.44, 0.03, 4.4, HX - 0.25, 0.485, fp)
    // The hearth slab.
    val _      = kit.box(0.5, 0.1, 2.5, st(kit, 2.5, 0.5), FX - 0.25, 0.05, 0.0, fp)
  }

  /** The rows of bricks of a wall of the firebox, from its floor to the top of the flue. */
  private val FlueRows: Int = 30

  /** A wall of the firebox, `w` by `d`, that goes up into the chimney, with its middle at (`x`,
    * `z`): dark bricks, `bricks` of them across the wall, and the soot makes them black on the way
    * up. Each point of the wall has the part of the light that the soot lets the bricks give back
    * (`Firebox.soot`), so the top of the wall is black in each light.
    */
  private def flueWall(kit: ChristmasKit, w: Double, d: Double, bricks: Double, x: Double, z: Double, fp: Obj): Unit = {
    val height   = Firebox.Top - Firebox.Floor
    val middle   = (Firebox.Top + Firebox.Floor) / 2.0
    val geometry = Gl.boxGeometry(w, height, d, FlueRows)
    val points   = geometry.attributes.position
    val clean    =
      (0 until points.count.asInstanceOf[Int]).toList.flatMap { index => // scalafix:ok DisableSyntax.asInstanceOf
        val y    = points.getY(index).asInstanceOf[Double] // scalafix:ok DisableSyntax.asInstanceOf
        val part = 1.0 - Firebox.soot(middle + y)
        List(part, part, part)
      }
    val _        = geometry.setAttribute("color", Gl.floatAttribute(Gl.floats(clean), 3))
    // The picture of the bricks has 4 bricks across and 8 rows.
    val picture  = kit.tiled(kit.darkBrickTexture, bricks / 4.0, FlueRows.toDouble / 8.0)
    val material = kit.stdWith(0xffffff, 0.95, 0.0, js.Dynamic.literal(map = picture, vertexColors = true))
    val mesh     = Gl.mesh(geometry, material)
    val _        = mesh.position.set(x, middle, z)
    val _        = kit.add(mesh, fp, Shadow.Receive)
  }

  /** The grate, the logs with their embers, the flames in 3 rows, the sparks and the glow of the fire.
    * The flames, the sparks, the embers and the glow follow the strength of the fire.
    */
  private def fire(kit: ChristmasKit, fp: Obj, emberTex: Obj): Unit = {
    (0 until 6).foreach { i =>
      val _ = kit.box(0.3, 0.02, 0.015, kit.black, HX - 0.27, 0.2, -0.3 + i.toDouble * 0.12, fp)
    }
    List(-0.34, 0.34).foreach { z =>
      val _ = kit.box(0.3, 0.08, 0.02, kit.black, HX - 0.27, 0.16, z, fp)
    }
    val logMat     = Gl.standard(
      js.Dynamic
        .literal(
          color = 0x2a1a10,
          roughness = 1.0,
          emissive = 0xffffff,
          emissiveMap = emberTex,
          emissiveIntensity = 1.5,
        )
    )
    List((-0.12, 0.25, 0.2, 0.055), (0.1, 0.25, -0.15, 0.06), (0.0, 0.34, 0.5, 0.05)).foreach {
      case (z, y, turn, radius) =>
        val m = kit.cyl(radius, radius * 1.1, 0.62, logMat, HX - 0.27 + turn * 0.08, y, z, fp, 10)
        m.rotation.x = math.Pi / 2.0
        m.rotation.z = turn
    }
    // 9 flames in 3 rows: the back flames are taller, and the front ones are small
    val fr         = kit.random(1207)
    val flames     = List((0.1, 0.66, 0.4, 0.95), (0.19, 0.52, 0.36, 1.2), (0.3, 0.36, 0.3, 1.0)).zipWithIndex.flatMap {
      case ((back, height, width, strength), row) =>
        (0 until 3).toList.map { i =>
          val z      = (i - 1).toDouble * 0.2 + (fr.next() - 0.5) * 0.1
          val h      = height * (0.8 + fr.next() * 0.4)
          val w      = width * (0.85 + fr.next() * 0.4)
          val x      = HX - back - fr.next() * 0.04
          val seed   = fr.next() * 50.0
          val bottom = 0.2 + row.toDouble * 0.015
          val turn   = -math.Pi / 2.0 + (fr.next() - 0.5) * 0.9
          val mesh   = flame(fp, w, h, x, bottom + h / 2.0, z, seed, turn, strength)
          Flame(mesh, mesh.material, bottom, h, strength)
        }
    }
    // the bed of embers under the grate
    val bedMat     = Gl.standard(
      js.Dynamic
        .literal(
          color = 0x140a06,
          roughness = 1.0,
          emissive = 0xffffff,
          emissiveMap = emberTex,
          emissiveIntensity = 2.2
        )
    )
    val bed        = Gl.mesh(Gl.planeGeometry(0.34, 0.78), bedMat)
    bed.rotation.x = -math.Pi / 2.0
    val _          = bed.position.set(HX - 0.27, 0.142, 0.0)
    val _          = fp.add(bed)
    val sparkMat   = sparks(kit, fp)
    val fireGlow   = kit.glow(0xff7a28, 1.5, HX - 0.34, 0.42, 0.0, fp, 0.5)
    // a soft warm light on the hearth and on the floor in front of the fire
    val hearthGlow = kit.glow(0xff7a28, 2.3, HX - 0.5, 0.5, 0.0, fp, 0.3)
    kit.onFrame { (seconds, _, look) =>
      val fov   = kit.camera.fov.asInstanceOf[Double] // scalafix:ok DisableSyntax.asInstanceOf
      flames.foreach { flame =>
        flame.material.uniforms.uTime.value = seconds
        flame.material.uniforms.uK.value = flame.strength
      }
      sparkMat.uniforms.uTime.value = seconds
      sparkMat.uniforms.uScale.value = kit.pixelHeight / (2.0 * math.tan(math.toRadians(fov / 2.0)))
      sparkMat.uniforms.uK.value = look.fire
      // the embers glow more and less, slowly
      val pulse = 0.8 + 0.2 * math.sin(seconds * 2.3) * math.sin(seconds * 1.3) + 0.12 * math.sin(seconds * 6.1)
      bedMat.emissiveIntensity = 2.4 * pulse * look.fire
      logMat.emissiveIntensity = 1.9 * pulse
      fireGlow.material.opacity = (0.22 + 0.06 * math.sin(seconds * 9.0)) * look.fire
      hearthGlow.material.opacity = (HearthGlow + 0.05 * math.sin(seconds * 7.3)) * look.fire
    }
  }

  /** The strength of the warm light on the hearth in front of the fire. */
  private val HearthGlow: Double = 0.2

  /** The number of sparks. */
  private val SparkCount: Int = 90

  /** The sparks of the fire, as points. Each spark has its start place in the embers and 4 random
    * numbers: its start time, its speed, its turn and its kind. It gives the material of the points.
    */
  private def sparks(kit: ChristmasKit, fp: Obj): Obj = {
    val r        = kit.random(77)
    val starts   = new Float32Array(SparkCount * 3)
    val seeds    = new Float32Array(SparkCount * 4)
    (0 until SparkCount).foreach { i =>
      starts(i * 3) = (HX - 0.2 - r.next() * 0.16).toFloat
      starts(i * 3 + 1) = (0.2 + r.next() * 0.12).toFloat
      starts(i * 3 + 2) = ((r.next() - 0.5) * 0.56).toFloat
      seeds(i * 4) = r.next().toFloat
      seeds(i * 4 + 1) = (0.35 + r.next() * 0.5).toFloat
      seeds(i * 4 + 2) = (r.next() * 6.283).toFloat
      seeds(i * 4 + 3) = r.next().toFloat
    }
    val geometry = Gl.bufferGeometry()
    val _        = geometry.setAttribute("position", Gl.floatAttribute(starts, 3))
    val _        = geometry.setAttribute("aSeed", Gl.floatAttribute(seeds, 4))
    val material = Gl.shader(
      js.Dynamic
        .literal(
          uniforms = js
            .Dynamic
            .literal(
              uTime = js.Dynamic.literal(value = 0.0),
              uScale = js.Dynamic.literal(value = 600.0),
              uK = js.Dynamic.literal(value = 1.0),
            ),
          vertexShader = ChristmasShaders.SparkVertex,
          fragmentShader = ChristmasShaders.Spark,
          blending = Gl.AdditiveBlending,
          depthWrite = false,
          transparent = true,
        )
    )
    val points   = Gl.points(geometry, material)
    points.frustumCulled = false
    val _        = fp.add(points)
    material
  }

  /** One tongue of flame of `w` by `h` with its middle at a place in `fp`, turned by `ry`. `strength`
    * is its brightness. It gives its mesh.
    */
  private def flame(
    fp: Obj,
    w: Double,
    h: Double,
    x: Double,
    y: Double,
    z: Double,
    seed: Double,
    ry: Double,
    strength: Double,
  ): Obj = {
    val mat = Gl.shader(
      js.Dynamic
        .literal(
          uniforms = js
            .Dynamic
            .literal(
              uTime = js.Dynamic.literal(value = 0.0),
              uSeed = js.Dynamic.literal(value = seed),
              uK = js.Dynamic.literal(value = strength),
            ),
          vertexShader = ChristmasShaders.FlameVertex,
          fragmentShader = ChristmasShaders.Flame,
          blending = Gl.AdditiveBlending,
          depthWrite = false,
          transparent = true,
          side = Gl.DoubleSide,
        )
    )
    val m   = Gl.mesh(Gl.planeGeometry(w, h), mat)
    val _   = m.position.set(x, y, z)
    m.rotation.y = ry
    val _   = fp.add(m)
    m
  }

  /** The fire tools and 2 lanterns on the hearth. */
  private def hearth(kit: ChristmasKit, fp: Obj): Unit = {
    (0 until 3).foreach { i =>
      val _ = kit.cyl(0.008, 0.008, 0.7, kit.black, FX - 0.12, 0.45, 0.78 + i.toDouble * 0.05, fp, 6)
    }
    val _ = kit.box(0.1, 0.04, 0.2, kit.black, FX - 0.12, 0.12, 0.83, fp)
    val _ = lantern(kit, FX - 0.2, 0.1, -0.95, 1.25)
    val _ = lantern(kit, FX - 0.72, 0.0, -1.25, 1.7)
  }

  /** A lantern with a candle in the room, `s` times the size of the design lantern. */
  private def lantern(kit: ChristmasKit, x: Double, y: Double, z: Double, s: Double): Obj = {
    val g    = kit.group(x, y, z)
    val _    = kit.box(0.2 * s, 0.03 * s, 0.2 * s, kit.black, 0.0, 0.015 * s, 0.0, g)
    val _    = kit.box(0.2 * s, 0.03 * s, 0.2 * s, kit.black, 0.0, 0.36 * s, 0.0, g)
    List((-1.0, -1.0), (1.0, -1.0), (-1.0, 1.0), (1.0, 1.0)).foreach {
      case (qx, qz) =>
        val _ = kit.box(0.016 * s, 0.34 * s, 0.016 * s, kit.black, qx * 0.09 * s, 0.19 * s, qz * 0.09 * s, g)
    }
    val top  = Gl.mesh(Gl.coneGeometry(0.15 * s, 0.1 * s, 4), kit.black)
    top.position.y = 0.42 * s
    top.rotation.y = math.Pi / 4.0
    val _    = kit.add(top, g)
    val ring = Gl.mesh(Gl.torusGeometry(0.05 * s, 0.006 * s, 6, 14), kit.black)
    ring.position.y = 0.5 * s
    val _    = g.add(ring)
    val _    = kit.cyl(
      0.04 * s,
      0.04 * s,
      0.14 * s,
      kit.stdWith(0xf4ecd8, 0.6, 0.0, js.Dynamic.literal(emissive = 0xffb060, emissiveIntensity = 0.5)),
      0.0,
      0.1 * s,
      0.0,
      g,
      12,
    )
    val _    = kit.glow(0xffb050, 0.3 * s, 0.0, 0.21 * s, 0.0, g, 0.9)
    g
  }

  /** The mantel, its garland, the candles, 3 small wooden trees and the brass balls on them. */
  private def mantel(kit: ChristmasKit, fp: Obj): Unit = {
    val _   = kit.box(0.34, 0.12, 2.56, kit.wood(ChristmasWood.Beam, true, 2.0), FX - 0.12, 1.3, 0.0, fp)
    List(-1.05, 1.05).foreach { z =>
      val _ = kit.box(0.2, 0.2, 0.14, kit.wood(ChristmasWood.Beam, false), FX - 0.08, 1.15, z, fp)
    }
    // The garland on the mantel hangs down a little at each end.
    val x   = FX - 0.2
    val pts =
      List(Vec3(x, 0.98, -1.34), Vec3(x, 1.25, -1.3)) ++
        (0 to 8).map(i => Vec3(x - 0.03, 1.4, -1.2 + i.toDouble * 0.3)) ++
        List(Vec3(x, 1.25, 1.3), Vec3(x, 0.98, 1.34))
    kit.greenery.garland(pts, 0.1, 77)
    // The candles and the small things on the mantel.
    val wax = kit.stdWith(0xf6eedc, 0.7, 0.0, js.Dynamic.literal(emissive = 0xffb060, emissiveIntensity = 0.18))
    List((-0.92, 0.2), (-0.8, 0.28), (-0.68, 0.16), (0.62, 0.24), (0.76, 0.16), (0.9, 0.3)).foreach {
      case (z, h) =>
        val _ = kit.cyl(0.028, 0.028, h, wax, FX - 0.1, 1.36 + h / 2.0, z, fp, 12)
        val _ = kit.greenery.fairy(List(FX - 0.1, 1.39 + h, z), 0.11, fp, 0xffb45a, 1.2)
    }
    List((-0.38, 0.3), (-0.2, 0.2), (0.3, 0.26)).foreach {
      case (z, h) =>
        val m = Gl.mesh(Gl.coneGeometry(h * 0.32, h, 12), kit.std(0x2f5a3c, 0.8))
        val _ = m.position.set(FX - 0.1, 1.38 + h / 2.0, z)
        val _ = kit.add(m, fp)
        val _ = kit.sph(0.016, kit.brass, FX - 0.1, 1.39 + h, z, fp)
    }
  }

  /** The 4 stockings that hang under the mantel. */
  private def stockings(kit: ChristmasKit, fp: Obj): Unit = {
    val sockShape = Gl.shape()
    val _         = sockShape.moveTo(-0.065, 0.2)
    val _         = sockShape.lineTo(0.065, 0.2)
    val _         = sockShape.lineTo(0.07, -0.08)
    val _         = sockShape.quadraticCurveTo(0.2, -0.1, 0.2, -0.17)
    val _         = sockShape.quadraticCurveTo(0.2, -0.25, 0.08, -0.25)
    val _         = sockShape.lineTo(-0.02, -0.25)
    val _         = sockShape.quadraticCurveTo(-0.085, -0.24, -0.075, -0.14)
    val _         = sockShape.lineTo(-0.065, 0.2)
    val sockGeo   = Gl.extrudeGeometry(
      sockShape,
      js.Dynamic
        .literal(
          depth = 0.04,
          bevelEnabled = true,
          bevelThickness = 0.012,
          bevelSize = 0.012,
          bevelSegments = 2,
        ),
    )
    val cuff      = kit.std(0xf6f0e2, 1.0)
    // Each stocking is a tartan or a plain colour. The 2 stockings in the middle hang at the sides of
    // the opening of the firebox, so that they do not hide the flames in the view at the fireplace.
    List(
      (-0.78, Cloth.tartan(Plaid.Red)),
      (-0.52, Cloth.plain(0x2c5a3c)),
      (0.52, Cloth.plain(0xa8141e)),
      (0.78, Cloth.tartan(Plaid.Green)),
    ).zipWithIndex.foreach {
      case ((z, cloth), i) =>
        val g   = kit.group(FX - 0.31, 0.98, z, -math.Pi / 2.0, fp)
        g.rotation.z = if (i % 2 === 1) 0.05 else -0.04
        val mat = cloth match {
          case Cloth.Tartan(plaid) => kit.fabric(kit.plaid(plaid), 5.0, 5.0)
          case Cloth.Plain(colour) => kit.std(colour, 0.95)
        }
        val _   = kit.add(Gl.mesh(sockGeo, mat), g)
        val _   = kit.rbox(0.16, 0.085, 0.075, 0.02, cuff, 0.0, 0.21, 0.02, g)
        val _   = kit.box(0.012, 0.09, 0.012, cuff, -0.05, 0.28, 0.02, g)
    }
  }

  /** The woven basket next to the hearth. Its logs are [[logs]]. */
  private def logBasket(kit: ChristmasKit): Unit = {
    val g     = kit.group(LogPlace.Basket.x, LogPlace.Basket.y, LogPlace.Basket.z)
    val weave = kit.ctex(128, 64, Wrap.Repeat) { (gg, w, h) =>
      gg.fillStyle = "#8a643a"
      gg.fillRect(0.0, 0.0, w, h)
      (0 until 8).foreach { y =>
        (0 until 16).foreach { x =>
          gg.fillStyle = if ((x + y) % 2 === 1) "#a67c48" else "#6a4a28"
          gg.fillRect(x.toDouble * 8.0, y.toDouble * 8.0 + 1.0, 7.0, 6.0)
        }
      }
    }
    val m     = Gl.mesh(
      Gl.cylinderGeometry(0.3, 0.24, 0.36, 20, open = true),
      kit.stdWith(0xffffff, 0.9, 0.0, js.Dynamic.literal(map = kit.tiled(weave, 6.0, 2.0), side = Gl.DoubleSide)),
    )
    m.position.y = 0.18
    val _     = kit.add(m, g)
    val _     = kit.cyl(0.24, 0.24, 0.02, kit.std(0x6a4a28, 0.9), 0.0, 0.02, 0.0, g, 20)
  }

  /** The 5 logs in the basket, with their light cut ends. */
  private def logs(kit: ChristmasKit): Unit = {
    val bark = kit.wood(ChristmasWood.Dark, false)
    val cut  = kit.std(0xd9b888, 0.8)
    LogPlace.inBasket.foreach { pose =>
      val group = kit.group(pose.position.x, pose.position.y, pose.position.z, pose.turn)
      val body  = Gl.mesh(Gl.cylinderGeometry(0.06, 0.06, 0.5, 10), bark)
      body.rotation.z = math.Pi / 2.0
      val _     = kit.add(body, group)
      List(-1.0, 1.0).foreach { side =>
        val end = Gl.mesh(Gl.cylinderGeometry(0.056, 0.056, 0.005, 10), cut)
        val _   = end.position.set(side * 0.251, 0.0, 0.0)
        end.rotation.z = math.Pi / 2.0
        val _   = kit.add(end, group, Shadow.Receive)
      }
    }
  }
}

/** The cloth of a stocking: a tartan, or a plain colour. */
private enum Cloth {
  case Tartan(plaid: Plaid)
  case Plain(colour: Int)
}

private object Cloth {
  def tartan(plaid: Plaid): Cloth = Cloth.Tartan(plaid)
  def plain(colour: Int): Cloth   = Cloth.Plain(colour)
}
