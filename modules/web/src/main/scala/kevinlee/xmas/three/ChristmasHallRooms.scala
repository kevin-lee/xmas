package kevinlee.xmas.three

import kevinlee.xmas.model.Vec3
import kevinlee.xmas.three.ChristmasHallKit.*
import kevinlee.xmas.three.ChristmasPaint.Paper

import scala.scalajs.js

/** The east side and the side hallway of the hall of the room: the other room with
  * double doors, the tall clock, the narrow table with a small lit tree, the side hallway to the
  * bathroom, and the stairs.
  */
private[three] object ChristmasHallRooms {

  /** The long wall of another room on the east side, before the stairs. The glass of its double
    * doors is lit, so the room looks like a room in use.
    */
  def buildOtherRoom(kit: ChristmasKit): Unit = {
    val x       = HX - 0.02
    val dWid    = 1.6
    val dTop    = 2.2
    val walnut  = kit.wood(ChristmasWood.Walnut, false)
    val walnutV = kit.wood(ChristmasWood.Walnut, true)
    val white   = kit.white
    val brass   = kit.brass
    val black   = kit.black
    List(RZ - dWid / 2.0 - 0.05, RZ + dWid / 2.0 + 0.05).foreach { z =>
      val _ = kit.box(0.05, dTop + 0.05, 0.1, white, x, (dTop + 0.05) / 2.0, z)
    }
    val _       = kit.box(0.05, 0.12, dWid + 0.2, white, x, dTop + 0.06, RZ)
    val glass   = Gl.standard(
      js.Dynamic.literal(color = 0xfff2d8, roughness = 0.6, emissive = 0xffc070, emissiveIntensity = 0.85)
    )
    List(-1.0, 1.0).foreach { s =>
      val zc = RZ + s * dWid / 4.0
      val _  = kit.box(0.04, dTop - 0.04, dWid / 2.0 - 0.01, white, x - 0.005, dTop / 2.0, zc)
      val _  = kit.box(0.012, 1.5, 0.56, glass, x - 0.03, 1.28, zc, kit.scene, Shadow.Neither)
      val _  = kit.box(0.016, 1.5, 0.03, white, x - 0.035, 1.28, zc, kit.scene, Shadow.Neither)
      List(0.92, 1.28, 1.64).foreach { y =>
        val _ = kit.box(0.016, 0.03, 0.56, white, x - 0.035, y, zc, kit.scene, Shadow.Neither)
      }
      val _  = kit.sph(0.028, brass, x - 0.06, 1.0, RZ + s * 0.07)
    }
    val _       = kit.glow(0xffb860, 2.4, x - 0.25, 1.3, RZ, kit.scene, 0.16)

    // garland over the doors, and a lamp on each side
    val swag = (0 to 8).toList.map { i =>
      Vec3(
        x - 0.07,
        dTop + 0.24 - math.abs(math.sin(i.toDouble / 8.0 * math.Pi * 2.0)) * 0.13,
        RZ - 1.0 + i.toDouble * 0.25
      )
    }
    kit.greenery.garland(swag, 0.085, 57)
    List(-1.0, 0.0, 1.0).foreach { dz =>
      val _ = kit.greenery.bow(0.18, x - 0.14, dTop + 0.22, RZ + dz, -math.Pi / 2.0)
    }
    sconce(kit, HX - 0.03, 1.85, RZ - 1.35, -1.0, 0.0)
    sconce(kit, HX - 0.03, 1.85, RZ + 1.35, -1.0, 0.0)

    clock(kit, walnut, walnutV, brass, black)
    table(kit, dWid, walnutV, brass)
  }

  /** A tall clock between the living room and the doors. Its pendulum moves. */
  private def clock(kit: ChristmasKit, walnut: Gl.Obj, walnutV: Gl.Obj, brass: Gl.Obj, black: Gl.Obj): Unit = {
    val cz   = Z0 + 0.8
    val cx   = HX - 0.17
    val _    = kit.box(0.3, 0.3, 0.52, walnut, cx, 0.15, cz)
    val _    = kit.box(0.26, 1.2, 0.42, walnutV, cx + 0.02, 0.9, cz)
    val _    = kit.box(0.3, 0.5, 0.52, walnut, cx, 1.75, cz)
    val _    = kit.box(0.34, 0.06, 0.58, walnut, cx, 2.03, cz)
    val face = kit.cyl(
      0.17,
      0.17,
      0.012,
      kit.stdWith(0xf6eedc, 0.5, 0.0, js.Dynamic.literal(emissive = 0xffe2b0, emissiveIntensity = 0.25)),
      cx - 0.155,
      1.77,
      cz,
      kit.scene,
      28,
    )
    face.rotation.z = math.Pi / 2.0
    val h1   = kit.box(0.006, 0.11, 0.012, black, cx - 0.164, 1.81, cz + 0.02, kit.scene, Shadow.Neither)
    h1.rotation.x = -0.5
    val h2   = kit.box(0.006, 0.14, 0.01, black, cx - 0.164, 1.8, cz - 0.045, kit.scene, Shadow.Neither)
    h2.rotation.x = 0.9
    val _    = kit.box(
      0.01,
      0.92,
      0.22,
      kit.stdWith(0x1a1410, 0.2, 0.3, js.Dynamic.literal(envMap = kit.environment, envMapIntensity = 0.5)),
      cx - 0.112,
      0.92,
      cz,
      kit.scene,
      Shadow.Neither,
    )
    val pend = kit.group(cx - 0.125, 1.32, cz)
    val _    = kit.box(0.006, 0.62, 0.012, brass, 0.0, -0.31, 0.0, pend, Shadow.Neither)
    val bob  = kit.cyl(0.055, 0.055, 0.01, brass, 0.0, -0.64, 0.0, pend, 20)
    bob.rotation.z = math.Pi / 2.0
    kit.onFrame((seconds, _, _) => pend.rotation.x = math.sin(seconds * math.Pi) * 0.1)
  }

  /** A narrow table with a small lit tree, and a picture, between the doors and the stairs. */
  private def table(kit: ChristmasKit, dWid: Double, walnutV: Gl.Obj, brass: Gl.Obj): Unit = {
    val tz     = (RZ + dWid / 2.0 + VZ) / 2.0 + 0.25
    val _      = kit.box(0.3, 0.035, 0.9, walnutV, HX - 0.17, 0.78, tz)
    List(-0.4, 0.4).foreach { dz =>
      val _ = kit.box(0.03, 0.77, 0.03, walnutV, HX - 0.05, 0.385, tz + dz)
      val _ = kit.box(0.03, 0.77, 0.03, walnutV, HX - 0.29, 0.385, tz + dz)
    }
    val _      = kit.cyl(0.06, 0.05, 0.09, kit.std(0xa8443c, 0.8), HX - 0.17, 0.84, tz - 0.18, kit.scene, 12)
    val _      = cone(kit, 0.15, 0.46, 12, kit.std(0x2f5a3c, 0.85), HX - 0.17, 1.11, tz - 0.18)
    val lights = (0 until 16).toList.flatMap { i =>
      val k   = i.toDouble / 16.0
      val a   = i.toDouble * 2.4
      val rad = 0.14 * (1.0 - k) + 0.01
      List(HX - 0.17 + math.cos(a) * rad, 0.9 + k * 0.42, tz - 0.18 + math.sin(a) * rad)
    }
    val _      = kit.greenery.fairy(lights, 0.07, kit.scene)
    val _      = kit.sph(0.02, brass, HX - 0.17, 1.35, tz - 0.18)
    val _    = kit.rbox(0.16, 0.2, 0.16, 0.03, kit.paper(Paper.Stars, "#f2e8d6", "#d9a441"), HX - 0.17, 0.9, tz + 0.25)
    val _    = kit.box(0.03, 0.62, 0.86, kit.wood(ChristmasWood.Dark, false), HX - 0.015, 1.75, tz)
    val snow = kit.ctex(192, 128, Wrap.Clamp) { (g, w, h) =>
      val r   = kit.random(77)
      val sky = g.createLinearGradient(0.0, 0.0, 0.0, h)
      sky.addColorStop(0.0, "#2a3a5c")
      sky.addColorStop(1.0, "#8fa6c8")
      g.fillStyle = sky
      g.fillRect(0.0, 0.0, w, h)
      g.fillStyle = "#f4f6fa"
      g.beginPath()
      g.moveTo(0.0, h)
      Iterator.iterate(0.0)(_ + 8.0).takeWhile(_ <= w).foreach { xx =>
        g.lineTo(xx, h * 0.68 - math.sin(xx * 0.03) * 10.0)
      }
      g.lineTo(w, h)
      g.fill()
      (0 until 9).foreach { _ =>
        val tx = r.next() * w
        val ty = h * (0.66 + r.next() * 0.2)
        val th = 24.0 + r.next() * 40.0
        g.fillStyle = if (r.next() < 0.5) "#274a36" else "#35604a"
        g.beginPath()
        g.moveTo(tx - th * 0.3, ty)
        g.lineTo(tx, ty - th)
        g.lineTo(tx + th * 0.3, ty)
        g.fill()
      }
    }
    val _    = kit.box(
      0.01,
      0.54,
      0.78,
      kit.stdWith(0xffffff, 0.7, 0.0, js.Dynamic.literal(map = snow)),
      HX - 0.035,
      1.75,
      tz,
      kit.scene,
      Shadow.Neither,
    )
  }

  /** The side hallway to the bathroom, in the west wall before the kitchen. */
  def buildSideHallway(kit: ChristmasKit): Unit = {
    val len   = -HX - 0.2 - BX
    val xc    = (BX - HX - 0.2) / 2.0
    val zc    = (BZ0 + BZ1) / 2.0
    val wd    = BZ1 - BZ0
    val white = kit.white
    val _     = rug(
      kit,
      -HX - BX,
      wd,
      kit.stdWith(
        0xffffff,
        0.66,
        0.0,
        js.Dynamic.literal(map = kit.tiled(kit.plankTexture, 2.2, 0.4, 0.3, 0.2, math.Pi / 2.0)),
      ),
      (BX - HX) / 2.0,
      0.001,
      zc,
    )
    val _     = kit.box(len, H, 0.1, plaster(kit, len, H), xc, H / 2.0, BZ0 - 0.05)
    val _     = kit.box(len, H, 0.1, plaster(kit, len, H), xc, H / 2.0, BZ1 + 0.05)
    val _     = kit.box(0.1, H, wd + 0.2, plaster(kit, wd, H), BX - 0.05, H / 2.0, zc)
    val _     = kit.box(len + 0.2, 0.12, wd + 0.2, kit.std(0xe9dfca, 0.95), xc, H + 0.06, zc)
    // white trim round the opening
    List(BZ0 - 0.05, BZ1 + 0.05).foreach { z =>
      val _ = kit.box(0.04, BH + 0.05, 0.12, white, -HX + 0.02, (BH + 0.05) / 2.0, z)
    }
    val _     = kit.box(0.04, 0.12, wd + 0.22, white, -HX + 0.02, BH + 0.06, zc)
    // the bathroom door at the end: its glass shows that the light is on
    List(zc - 0.47, zc + 0.47).foreach { z =>
      val _ = kit.box(0.05, 2.14, 0.09, white, BX + 0.025, 1.07, z)
    }
    val _     = kit.box(0.05, 0.1, 1.03, white, BX + 0.025, 2.14, zc)
    val _     = kit.box(0.04, 2.06, 0.85, kit.std(0xf4ecdc, 0.5), BX + 0.03, 1.03, zc)
    val glass = Gl.standard(
      js.Dynamic.literal(color = 0xfff2d8, roughness = 0.6, emissive = 0xffc880, emissiveIntensity = 1.1)
    )
    val _     = kit.box(0.012, 0.85, 0.55, glass, BX + 0.052, 1.45, zc, kit.scene, Shadow.Neither)
    List(1.3, 1.6).foreach { y =>
      val _ = kit.box(0.016, 0.03, 0.55, white, BX + 0.056, y, zc, kit.scene, Shadow.Neither)
    }
    val _     = kit.sph(0.03, kit.brass, BX + 0.075, 1.0, zc + 0.33)
    // on the south wall: a lamp and a picture. On the floor: a short rug
    sconce(kit, -HX - 0.75, 1.85, BZ1 - 0.02, 0.0, -1.0)
    val tex   = kit.ctex(128, 128, Wrap.Clamp) { (g, w, h) =>
      g.fillStyle = "#f2ead8"
      g.fillRect(0.0, 0.0, w, h)
      g.fillStyle = "#2f5a3c"
      g.beginPath()
      g.moveTo(64.0, 18.0)
      g.lineTo(96.0, 96.0)
      g.lineTo(32.0, 96.0)
      g.fill()
      g.fillStyle = "#5a3420"
      g.fillRect(58.0, 96.0, 12.0, 14.0)
      g.fillStyle = "#b3121d"
      List((52.0, 60.0), (72.0, 76.0), (60.0, 84.0), (70.0, 50.0)).foreach {
        case (px, py) =>
          g.beginPath()
          g.arc(px, py, 4.0, 0.0, 6.283)
          g.fill()
      }
    }
    val _     = kit.box(0.5, 0.5, 0.03, kit.wood(ChristmasWood.Dark, false), -HX - 1.65, 1.6, BZ1 - 0.015)
    val _     = kit.box(
      0.42,
      0.42,
      0.01,
      kit.stdWith(0xffffff, 0.7, 0.0, js.Dynamic.literal(map = tex)),
      -HX - 1.65,
      1.6,
      BZ1 - 0.035,
      kit.scene,
      Shadow.Neither,
    )
    val _     = kit.box(
      1.6,
      0.012,
      0.7,
      kit.fabric(kit.plaid(Plaid.Navy), 3.0, 1.4),
      -HX - 1.2,
      0.007,
      zc,
      kit.scene,
      Shadow.Receive
    )
    kit.addMinorLamp(-HX - 0.9, 1.9, zc, 1.8, 4.5)
  }

  /** The stairs along the east wall, with a handrail, balusters, a garland with bows, and 3 pictures
    * on the wall that go up with the stairs.
    */
  def buildStairs(kit: ChristmasKit): Unit = {
    val n      = 14
    val run    = 0.25
    val rise   = 0.2
    val sx     = (VX + HX) / 2.0 + 0.03
    val sw     = HX - VX - 0.06
    val rx     = VX + 0.05
    val white  = kit.white
    val oak    = kit.wood(ChristmasWood.Oak, false)
    val carpet = kit.std(0x8e1a20, 1.0)
    (0 until n).foreach { i =>
      val z0 = VZ + i.toDouble * run
      val h  = (i + 1).toDouble * rise
      val _  = kit.box(sw, h, run, white, sx, h / 2.0, z0 + run / 2.0)
      val _  = kit.box(sw + 0.03, 0.035, run + 0.04, oak, sx - 0.01, h + 0.0175, z0 + run / 2.0 - 0.01)
      val _  = kit.box(0.58, 0.012, run + 0.04, carpet, sx, h + 0.041, z0 + run / 2.0 - 0.01, kit.scene, Shadow.Receive)
      val _  = kit.box(0.58, rise, 0.012, carpet, sx, h - rise / 2.0, z0 - 0.006, kit.scene, Shadow.Receive)
    }
    val total  = n.toDouble * run
    val _ = kit.box(sw, n.toDouble * rise, Z1 - VZ - total, white, sx, n.toDouble * rise / 2.0, (VZ + total + Z1) / 2.0)

    // handrail, balusters, newel post
    val slope                    = rise / run
    def railY(z: Double): Double = rise + 0.95 + (z - VZ) * slope
    val len                      = math.hypot(total, n.toDouble * rise)
    val rail                     =
      kit.box(0.07, 0.06, len, kit.wood(ChristmasWood.Walnut, false), rx, railY(VZ + total / 2.0), VZ + total / 2.0)
    rail.rotation.x = -math.atan2(rise, run)
    (0 until n).foreach { i =>
      List(0.06, 0.185).foreach { d =>
        val z  = VZ + i.toDouble * run + d
        val y0 = (i + 1).toDouble * rise
        val y1 = railY(z) - 0.03
        val _  = kit.box(0.028, y1 - y0, 0.028, white, rx, (y0 + y1) / 2.0, z)
      }
    }
    val _                        = kit.box(0.12, 1.32, 0.12, kit.wood(ChristmasWood.Walnut, true), rx, 0.66, VZ - 0.1)
    val _                        = kit.sph(0.075, kit.wood(ChristmasWood.Walnut, false), rx, 1.38, VZ - 0.1)

    // garland in swags on the handrail, with bows
    val swag = (0 to 16).toList.map { k =>
      val z = VZ - 0.08 + k.toDouble * total / 16.0
      Vec3(rx - 0.05, railY(z) + 0.07 - math.abs(math.sin(k.toDouble / 16.0 * math.Pi * 4.0)) * 0.16, z)
    }
    kit.greenery.garland(swag, 0.09, 133)
    (0 to 4).foreach { k =>
      val z = VZ - 0.08 + k.toDouble * total / 4.0
      val _ = kit.greenery.bow(0.2, rx - 0.12, railY(z) + 0.06, z, -math.Pi / 2.0)
    }

    // pictures on the wall that go up with the stairs
    val grounds = Vector("#c9d6e6", "#e6d2b0", "#b9c8b4")
    List((VZ + 0.8, 3), (VZ + 1.8, 8), (VZ + 2.75, 13)).zipWithIndex.foreach {
      case ((pz, seed), i) =>
        val tex = kit.ctex(128, 128, Wrap.Clamp) { (g, w, h) =>
          val r = kit.random(seed)
          g.fillStyle = grounds(i)
          g.fillRect(0.0, 0.0, w, h)
          g.fillStyle = "#f6f8fb"
          g.fillRect(0.0, h * 0.66, w, h)
          (0 until 6).foreach { _ =>
            val x = r.next() * w
            val t = 20.0 + r.next() * 40.0
            g.fillStyle = "#2f5a3c"
            g.beginPath()
            g.moveTo(x - t * 0.3, h * 0.72)
            g.lineTo(x, h * 0.72 - t)
            g.lineTo(x + t * 0.3, h * 0.72)
            g.fill()
          }
        }
        val y   = railY(pz) + 0.75
        val s   = 0.42 + (i % 2).toDouble * 0.08
        val _   = kit.box(0.03, s + 0.07, s + 0.07, kit.wood(ChristmasWood.Dark, false), HX - 0.015, y, pz)
        val _   = kit.box(
          0.01,
          s,
          s,
          kit.stdWith(0xffffff, 0.7, 0.0, js.Dynamic.literal(map = tex)),
          HX - 0.035,
          y,
          pz,
          kit.scene,
          Shadow.Neither,
        )
    }
  }
}
