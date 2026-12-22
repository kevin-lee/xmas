package kevinlee.xmas.three

import kevinlee.xmas.model.Vec3
import kevinlee.xmas.three.ChristmasHallKit.*
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** The west side of the hall of the room after the side hallway: the dining area
  * and the kitchen.
  */
private[three] object ChristmasHallKitchen {

  /** The dining area: a table for 6 with chairs, a garland, candles and a ring of candle lamps over
    * it, and a sideboard with a mirror on the west wall.
    */
  def buildDining(kit: ChristmasKit): Unit = {
    val dx      = -2.95
    val dz      = (BZ1 + KZ) / 2.0 + 0.15
    val oak     = kit.wood(ChristmasWood.Oak, false)
    val walnut  = kit.wood(ChristmasWood.Walnut, false)
    val walnutV = kit.wood(ChristmasWood.Walnut, true)
    val brass   = kit.brass
    val black   = kit.black
    val _       = rug(kit, 2.7, 3.5, kit.fabric(kit.plaid(Plaid.Cream), 3.0, 4.0), dx, 0.006, dz)

    // table for 6
    val _       = kit.box(1.0, 0.05, 2.2, oak, dx, 0.755, dz)
    List((-1.0, -1.0), (1.0, -1.0), (-1.0, 1.0), (1.0, 1.0)).foreach {
      case (qx, qz) =>
        val _ = kit.box(0.07, 0.73, 0.07, kit.wood(ChristmasWood.Oak, true), dx + qx * 0.4, 0.365, dz + qz * 0.98)
    }
    val _       =
      kit.box(0.34, 0.006, 2.0, kit.fabric(kit.plaid(Plaid.Red), 1.0, 6.0), dx, 0.784, dz, kit.scene, Shadow.Receive)
    kit.greenery.garland((0 to 6).toList.map(i => Vec3(dx, 0.83, dz - 0.6 + i.toDouble * 0.2)), 0.06, 211)
    val wax     = kit.stdWith(0xf6eedc, 0.7, 0.0, js.Dynamic.literal(emissive = 0xffb060, emissiveIntensity = 0.2))
    val flames  = List(-0.42, 0.0, 0.42).zipWithIndex.flatMap {
      case (d, i) =>
        val hgt = 0.2 + (i % 2).toDouble * 0.06
        val _   = kit.cyl(0.02, 0.02, hgt, wax, dx, 0.8 + hgt / 2.0, dz + d, kit.scene, 10)
        List(dx, 0.83 + hgt, dz + d)
    }
    val _       = kit.greenery.fairy(flames, 0.11, kit.scene, 0xffb45a, 1.2)
    val china   = kit.std(0xf4eee2, 0.35)
    List((-0.33, -0.5), (-0.33, 0.5), (0.33, -0.5), (0.33, 0.5), (0.0, -0.9), (0.0, 0.9)).foreach {
      case (px, pz) =>
        val _ = kit.cyl(0.12, 0.09, 0.014, china, dx + px, 0.79, dz + pz, kit.scene, 20)
    }
    val cushion = kit.std(0x8e1a20, 1.0)
    def chair(x: Double, z: Double, ry: Double): Unit = {
      val g = kit.group(x, 0.0, z, ry)
      val _ = kit.box(0.42, 0.04, 0.42, walnut, 0.0, 0.46, 0.0, g)
      val _ = kit.box(0.38, 0.03, 0.38, cushion, 0.0, 0.495, 0.0, g)
      val _ = kit.box(0.42, 0.1, 0.035, walnut, 0.0, 0.98, -0.195, g)
      val _ = kit.box(0.42, 0.08, 0.035, walnut, 0.0, 0.74, -0.195, g)
      List(-0.19, 0.19).foreach { lx =>
        val _ = kit.box(0.04, 1.03, 0.04, walnutV, lx, 0.515, -0.195, g)
        val _ = kit.box(0.04, 0.45, 0.04, walnutV, lx, 0.225, 0.19, g)
      }
    }
    List(-0.5, 0.5).foreach { d =>
      chair(dx + 0.74, dz + d, -math.Pi / 2.0)
      chair(dx - 0.74, dz + d, math.Pi / 2.0)
    }
    chair(dx, dz - 1.36, 0.0)
    chair(dx, dz + 1.36, math.Pi)

    // a ring of candle lamps over the table
    val ring  = Gl.mesh(Gl.torusGeometry(0.36, 0.014, 8, 40), brass)
    ring.rotation.x = math.Pi / 2.0
    val _     = ring.position.set(dx, 2.0, dz)
    val _     = kit.add(ring, kit.scene)
    val _     = kit.cyl(0.006, 0.006, H - 2.3, black, dx, (H + 2.3) / 2.0, dz, kit.scene, 6)
    val lamps = (0 until 6).toList.flatMap { k =>
      val a   = k.toDouble * math.Pi / 3.0
      val lx  = dx + math.cos(a) * 0.36
      val lz  = dz + math.sin(a) * 0.36
      val _   = kit.cyl(0.014, 0.014, 0.1, wax, lx, 2.06, lz, kit.scene, 8)
      val arm = kit.box(
        0.006,
        0.006,
        0.36,
        black,
        dx + math.cos(a) * 0.18,
        2.3 - 0.15,
        dz + math.sin(a) * 0.18,
        kit.scene,
        Shadow.Neither
      )
      val _   = arm.lookAt(lx, 2.0, lz)
      List(lx, 2.13, lz)
    }
    val _     = kit.greenery.fairy(lamps, 0.13, kit.scene, 0xffc070, 1.3)
    val _     = kit.glow(0xffb860, 1.2, dx, 2.05, dz, kit.scene, 0.35)
    val _     = kit.addLamp(dx, 1.8, dz, 3.0, 7.0)

    sideboard(kit, dz, walnut, china)
  }

  /** A sideboard on the west wall, with a mirror, 2 small trees and a bowl of baubles. */
  private def sideboard(kit: ChristmasKit, dz: Double, walnut: Obj, china: Obj): Unit = {
    val top = kit.stdWith(
      0xffffff,
      0.6,
      0.0,
      js.Dynamic.literal(map = kit.tiled(kit.woodTexture(ChristmasWood.Walnut), 1.0, 1.0, 0.0, 0.0, math.Pi / 2.0)),
    )
    val _ = kit.box(0.42, 0.85, 1.7, kit.materials(top, walnut, walnut, walnut, walnut, walnut), -HX + 0.23, 0.425, dz)
    List(-0.42, 0.42).foreach { d =>
      val _ = kit.sph(0.016, kit.brass, -HX + 0.45, 0.5, dz + d)
      val _ = kit.box(
        0.008,
        0.7,
        0.008,
        kit.std(0x2a1408, 0.8),
        -HX + 0.443,
        0.43,
        dz + d * 2.0 - math.signum(d) * 0.42,
        kit.scene,
        Shadow.Neither,
      )
    }
    val _ = kit.box(0.008, 0.7, 0.008, kit.std(0x2a1408, 0.8), -HX + 0.443, 0.43, dz, kit.scene, Shadow.Neither)
    val _ = kit.box(0.03, 0.86, 1.16, kit.shiny(0xc9a04a, 0.35), -HX + 0.016, 1.62, dz)
    val _ = kit.box(
      0.012,
      0.76,
      1.06,
      kit.stdWith(0xcfd6dc, 0.06, 1.0, js.Dynamic.literal(envMap = kit.environment, envMapIntensity = 1.0)),
      -HX + 0.034,
      1.62,
      dz,
      kit.scene,
      Shadow.Neither,
    )
    List(-0.55, 0.55).zipWithIndex.foreach {
      case (d, i) =>
        val _ = kit.cyl(0.05, 0.04, 0.07, kit.std(0xa8443c, 0.8), -HX + 0.23, 0.885, dz + d, kit.scene, 12)
        val _ = cone(
          kit,
          0.1,
          0.3 + i.toDouble * 0.06,
          10,
          kit.std(0x2f5a3c, 0.85),
          -HX + 0.23,
          1.07 + i.toDouble * 0.03,
          dz + d
        )
    }
    val _ = kit.cyl(0.12, 0.08, 0.06, china, -HX + 0.23, 0.88, dz, kit.scene, 18)
    List((0.0, 0.0), (0.05, 0.04), (-0.05, 0.03)).foreach {
      case (ox, oz) =>
        val _ = kit.sph(
          0.04,
          kit.stdWith(0xb3121d, 0.35, 0.3, js.Dynamic.literal(envMap = kit.environment)),
          -HX + 0.23 + ox,
          0.93,
          dz + oz,
        )
    }
  }

  /** The kitchen: the cabinets with the fridge and the cooker on the west wall, the sink under the
    * window on the south wall, the island with 3 stools, and 3 pendant lamps.
    */
  def buildKitchen(kit: ChristmasKit): Unit = {
    val sage                   = 0x71877a
    val oak                    = kit.wood(ChristmasWood.Oak, false)
    val cabTex                 = kit.ctex(128, 256, Wrap.Repeat) { (g, w, h) =>
      g.fillStyle = "#71877a"
      g.fillRect(0.0, 0.0, w, h)
      g.strokeStyle = "#566a5e"
      g.lineWidth = 4.0
      g.strokeRect(3.0, 3.0, w - 6.0, h - 6.0)
      g.strokeStyle = "#8aa092"
      g.lineWidth = 3.0
      g.strokeRect(16.0, 16.0, w - 32.0, h - 32.0)
      g.fillStyle = "#c9a04a"
      g.beginPath()
      g.arc(w - 26.0, h / 2.0, 6.0, 0.0, 6.283)
      g.fill()
    }
    def cab(len: Double): Obj  =
      kit.stdWith(
        0xffffff,
        0.6,
        0.0,
        js.Dynamic.literal(map = kit.tiled(cabTex, math.max(1.0, math.round(len / 0.55).toDouble), 1.0)),
      )
    val side                   = kit.std(sage, 0.6)
    def front(first: Obj): Obj = kit.materials(first, side, side, side, side, side)

    // west run: fridge, base cabinets with the cooker, wall cabinets, hood
    val wx     = -HX + 0.31
    val fz     = KZ + 0.6
    val _      = kit.rbox(
      0.72,
      1.88,
      0.72,
      0.04,
      kit.stdWith(0xf2ead8, 0.35, 0.0, js.Dynamic.literal(envMap = kit.environment, envMapIntensity = 0.4)),
      -HX + 0.38,
      0.94,
      fz,
    )
    val _      = kit.box(0.02, 0.5, 0.03, kit.shiny(0xc8c8cc, 0.3), -HX + 0.76, 1.3, fz - 0.28)
    val z0     = fz + 0.45
    val runLen = Z1 - z0
    val zc     = (z0 + Z1) / 2.0
    val _      = kit.box(0.62, 0.88, runLen, front(cab(runLen)), wx, 0.44, zc)
    val _      = kit.box(0.66, 0.045, runLen, oak, wx + 0.02, 0.905, zc)
    val tile   = kit.ctex(64, 32, Wrap.Repeat) { (g, w, h) =>
      g.fillStyle = "#d9d2c2"
      g.fillRect(0.0, 0.0, w, h)
      g.fillStyle = "#f6f2e8"
      g.fillRect(1.0, 1.0, w - 2.0, h - 2.0)
    }
    val _      = kit.box(
      0.01,
      0.6,
      runLen,
      kit.stdWith(0xffffff, 0.3, 0.0, js.Dynamic.literal(map = kit.tiled(tile, runLen / 0.2, 6.0))),
      -HX + 0.006,
      1.22,
      zc,
      kit.scene,
      Shadow.Receive,
    )
    val cook   = zc + 0.2
    val _      = kit.box(0.56, 0.02, 0.62, kit.std(0x141210, 0.3), wx, 0.935, cook)
    val _    = kit.box(0.01, 0.56, 0.6, kit.std(0x141210, 0.35, 0.3), wx + 0.312, 0.5, cook, kit.scene, Shadow.Receive)
    val _    = kit.box(0.012, 0.02, 0.5, kit.shiny(0xc8c8cc, 0.3), wx + 0.33, 0.76, cook)
    val hood = Gl.mesh(Gl.cylinderGeometry(0.2, 0.42, 0.42, 4), kit.shiny(0xb87a4a, 0.35))
    hood.rotation.y = math.Pi / 4.0
    val _    = hood.position.set(wx - 0.02, 1.86, cook)
    val _    = hood.scale.set(0.9, 1.0, 1.25)
    val _    = kit.add(hood, kit.scene)
    val _    = kit.box(0.22, 0.75, 0.22, kit.shiny(0xb87a4a, 0.35), wx - 0.1, 2.45, cook)
    // a red kettle on the cooker
    val kettle =
      kit.sph(0.09, kit.stdWith(0xb3121d, 0.3, 0.2, js.Dynamic.literal(envMap = kit.environment)), wx, 1.0, cook - 0.14)
    val _      = kettle.scale.set(1.0, 0.8, 1.0)
    val spout  = kit.cyl(0.012, 0.02, 0.1, kit.std(0xb3121d, 0.3), wx + 0.09, 1.03, cook - 0.14, kit.scene, 8)
    spout.rotation.z = -0.9
    List((z0 + 0.02, cook - 0.5), (cook + 0.5, Z1 - 0.02)).foreach {
      case (from, to) =>
        val l = to - from
        val _ = kit.box(0.36, 0.8, l, front(cab(l)), -HX + 0.18, 1.92, (from + to) / 2.0)
    }

    // south run with the sink under the window
    val sx0 = -HX + 0.64
    val sx1 = -1.95
    val sl  = sx1 - sx0
    val sxc = (sx0 + sx1) / 2.0
    val _   = kit.box(sl, 0.88, 0.62, kit.materials(side, side, side, side, side, cab(sl)), sxc, 0.44, Z1 - 0.31)
    val _   = kit.box(sl + 0.02, 0.045, 0.66, oak, sxc, 0.905, Z1 - 0.33)
    val _   = kit.box(
      0.6,
      0.02,
      0.42,
      kit.stdWith(0xdfe2e6, 0.25, 0.8, js.Dynamic.literal(envMap = kit.environment)),
      -3.2,
      0.93,
      Z1 - 0.32,
      kit.scene,
      Shadow.Receive,
    )
    val _   = kit.cyl(0.012, 0.012, 0.26, kit.brass, -3.2, 1.06, Z1 - 0.1, kit.scene, 8)
    val tap = kit.cyl(0.012, 0.012, 0.16, kit.brass, -3.2, 1.19, Z1 - 0.18, kit.scene, 8)
    tap.rotation.x = math.Pi / 2.0

    kitchenWindow(kit)
    island(kit, oak)
  }

  /** The frame of the kitchen window, and a small wreath in it. */
  private def kitchenWindow(kit: ChristmasKit): Unit = {
    val white = kit.white
    val kx    = (KW(0) + KW(1)) / 2.0
    val kw    = KW(1) - KW(0)
    val ky    = (KW(2) + KW(3)) / 2.0
    val kh    = KW(3) - KW(2)
    val _     = kit.box(kw + 0.14, 0.08, 0.26, white, kx, KW(3) + 0.04, SW)
    val _     = kit.box(kw + 0.2, 0.06, 0.3, white, kx, KW(2) - 0.02, SW - 0.02)
    List(KW(0) - 0.03, KW(1) + 0.03).foreach { x =>
      val _ = kit.box(0.08, kh + 0.1, 0.26, white, x, ky, SW)
    }
    val _     = kit.box(0.035, kh, 0.06, white, kx, ky, SW)
    val _     = kit.box(kw, 0.035, 0.06, white, kx, ky, SW)
    val _     = kit.greenery.wreath(kx, ky + 0.05, Z1 - 0.01, math.Pi, 0.19, 83)
  }

  /** The island with 3 stools, a bowl of oranges, a gingerbread house, a plate of biscuits, and 3
    * pendant lamps over it.
    */
  private def island(kit: ChristmasKit, oak: Obj): Unit = {
    val black = kit.black
    val ix    = -2.85
    val iz    = (KZ + Z1) / 2.0 + 0.25
    val _     = kit.box(0.9, 0.88, 2.0, kit.std(0x2c4a3c, 0.6), ix, 0.44, iz)
    val _     = kit.box(1.14, 0.05, 2.2, oak, ix + 0.08, 0.905, iz)
    List(-0.65, 0.0, 0.65).foreach { dz =>
      val g    = kit.group(ix + 0.82, 0.0, iz + dz)
      val _    = kit.cyl(0.17, 0.17, 0.04, kit.wood(ChristmasWood.Walnut, false), 0.0, 0.68, 0.0, g, 18)
      (0 until 4).foreach { k =>
        val a   = k.toDouble * math.Pi / 2.0 + 0.78
        val leg = kit.cyl(0.012, 0.012, 0.68, black, math.cos(a) * 0.14, 0.33, math.sin(a) * 0.14, g, 6)
        val _   = leg.rotation.set(math.sin(a) * 0.1, 0.0, -math.cos(a) * 0.1)
      }
      val ring = Gl.mesh(Gl.torusGeometry(0.15, 0.008, 6, 18), black)
      ring.rotation.x = math.Pi / 2.0
      ring.position.y = 0.24
      val _    = g.add(ring)
    }

    // on the island: a bowl of oranges, a gingerbread house, a plate of biscuits
    val bowl = Gl.mesh(
      Gl.bowlGeometry(0.16, 20, 10),
      kit.stdWith(0xf4eee2, 0.4, 0.0, js.Dynamic.literal(side = Gl.DoubleSide)),
    )
    val _    = bowl.position.set(ix, 1.09, iz - 0.6)
    val _    = kit.add(bowl, kit.scene)
    List((0.0, 0.05, 0.0), (0.07, 0.03, 0.04), (-0.06, 0.03, 0.05), (0.01, 0.03, -0.07), (0.02, 0.1, 0.02)).foreach {
      case (ox, oy, oz) =>
        val _ = kit.sph(0.05, kit.std(0xe8862a, 0.6), ix + ox, 0.98 + oy, iz - 0.6 + oz)
    }
    val gh   = kit.group(ix + 0.05, 0.93, iz + 0.15, 0.5)
    val _    = kit.box(
      0.24,
      0.16,
      0.2,
      kit.stdWith(0x9a5a2c, 0.8, 0.0, js.Dynamic.literal(emissive = 0xffa040, emissiveIntensity = 0.12)),
      0.0,
      0.08,
      0.0,
      gh,
    )
    val roof = Gl.mesh(Gl.cylinderGeometry(0.001, 0.19, 0.15, 4), kit.std(0xf8f6f0, 0.7))
    roof.rotation.y = math.Pi / 4.0
    val _    = roof.scale.set(1.05, 1.0, 0.9)
    roof.position.y = 0.235
    val _    = kit.add(roof, gh)
    val _    = kit.box(
      0.05,
      0.08,
      0.004,
      kit.stdWith(0xffe2a0, 0.5, 0.0, js.Dynamic.literal(emissive = 0xffc060, emissiveIntensity = 1.6)),
      0.04,
      0.07,
      0.101,
      gh,
      Shadow.Neither,
    )
    List((-0.07, 0.11, 0xb3121d), (0.07, 0.11, 0x2f7a46), (-0.07, 0.04, 0xf8f6f0), (0.07, 0.04, 0xb3121d)).foreach {
      case (x, y, colour) =>
        val _ = kit.sph(0.012, kit.std(colour, 0.5), x, y, 0.1, gh)
    }
    val _    = kit.cyl(0.13, 0.11, 0.015, kit.std(0xf4eee2, 0.4), ix - 0.05, 0.94, iz + 0.75, kit.scene, 20)
    (0 until 6).foreach { k =>
      val _ = kit.cyl(
        0.035,
        0.035,
        0.012,
        kit.std(0xb07a3c, 0.9),
        ix - 0.05 + math.cos(k.toDouble * 1.05) * 0.07,
        0.955 + (k % 2).toDouble * 0.012,
        iz + 0.75 + math.sin(k.toDouble * 1.05) * 0.07,
        kit.scene,
        10,
      )
    }

    // 3 pendant lamps over the island
    val shade = kit.shinyWith(0xc9a04a, 0.35, js.Dynamic.literal(side = Gl.DoubleSide))
    val bulbs = List(-0.65, 0.0, 0.65).map { dz =>
      val x    = ix + 0.08
      val z    = iz + dz
      val _    = kit.cyl(0.005, 0.005, 0.72, black, x, H - 0.36, z, kit.scene, 6)
      val sh   = Gl.mesh(Gl.cylinderGeometry(0.04, 0.17, 0.16, 20, open = true), shade)
      val _    = sh.position.set(x, H - 0.8, z)
      val _    = kit.add(sh, kit.scene)
      val bulb = kit.stdWith(0xfff0d0, 0.5, 0.0, js.Dynamic.literal(emissive = 0xffc070, emissiveIntensity = 2.0))
      val _    = kit.sph(0.045, bulb, x, H - 0.85, z)
      val _    = kit.glow(0xffb860, 0.5, x, H - 0.87, z, kit.scene, 0.7)
      bulb
    }
    kit.addMinorLamp(ix + 0.08, H - 1.0, iz, 3.2, 7.0)
    kit.onLook { look =>
      bulbs.foreach(bulb => bulb.emissiveIntensity = 2.2 * math.max(0.5, look.lamp))
    }
  }
}
