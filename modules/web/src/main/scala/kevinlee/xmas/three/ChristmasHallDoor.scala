package kevinlee.xmas.three

import kevinlee.xmas.three.ChristmasHallKit.*

import scala.scalajs.js

/** The south end of the hall of the room: the front door with 2 side windows and a
  * wreath, the door mat, 2 long rugs from the living room to the door, 3 hanging lanterns, and the
  * coat pegs and the bench between the door and the stairs.
  */
private[three] object ChristmasHallDoor {

  def build(kit: ChristmasKit): Unit = {
    door(kit)
    rugs(kit)
    lanterns(kit)
    pegsAndBench(kit)
  }

  private def door(kit: ChristmasKit): Unit = {
    val z     = Z1 + 0.06
    val white = kit.white
    val brass = kit.brass
    List(-DW + 0.05, -0.52, 0.52, DW - 0.05).foreach { x =>
      val _ = kit.box(0.1, DH, 0.22, white, x, DH / 2.0, SW)
    }
    val _     = kit.box(DW * 2.0, 0.12, 0.22, white, 0.0, DH - 0.06, SW)
    val _     = kit.box(DW * 2.0 + 0.24, 0.11, 0.05, white, 0.0, DH + 0.055, Z1 - 0.02)
    List(-DW - 0.07, DW + 0.07).foreach { x =>
      val _ = kit.box(0.11, DH, 0.05, white, x, DH / 2.0, Z1 - 0.02)
    }
    val _     = leaf(kit, 0.94, 2.18, 0.05, doorTex(kit, "#8a1620", "#6e0f18", "#9c2029"), 0x7e1218, 5, 0.0, 1.1, z)
    val _     = kit.sph(0.035, brass, 0.36, 1.05, z - 0.05)
    val _     = kit.box(0.3, 0.035, 0.012, brass, 0.0, 0.82, z - 0.03)
    // side windows: a panel below, glass with bars above
    List(-0.76, 0.76).foreach { x =>
      val _ = kit.box(0.38, 0.86, 0.06, white, x, 0.43, SW)
      List(0.9, 1.34, 1.78, 2.2).foreach { y =>
        val _ = kit.box(0.38, 0.04, 0.06, white, x, y, SW)
      }
    }
    val _     = kit.greenery.wreath(0.0, 1.6, z - 0.035, math.Pi, 0.26, 71)
  }

  /** The door mat, and a long rug in 2 parts from the living room to the door. */
  private def rugs(kit: ChristmasKit): Unit = {
    val _      = kit.box(0.9, 0.02, 0.5, kit.std(0x8a6a44, 1.0), 0.0, 0.012, Z1 - 0.38, kit.scene, Shadow.Receive)
    val runTex = kit.ctex(128, 512, Wrap.Clamp) { (g, w, h) =>
      g.fillStyle = "#8e1a20"
      g.fillRect(0.0, 0.0, w, h)
      g.strokeStyle = "#e6d2a4"
      g.lineWidth = 5.0
      g.strokeRect(9.0, 9.0, w - 18.0, h - 18.0)
      g.strokeStyle = "#2f5a3c"
      g.lineWidth = 3.0
      g.strokeRect(18.0, 18.0, w - 36.0, h - 36.0)
      g.fillStyle = "#e6d2a4"
      Iterator.iterate(56.0)(_ + 50.0).takeWhile(_ < h - 40.0).foreach { y =>
        g.beginPath()
        g.moveTo(64.0, y - 16.0)
        g.lineTo(82.0, y)
        g.lineTo(64.0, y + 16.0)
        g.lineTo(46.0, y)
        g.fill()
      }
    }
    val runLen = (Z1 - Z0 - 1.9) / 2.0
    List(Z0 + 0.5 + runLen / 2.0, Z0 + 0.9 + runLen * 1.5).foreach { rz =>
      val _ = rug(kit, 1.1, runLen, kit.stdWith(0xffffff, 1.0, 0.0, js.Dynamic.literal(map = runTex)), 0.0, 0.009, rz)
    }
  }

  /** 3 hanging lanterns along the hall, and 2 lights. */
  private def lanterns(kit: ChristmasKit): Unit = {
    val black = kit.black
    List(Z0 + 2.2, ZM + 0.1, Z1 - 2.1).foreach { lz =>
      val _ = kit.cyl(0.006, 0.006, 0.45, black, 0.0, H - 0.225, lz, kit.scene, 6)
      val _ = kit.box(0.2, 0.02, 0.2, black, 0.0, H - 0.46, lz)
      val _ = kit.box(0.2, 0.02, 0.2, black, 0.0, H - 0.78, lz)
      List((-1.0, -1.0), (1.0, -1.0), (-1.0, 1.0), (1.0, 1.0)).foreach {
        case (qx, qz) =>
          val _ = kit.box(0.014, 0.32, 0.014, black, qx * 0.093, H - 0.62, lz + qz * 0.093)
      }
      val _ = kit.cyl(
        0.03,
        0.03,
        0.12,
        kit.stdWith(0xf4ecd8, 0.6, 0.0, js.Dynamic.literal(emissive = 0xffb060, emissiveIntensity = 1.2)),
        0.0,
        H - 0.7,
        lz,
        kit.scene,
        10,
      )
      val _ = kit.glow(0xffb050, 0.7, 0.0, H - 0.62, lz, kit.scene, 0.8)
    }
    val _     = kit.addLamp(0.0, H - 0.8, Z0 + 3.2, 3.6, 8.0)
    kit.addMinorLamp(0.8, H - 0.8, Z1 - 3.2, 3.6, 8.0)
  }

  /** Coat pegs with 2 coats and a scarf, and a bench with 3 boots under it. */
  private def pegsAndBench(kit: ChristmasKit): Unit = {
    val px  = 2.15
    val oak = kit.wood(ChristmasWood.Oak, false)
    val _   = kit.box(1.5, 0.1, 0.03, oak, px, 1.68, Z1 - 0.015)
    List(-0.55, -0.18, 0.18, 0.55).foreach { dx =>
      val peg = kit.cyl(0.012, 0.012, 0.09, kit.brass, px + dx, 1.68, Z1 - 0.07, kit.scene, 8)
      peg.rotation.x = math.Pi / 2.0
    }
    val _   = kit.rbox(0.44, 0.95, 0.13, 0.05, kit.std(0x1e2c4c, 0.95), px - 0.55, 1.2, Z1 - 0.1)
    val _   = kit.box(0.13, 0.8, 0.05, kit.fabric(kit.plaid(Plaid.Red), 1.0, 5.0), px - 0.18, 1.28, Z1 - 0.07)
    val _   = kit.rbox(0.4, 0.85, 0.12, 0.05, kit.std(0x6a4a2a, 0.95), px + 0.55, 1.25, Z1 - 0.1)
    val _   = kit.box(1.4, 0.05, 0.36, oak, px, 0.44, Z1 - 0.2)
    List(-0.62, 0.62).foreach { dx =>
      val _ = kit.box(0.05, 0.42, 0.34, kit.wood(ChristmasWood.Oak, true), px + dx, 0.21, Z1 - 0.2)
    }
    List((-0.3, 0x2a1a12), (-0.14, 0x2a1a12), (0.25, 0x8e1620)).foreach {
      case (bx, colour) =>
        val _ = kit.rbox(0.11, 0.26, 0.26, 0.03, kit.std(colour, 0.7), px + bx, 0.14, Z1 - 0.22)
    }
  }
}
