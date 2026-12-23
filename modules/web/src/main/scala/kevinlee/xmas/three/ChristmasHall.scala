package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.{ChristmasRoom, MinorLamps, Snowfall}
import kevinlee.xmas.three.ChristmasHallKit.*
import kevinlee.xmas.three.CanvasPaint.speckle

import scala.scalajs.js

/** The hall behind the open south side of the room. From the living room to the
  * front door:
  *
  *  - east side: the long wall of another room with double doors, then the stairs
  *  - west side: a side hallway to the bathroom, then the dining area, then the kitchen
  *  - south end: the front door
  *
  * The camera stays in the living room, so the visitor sees these parts only from a distance. This
  * object builds the floor, the ceiling, the walls and what is outside the south wall. The other
  * files of the hall build the rest.
  */
private[three] object ChristmasHall {

  def build(kit: ChristmasKit): Unit = {
    floorAndCeiling(kit)
    walls(kit)
    outside(kit)
    ChristmasHallDoor.build(kit)
    ChristmasHallRooms.buildOtherRoom(kit)
    ChristmasHallRooms.buildSideHallway(kit)
    ChristmasHallRooms.buildStairs(kit)
    ChristmasHallKitchen.buildDining(kit)
    ChristmasHallKitchen.buildKitchen(kit)
  }

  private def floorAndCeiling(kit: ChristmasKit): Unit = {
    val floorMat = kit.stdWith(
      0xffffff,
      0.66,
      0.0,
      js.Dynamic
        .literal(
          map = kit.tiled(kit.plankTexture, HX * 2.0 / 1.2, (Z1 - HZ) / 3.2, 0.0, -((Z1 - HZ) / 3.2) % 1.0, 0.0),
          envMap = kit.environment,
          envMapIntensity = 0.5,
        ),
    )
    val floor    = rug(kit, HX * 2.0, Z1 - HZ, floorMat, 0.0, 0.0, (HZ + Z1) / 2.0)
    kit.floor(floor, floorMat)
    val _        = kit.box(
      ChristmasRoom.OpeningHalfWidth * 2.0,
      0.012,
      0.24,
      kit.wood(ChristmasWood.Dark, false, 3.0),
      0.0,
      0.006,
      HZ + 0.1,
      kit.scene,
      Shadow.Receive,
    )

    // stone tiles in the kitchen
    val tileTex = kit.ctex(256, 256, Wrap.Repeat) { (g, w, h) =>
      val r = kit.random(41)
      g.fillStyle = "#8a8478"
      g.fillRect(0.0, 0.0, w, h)
      for {
        y <- 0 until 2
        x <- 0 until 2
      } {
        val t = 0.9 + r.next() * 0.16
        g.fillStyle =
          if ((x + y) % 2 === 1)
            "rgb(" + math.round(222.0 * t).toString + "," + math.round(212.0 * t).toString + "," +
              math.round(192.0 * t).toString + ")"
          else
            "rgb(" + math.round(176.0 * t).toString + "," + math.round(170.0 * t).toString + "," +
              math.round(156.0 * t).toString + ")"
        g.fillRect(x.toDouble * 128.0 + 2.0, y.toDouble * 128.0 + 2.0, 124.0, 124.0)
      }
      speckle(g, w, h, 2500, r, 0.06)
    }
    val _       = rug(
      kit,
      HX + KX,
      Z1 - KZ,
      kit.stdWith(0xffffff, 0.5, 0.0, js.Dynamic.literal(map = kit.tiled(tileTex, (HX + KX) / 0.8, (Z1 - KZ) / 0.8))),
      (-HX + KX) / 2.0,
      0.004,
      (KZ + Z1) / 2.0,
    )

    // ceiling, with a hole for the stairs in the south-east corner
    val ceil = kit.std(0xe9dfca, 0.95)
    val _    = kit.box(VX + HX + 0.2, 0.12, Depth + 0.2, ceil, (VX - HX - 0.2) / 2.0, H + 0.06, ZM + 0.1)
    val _    = kit.box(HX + 0.2 - VX, 0.12, VZ - Z0, ceil, (VX + HX + 0.2) / 2.0, H + 0.06, (Z0 + VZ) / 2.0)
    List(5.7, 7.6, 9.5, 11.2).foreach { z =>
      val _ = kit.box(HX * 2.0, 0.18, 0.15, kit.wood(ChristmasWood.Beam, false, 3.0), 0.0, H - 0.09, z)
    }
    List(12.9, 14.4).foreach { z =>
      val _ = kit.box(VX + HX, 0.18, 0.15, kit.wood(ChristmasWood.Beam, false, 3.0), (VX - HX) / 2.0, H - 0.09, z)
    }
    // the top of the stair well
    val _    = kit.box(HX - VX + 0.4, 0.1, Z1 - VZ + 0.4, ceil, (VX + HX) / 2.0, Top + 0.05, (VZ + Z1) / 2.0)
  }

  private def walls(kit: ChristmasKit): Unit = {
    // west wall, with the opening of the side hallway
    def west(z0: Double, z1: Double, y0: Double, y1: Double): Unit = {
      val _ =
        kit.box(0.2, y1 - y0, z1 - z0, plaster(kit, z1 - z0, y1 - y0), -HX - 0.1, (y0 + y1) / 2.0, (z0 + z1) / 2.0)
    }
    west(Z0, BZ0, 0.0, H)
    west(BZ0, BZ1, BH, H)
    west(BZ1, Z1, 0.0, H)
    val _ = kit.box(0.2, Top, Depth, plaster(kit, Depth, Top), HX + 0.1, Top / 2.0, ZM)

    // south wall: kitchen window, front door with 2 side windows
    def wall(x0: Double, x1: Double, y0: Double, y1: Double): Unit = {
      val _ = kit.box(x1 - x0, y1 - y0, 0.2, plaster(kit, x1 - x0, y1 - y0), (x0 + x1) / 2.0, (y0 + y1) / 2.0, SW)
    }
    wall(-HX, KW(0), 0.0, H)
    wall(KW(0), KW(1), 0.0, KW(2))
    wall(KW(0), KW(1), KW(3), H)
    wall(KW(1), -DW, 0.0, H)
    wall(-DW, DW, DH, H)
    wall(DW, HX, 0.0, H)
    wall(VX - 0.1, HX, H, Top)

    // the walls of the stair well over the ceiling
    val _ = kit.box(0.1, Top - H, Z1 - VZ, plaster(kit, Z1 - VZ, Top - H), VX - 0.05, (H + Top) / 2.0, (VZ + Z1) / 2.0)
    val _ =
      kit.box(HX - VX + 0.1, Top - H, 0.1, plaster(kit, HX - VX, Top - H), (VX + HX) / 2.0, (H + Top) / 2.0, VZ - 0.05)

    // skirting
    val _ = kit.box(0.03, 0.14, VZ - Z0 - 0.2, kit.white, HX - 0.015, 0.07, (Z0 + VZ - 0.2) / 2.0)
    val _ = kit.box(0.03, 0.14, KZ - BZ1 - 0.1, kit.white, -HX + 0.015, 0.07, (BZ1 + KZ + 0.1) / 2.0)
    val _ = kit.box(VX - DW - 0.1, 0.14, 0.03, kit.white, (VX + DW + 0.1) / 2.0, 0.07, Z1 - 0.015)
  }

  /** The painted street behind the front door and the kitchen window, its lights, the snow that
    * falls in front of it, and a faint light of the moon from the door glass.
    */
  /** The factor of the light from the door glass, from the light of the window panes of the room. */
  private val DoorFill: Double = 0.06

  private def outside(kit: ChristmasKit): Unit = {
    val out       = Gl.mesh(Gl.planeGeometry(26.0, 11.0), kit.outsideBack)
    val _         = out.position.set(0.0, 3.15, Z1 + 2.6)
    val _         = kit.scene.add(out)
    val outLights = Gl.mesh(Gl.planeGeometry(26.0, 11.0), kit.outsideLights)
    val _         = outLights.position.set(0.0, 3.15, Z1 + 2.55)
    val _         = kit.scene.add(outLights)
    ChristmasSnowfall.build(kit, Snowfall.HallSpace, Snowfall.HallSeed)

    // The light from the door is a minor lamp: it exists only when the quality allows it.
    kit.quality.minorLamps match {
      case MinorLamps.On =>
        val doorFill = Gl.pointLight("#fff4e0", 1.0, 6.0, 1.7)
        val _        = doorFill.position.set(0.0, 1.7, Z1 - 0.9)
        val _        = kit.scene.add(doorFill)
        kit.onLook { look =>
          val _ = doorFill.color.set(look.fillColour)
          doorFill.intensity = look.fillIntensity * DoorFill
        }
      case MinorLamps.Off => ()
    }
  }
}
