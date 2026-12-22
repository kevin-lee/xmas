package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.ChristmasRoom
import kevinlee.xmas.model.Vec3
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** The shell of the room: the floor, the ceiling with its beams, the 4 walls with
  * the north window and the open south side, the skirting boards, the window frame with 3 sashes,
  * the glass, the curtains, the garland and the paper stars in the window, and the window seat. It
  * also builds the winter view outside the window ([[ChristmasOutside]]).
  */
private[three] object ChristmasShell {

  private val HX: Double   = ChristmasRoom.HalfWidth
  private val HZ: Double   = ChristmasRoom.HalfDepth
  private val H: Double    = ChristmasRoom.Height
  private val WX: Double   = ChristmasRoom.WindowHalfWidth
  private val Sill: Double = ChristmasRoom.Sill
  private val WTop: Double = ChristmasRoom.WindowTop
  private val Open: Double = ChristmasRoom.OpeningHalfWidth

  /** The colour of the plaster of the walls. */
  private val Wall: Int = 0xf1e4cc

  /** The width of one of the 3 sashes of the window. */
  private val SashW: Double = WX * 2.0 / 3.0

  def build(kit: ChristmasKit): Unit = {
    walls(kit)
    window(kit)
    ChristmasOutside.build(kit)
    curtains(kit)
    garland(kit)
    stars(kit)
    seat(kit)
  }

  /** Plaster with a picture that repeats for a wall of `w` by `h`. */
  private def plaster(kit: ChristmasKit, w: Double, h: Double): Obj =
    kit.stdWith(Wall, 0.95, 0.0, js.Dynamic.literal(map = kit.tiled(kit.plasterTexture, w / 2.2, h / 2.2)))

  /** The floor, the ceiling, the beams, the walls, the open south side and the skirting boards. */
  private def walls(kit: ChristmasKit): Unit = {
    val scene = kit.scene
    val floor = Gl.mesh(
      Gl.planeGeometry(HX * 2.0, HZ * 2.0),
      kit.stdWith(
        0xffffff,
        0.42,
        0.0,
        js.Dynamic
          .literal(
            map = kit.tiled(kit.plankTexture, HX * 2.0 / 1.2, HZ * 2.0 / 3.2),
            envMap = kit.environment,
            envMapIntensity = 0.5,
          ),
      ),
    )
    floor.rotation.x = -math.Pi / 2.0
    val _     = kit.add(floor, scene, Shadow.Receive)
    kit.floor(floor, floor.material)

    val _ = kit.box(HX * 2.0 + 0.4, 0.12, HZ * 2.0 + 0.4, kit.std(0xe9dfca, 0.95), 0.0, H + 0.06, 0.0)
    // beams go from east to west, and one beam goes round the room under the ceiling
    List(-2.9, -1.0, 1.0, 2.9).zipWithIndex.foreach {
      case (z, i) =>
        val _ = kit.box(
          HX * 2.0,
          0.2,
          0.17,
          kit.wood(ChristmasWood.Beam, false, 3.0),
          0.0,
          H - 0.1,
          z + (if (i % 2 === 1) 0.02 else 0.0),
        )
    }
    List(-1.0, 1.0).foreach { s =>
      val _ = kit.box(HX * 2.0, 0.16, 0.1, kit.wood(ChristmasWood.Beam, false, 3.0), 0.0, H - 0.08, s * (HZ - 0.05))
      val _ = kit.box(0.1, 0.16, HZ * 2.0, kit.wood(ChristmasWood.Beam, true, 3.0), s * (HX - 0.05), H - 0.08, 0.0)
    }

    // the window opening in the north wall
    val sideW = HX - WX
    val _     = kit.box(sideW, H, 0.2, plaster(kit, sideW, H), -HX + sideW / 2.0, H / 2.0, -HZ - 0.1)
    val _     = kit.box(sideW, H, 0.2, plaster(kit, sideW, H), HX - sideW / 2.0, H / 2.0, -HZ - 0.1)
    val _     = kit.box(WX * 2.0, H - WTop, 0.2, plaster(kit, WX * 2.0, H - WTop), 0.0, (H + WTop) / 2.0, -HZ - 0.1)
    val _     = kit.box(WX * 2.0, Sill, 0.2, plaster(kit, WX * 2.0, Sill), 0.0, Sill / 2.0, -HZ - 0.1)
    // west and east walls
    val _     = kit.box(0.2, H, HZ * 2.0, plaster(kit, HZ * 2.0, H), -HX - 0.1, H / 2.0, 0.0)
    val _     = kit.box(0.2, H, HZ * 2.0, plaster(kit, HZ * 2.0, H), HX + 0.1, H / 2.0, 0.0)
    // the south side is open to the entry hall: 2 short walls, 4 posts and a header beam
    List(-1.0, 1.0).foreach { s =>
      val _ = kit.box(HX - Open, H, 0.2, plaster(kit, HX - Open, H), s * (HX + Open) / 2.0, H / 2.0, HZ + 0.1)
    }
    val _     = kit.box(Open * 2.0, 0.3, 0.26, kit.wood(ChristmasWood.Beam, false, 3.0), 0.0, H - 0.15, HZ + 0.1)
    List(-Open + 0.09, -1.3, 1.3, Open - 0.09).foreach { x =>
      val _ = kit.box(0.18, H - 0.3, 0.2, kit.wood(ChristmasWood.Beam, true), x, (H - 0.3) / 2.0, HZ + 0.1)
    }
    // skirting boards
    val trim  = kit.std(0xf4ecdc, 0.5)
    List(-1.0, 1.0).foreach { s =>
      val _ = kit.box(HX - Open, 0.14, 0.03, trim, s * (HX + Open) / 2.0, 0.07, HZ - 0.015)
    }
    val _     = kit.box(0.03, 0.14, HZ * 2.0, trim, -HX + 0.015, 0.07, 0.0)
    val _     = kit.box(0.03, 0.14, HZ * 2.0, trim, HX - 0.015, 0.07, 0.0)
    val _     = kit.box(sideW, 0.14, 0.03, trim, -HX + sideW / 2.0, 0.07, -HZ + 0.015)
    val _     = kit.box(sideW, 0.14, 0.03, trim, HX - sideW / 2.0, 0.07, -HZ + 0.015)
  }

  /** The window frame with 3 sashes, each with 2 by 3 panes, and the glass. */
  private def window(kit: ChristmasKit): Unit = {
    val frame         = kit.wood(ChristmasWood.Frame, false)
    val frameVertical = kit.wood(ChristmasWood.Frame, true)
    val winH          = WTop - Sill
    val zf            = -HZ - 0.1
    val _             = kit.box(WX * 2.0 + 0.16, 0.09, 0.26, frame, 0.0, WTop + 0.045, zf)
    val _             = kit.box(WX * 2.0 + 0.16, 0.07, 0.3, frame, 0.0, Sill - 0.01, zf + 0.02)
    List(-WX - 0.04, WX + 0.04).foreach { x =>
      val _ = kit.box(0.09, winH + 0.1, 0.26, frameVertical, x, Sill + winH / 2.0, zf)
    }
    List(-1, 0, 1).foreach { i =>
      val cx = i.toDouble * SashW
      if (i < 1) {
        val _ = kit.box(0.1, winH, 0.2, frameVertical, cx + SashW / 2.0, Sill + winH / 2.0, zf)
      } else ()
      val _  = kit.box(0.035, winH, 0.06, frameVertical, cx, Sill + winH / 2.0, zf)
      List(1, 2).foreach { k =>
        val _ = kit.box(SashW - 0.1, 0.035, 0.06, frame, cx, Sill + winH * k.toDouble / 3.0, zf)
      }
    }
    // glass: only a faint reflection
    val glass         = Gl.mesh(
      Gl.planeGeometry(WX * 2.0, winH),
      Gl.physical(
        js.Dynamic
          .literal(
            color = 0xffffff,
            transparent = true,
            opacity = 0.07,
            roughness = 0.05,
            envMap = kit.environment,
            envMapIntensity = 0.6,
          )
      ),
    )
    val _             = glass.position.set(0.0, Sill + winH / 2.0, zf - 0.02)
    val _             = kit.scene.add(glass)
  }

  /** The 2 linen curtains with folds, the rod and its 2 brass ends. */
  private def curtains(kit: ChristmasKit): Unit = {
    val scene    = kit.scene
    val linen    = kit.ctex(256, 256, Wrap.Repeat) { (g, w, h) =>
      val r = kit.random(8)
      g.fillStyle = "#e4d6bc"
      g.fillRect(0.0, 0.0, w, h)
      (0 until 900).foreach { _ =>
        g.fillStyle = "rgba(120,96,60," + (0.03 + r.next() * 0.06).toString + ")"
        if (r.next() < 0.5) g.fillRect(0.0, r.next() * h, w, 1.0)
        else g.fillRect(r.next() * w, 0.0, 1.0, h)
      }
    }
    val material = Gl.standard(
      js.Dynamic
        .literal(
          map = kit.tiled(linen, 2.0, 6.0),
          roughness = 1.0,
          side = Gl.DoubleSide,
          emissive = 0xffe6c0,
          emissiveIntensity = 0.0,
        )
    )
    List(-1.0, 1.0).foreach { s =>
      val geometry = Gl.planeGeometry(0.62, 2.62, 30, 1)
      val points   = geometry.attributes.position
      (0 until points.count.asInstanceOf[Int]) // scalafix:ok DisableSyntax.asInstanceOf
        .foreach { index =>
          val x = points.getX(index).asInstanceOf[Double] // scalafix:ok DisableSyntax.asInstanceOf
          val _ = points.setZ(index, math.sin(x * 46.0) * 0.035 + math.sin(x * 17.0 + s) * 0.02)
        }
      val _        = geometry.computeVertexNormals()
      val curtain  = Gl.mesh(geometry, material)
      val _        = curtain.position.set(s * (WX + 0.42), 1.36, -HZ + 0.12)
      val _        = kit.add(curtain, scene)
    }
    val rod      = kit.cyl(0.018, 0.018, WX * 2.0 + 1.7, kit.shiny(0x8a6a3a, 0.35), 0.0, 2.69, -HZ + 0.12, scene)
    rod.rotation.z = math.Pi / 2.0
    List(-1.0, 1.0).foreach { s =>
      val _ = kit.sph(0.035, kit.shiny(0x8a6a3a, 0.35), s * (WX + 0.87), 2.69, -HZ + 0.12)
    }
  }

  /** The garland in 3 swags over the window, with 4 bows. */
  private def garland(kit: ChristmasKit): Unit = {
    val z      = -HZ + 0.2
    val points = (0 to 12).toList.map { i =>
      val k = i.toDouble / 12.0
      val x = -WX - 0.25 + k * (WX * 2.0 + 0.5)
      Vec3(x, 2.6 - math.abs(math.sin(k * math.Pi * 3.0)) * 0.22, z)
    }
    kit.greenery.garland(points, 0.11, 61)
    List(-WX - 0.25, -WX / 3.0 - 0.08, WX / 3.0 + 0.08, WX + 0.25).foreach { x =>
      val _ = kit.greenery.bow(0.2, x, 2.56, z + 0.1, 0.0)
    }
  }

  /** The light of the paper of a star, before the pulse. */
  private val StarLight: Double = 1.3

  /** The paper stars that hang in the 3 sashes, each on a thread and with a glow.
    *
    * A click on the window moves the camera to the window (issue 122). The stars pulse slowly, so
    * that the visitor sees that the window takes a click. They are brighter under the pointer. At
    * the window the stars do not pulse.
    */
  private def stars(kit: ChristmasKit): Unit = {
    val scene = kit.scene
    val paper = Gl.standard(
      js.Dynamic
        .literal(
          color = 0xfff2d6,
          emissive = 0xffc878,
          emissiveIntensity = 0.5,
          roughness = 0.8,
          side = Gl.DoubleSide,
        )
    )
    val halos = List((-SashW, 2.02, 0.15), (0.0, 1.86, 0.19), (SashW, 2.02, 0.15)).map {
      case (x, y, size) =>
        val star = Gl.mesh(
          Gl.extrudeGeometry(kit.starShape, js.Dynamic.literal(depth = 0.02, bevelEnabled = false)),
          paper,
        )
        val _    = star.scale.setScalar(size)
        val _    = star.position.set(x, y, -HZ + 0.02)
        val _    = kit.add(star, scene, Shadow.Neither)
        val _    = kit.box(
          0.004,
          WTop - y - size * 0.9,
          0.004,
          kit.std(0xe9dfca, 0.9),
          x,
          (WTop + y + size * 0.9) / 2.0,
          -HZ + 0.03,
          scene,
          Shadow.Neither,
        )
        kit.glow(0xffc070, size * 5.0, x, y, -HZ + 0.1, scene, 0.45).material
    }
    paper.emissiveIntensity = StarLight

    // The stars glow more and less, slowly.
    kit.onFrame { (seconds, _, _) =>
      val pulse = 0.5 + 0.5 * math.sin(seconds * 2.0)
      paper.emissiveIntensity = StarLight * (0.8 + 0.3 * pulse)
      halos.foreach(_.opacity = 0.34 + 0.2 * pulse)
    }
  }

  /** The window seat with 4 cushions, 5 pillows and a throw over its front edge ([[ChristmasSoft]]). */
  private def seat(kit: ChristmasKit): Unit = {
    val seat = kit.group(0.0, 0.0, -HZ + 0.31)
    val _    = kit.box(WX * 2.0 + 0.2, 0.44, 0.62, kit.std(0xf1e8d8, 0.55), 0.0, 0.22, 0.0, seat)
    (0 until 4).foreach { i =>
      val _ =
        kit.box(0.9, 0.3, 0.012, kit.std(0xe4d9c4, 0.6), -1.62 + i.toDouble * 1.08, 0.22, 0.316, seat, Shadow.Receive)
    }
    val _    = kit.box(WX * 2.0 + 0.24, 0.035, 0.66, kit.std(0xf7efe0, 0.5), 0.0, 0.455, 0.0, seat)
    ChristmasSoft.windowSeat(kit, seat)
  }
}
