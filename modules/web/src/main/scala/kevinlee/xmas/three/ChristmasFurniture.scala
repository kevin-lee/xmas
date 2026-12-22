package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.{ChristmasGlow, ChristmasPick, ChristmasRoom, LampShade, RoomLamp}
import kevinlee.xmas.model.Vec3
import kevinlee.xmas.room.ButtonGlow
import kevinlee.xmas.three.Gl.Obj

import scala.annotation.tailrec
import scala.scalajs.js

/** The furniture of the room: the fireplace at the east wall, the bookcase and
  * the record console at the west wall, the floor lamp, the sofa, the side table with its lamp, and
  * the armchair at the south side.
  *
  * The visitor can click the floor lamp and the lamp on the side table. A click turns the lamp on
  * or off.
  */
private[three] object ChristmasFurniture {

  private val HX: Double = ChristmasRoom.HalfWidth
  private val HZ: Double = ChristmasRoom.HalfDepth

  /** One book of the bookcase: the z and the y of its middle, its thickness, height and depth, its
    * colour, and its tilt about its length.
    */
  final private case class Book(
    z: Double,
    y: Double,
    thick: Double,
    height: Double,
    depth: Double,
    colour: Int,
    tilt: Double,
  )

  private val BookColours: Vector[Int] = Vector(
    0x7a1f1f, 0x23415a, 0x2f5a3c, 0x8a6a2a, 0x4a2a4a, 0xc9b08a, 0x5a2c1c, 0x1f2f3f, 0xa0482a, 0xd9cdb4, 0x394a2a,
    0x6a1a2a,
  )

  def build(kit: ChristmasKit): Unit = {
    ChristmasFireplace.build(kit)
    bookcase(kit)
    ChristmasConsole.build(kit)
    val floor  = floorLamp(kit)
    sofa(kit)
    val table  = sideTable(kit)
    armchair(kit)
    // The shade of a lamp that is on is bright. The shade of a lamp that is off has a faint light
    // that pulses, and both are brighter under the pointer, so that the visitor sees that a click
    // on a lamp does something.
    val shades = List(RoomLamp.Floor -> floor, RoomLamp.Table -> table)
    kit.onFrame { (seconds, _, look) =>
      shades.foreach {
        case (lamp, material) =>
          val pointed = kit.pointed.contains(ChristmasPick.Lamp(lamp))
          val glow    = ChristmasGlow.Lamp.at(ButtonGlow.pulse(seconds, ChristmasGlow.LampSpeed, kit.still), pointed)
          val level   = kit.lampLevels.of(lamp)
          material.emissiveIntensity = LampShade.emissive(look.lamp, level, glow)
          // A shade that is off is also a little darker, so that it does not look lit by the other lights.
          val _       = material.color.copy(ShadeOff).lerp(ShadeOn, level)
      }
    }
  }

  /** The colour of the shade of a lamp that is on, and of a lamp that is off. */
  private val ShadeOn: Obj  = Gl.colourOf(0xf2e2c4)
  private val ShadeOff: Obj = Gl.colourOf(0xa8997f)

  /** A part with no picture that a click finds. */
  private def clickArea(geometry: Obj, x: Double, y: Double, z: Double, parent: Obj): Obj = {
    val area = Gl.mesh(geometry, Gl.basic(js.Dynamic.literal(visible = false)))
    val _    = area.position.set(x, y, z)
    val _    = parent.add(area)
    area
  }

  // --- bookcase (west wall, north part) --------------------------------------------------------------

  private def bookcase(kit: ChristmasKit): Unit = {
    val g      = kit.group(-HX + 0.2, 0.0, -2.05)
    val w      = 2.5
    val hgt    = 2.45
    val d      = 0.4
    val wd     = kit.wood(ChristmasWood.Walnut, false)
    val wdV    = kit.wood(ChristmasWood.Walnut, true)
    val _      = kit.box(0.03, hgt, w, kit.std(0x3a2216, 0.8), -0.18, hgt / 2.0, 0.0, g)
    List(-w / 2.0, -w / 6.0, w / 6.0, w / 2.0).foreach { z =>
      val _ = kit.box(d, hgt, 0.045, wdV, 0.0, hgt / 2.0, z, g)
    }
    val levels = Vector(0.06, 0.62, 1.02, 1.42, 1.82, 2.2)
    levels.foreach { y =>
      val _ = kit.box(d + 0.02, 0.045, w + 0.05, wd, 0.0, y, 0.0, g)
    }
    val _      = kit.box(d + 0.06, 0.06, w + 0.12, wd, 0.0, hgt + 0.01, 0.0, g)
    // The doors of the low cupboards.
    List(-1.0, 0.0, 1.0).foreach { k =>
      val _ = kit.box(0.03, 0.5, w / 3.0 - 0.07, kit.wood(ChristmasWood.Walnut, true), d / 2.0, 0.34, k * w / 3.0, g)
      val _ = kit.sph(0.016, kit.brass, d / 2.0 + 0.025, 0.36, k * w / 3.0 + 0.3, g)
    }
    // The books: one instanced mesh.
    val r      = kit.random(64)

    /** The books of one bay of one level, from `z` to the end of the bay. A gap leaves a place for
      * a decoration.
      */
    @tailrec
    def fill(z: Double, z0: Double, z1: Double, gap: Boolean, y0: Double, acc: List[Book]): List[Book] =
      if (z < z1 - 0.03) {
        val t  = 0.022 + r.next() * 0.034
        val bh = 0.2 + r.next() * 0.13
        if (gap && z > z0 + 0.26 && z < z1 - 0.2) fill(z + 0.2, z0, z1, gap, y0, acc)
        else {
          val depth  = 0.2 + r.next() * 0.07
          val colour = BookColours((r.next() * BookColours.length.toDouble).toInt)
          val tilt   = if (r.next() < 0.06) 0.14 else 0.0
          fill(
            z + t + 0.002,
            z0,
            z1,
            gap,
            y0,
            Book(z + t / 2.0, y0 + 0.022 + bh / 2.0, t, bh, depth, colour, tilt) :: acc
          )
        }
      } else acc.reverse

    val items = (1 until 5).toList.flatMap { lv =>
      (-1 to 1).toList.flatMap { bay =>
        val z0    = bay.toDouble * w / 3.0 - w / 6.0 + 0.04
        val z1    = bay.toDouble * w / 3.0 + w / 6.0 - 0.04
        val gap   = (lv + bay + 6) % 4 === 0
        val books = fill(z0, z0, z1, gap, levels(lv), Nil)
        if (gap) decor(kit, g, z0 + 0.36 + ((lv * 7) % 3).toDouble * 0.02, levels(lv) + 0.022, lv + bay) else ()
        books
      }
    }
    val inst  = Gl.instancedMesh(Gl.boxGeometry(1.0, 1.0, 1.0), kit.std(0xffffff, 0.75), items.length)
    val dm    = Gl.object3d()
    val col   = Gl.colourOf(0xffffff)
    items.zipWithIndex.foreach {
      case (b, i) =>
        val _ = dm.position.set(-0.02 + (0.26 - b.depth) / 2.0, b.y, b.z)
        val _ = dm.rotation.set(b.tilt, 0.0, 0.0)
        val _ = dm.scale.set(b.depth, b.height, b.thick)
        val _ = dm.updateMatrix()
        val _ = inst.setMatrixAt(i, dm.matrix)
        val _ = inst.setColorAt(i, col.set(b.colour))
    }
    val _     = kit.add(inst, g)
    // A short garland on the top of the bookcase.
    val pts   = (0 to 6).toList.map { i =>
      Vec3(0.02, hgt + 0.1 + (i % 2).toDouble * 0.02, -w / 2.0 + 0.1 + i.toDouble * (w - 0.2) / 6.0)
    }
    kit.greenery.garland(pts, 0.08, 99, g, bare = true)
  }

  /** A thing in a gap of the books: a little house with a light, a snow globe, or a small tree. */
  private def decor(kit: ChristmasKit, g: Obj, z: Double, y: Double, kind: Int): Unit = {
    val k = ((kind % 3) + 3) % 3
    if (k === 0) {
      val _    = kit.box(
        0.13,
        0.12,
        0.14,
        kit.stdWith(0xf2ead8, 0.8, 0.0, js.Dynamic.literal(emissive = 0xffb45a, emissiveIntensity = 0.35)),
        0.0,
        y + 0.06,
        z,
        g,
      )
      val roof = Gl.mesh(Gl.coneGeometry(0.12, 0.09, 4), kit.std(0x8e1620, 0.8))
      val _    = roof.position.set(0.0, y + 0.165, z)
      roof.rotation.y = math.Pi / 4.0
      val _    = kit.add(roof, g)
      val _    = kit.greenery.fairy(List(0.08, y + 0.06, z), 0.12, g, 0xffb45a, 1.0)
    } else if (k === 1) {
      val _  = kit.cyl(0.07, 0.08, 0.04, kit.wood(ChristmasWood.Dark, false), 0.0, y + 0.02, z, g, 16)
      val _  = kit.sph(
        0.075,
        Gl.physical(
          js.Dynamic
            .literal(
              color = 0xdfeeff,
              transparent = true,
              opacity = 0.35,
              roughness = 0.05,
              envMap = kit.environment,
            )
        ),
        0.0,
        y + 0.1,
        z,
        g,
      )
      val tr = Gl.mesh(Gl.coneGeometry(0.03, 0.08, 8), kit.std(0x2f5a3c, 0.8))
      val _  = tr.position.set(0.0, y + 0.085, z)
      val _  = g.add(tr)
    } else {
      val _  = kit.cyl(0.05, 0.04, 0.07, kit.std(0xa8443c, 0.8), 0.0, y + 0.035, z, g, 12)
      val tr = Gl.mesh(Gl.coneGeometry(0.075, 0.22, 10), kit.std(0x2f5a3c, 0.85))
      val _  = tr.position.set(0.0, y + 0.18, z)
      val _  = kit.add(tr, g)
      val _  = kit.sph(0.014, kit.brass, 0.0, y + 0.3, z, g)
    }
  }

  // --- lamps -----------------------------------------------------------------------------------------

  /** A lamp shade that glows, open at the top and at the bottom. It gives its material. */
  private def shade(rt: Double, rb: Double, h: Double, x: Double, y: Double, z: Double, parent: Obj): Obj = {
    val mat = Gl.standard(
      js.Dynamic
        .literal(
          color = 0xf2e2c4,
          roughness = 0.9,
          side = Gl.DoubleSide,
          emissive = 0xffc880,
          emissiveIntensity = 1.0,
        )
    )
    val m   = Gl.mesh(Gl.cylinderGeometry(rt, rb, h, 28, open = true), mat)
    val _   = m.position.set(x, y, z)
    val _   = parent.add(m)
    mat
  }

  /** The floor lamp in the south-west corner. It gives the material of its shade. */
  private def floorLamp(kit: ChristmasKit): Obj = {
    val x     = -HX + 0.5
    val z     = -0.12
    val _     = kit.cyl(0.16, 0.18, 0.03, kit.black, x, 0.015, z, kit.scene, 20)
    val _     = kit.cyl(0.012, 0.012, 1.5, kit.brass, x, 0.77, z, kit.scene, 8)
    val glass = shade(0.15, 0.24, 0.3, x, 1.6, z, kit.scene)
    kit.addRoomLamp(RoomLamp.Floor, x + 0.1, 1.5, z - 0.1, 2.2, 5.5)
    // A click on the shade, on the pole or on the foot turns the lamp on or off.
    kit.pick(
      clickArea(Gl.cylinderGeometry(0.2, 0.28, 0.42, 16), x, 1.6, z, kit.scene),
      ChristmasPick.Lamp(RoomLamp.Floor)
    )
    kit.pick(
      clickArea(Gl.cylinderGeometry(0.07, 0.19, 1.4, 12), x, 0.7, z, kit.scene),
      ChristmasPick.Lamp(RoomLamp.Floor)
    )
    glass
  }

  // --- sofa (south wall) -----------------------------------------------------------------------------

  private def sofa(kit: ChristmasKit): Unit = ChristmasSoft.sofa(kit)

  // --- side table and lamp (next to the sofa) --------------------------------------------------------

  /** The side table with its lamp, a mug and 2 books. It gives the material of the lamp shade. */
  private def sideTable(kit: ChristmasKit): Obj = {
    val x     = 1.05
    val z     = HZ - 0.85
    val g     = kit.group(x, 0.0, z)
    val _     = kit.cyl(0.3, 0.3, 0.035, kit.wood(ChristmasWood.Walnut, false), 0.0, 0.56, 0.0, g, 28)
    val _     = kit.cyl(0.025, 0.03, 0.54, kit.wood(ChristmasWood.Walnut, true), 0.0, 0.27, 0.0, g, 10)
    val _     = kit.cyl(0.2, 0.22, 0.025, kit.wood(ChristmasWood.Walnut, false), 0.0, 0.012, 0.0, g, 24)
    // The lamp.
    val base  =
      kit.sph(0.1, kit.stdWith(0xe8dccb, 0.35, 0.0, js.Dynamic.literal(envMap = kit.environment)), -0.06, 0.68, 0.08, g)
    val _     = base.scale.set(1.0, 1.15, 1.0)
    val _     = kit.cyl(0.008, 0.008, 0.14, kit.brass, -0.06, 0.83, 0.08, g, 6)
    val glass = shade(0.13, 0.19, 0.24, -0.06, 0.98, 0.08, g)
    kit.addRoomLamp(RoomLamp.Table, x - 0.06, 0.95, z + 0.02, 2.2, 5.5)
    // A click on the shade or on the base turns the lamp on or off.
    kit.pick(
      clickArea(Gl.cylinderGeometry(0.17, 0.23, 0.56, 16), -0.06, 0.84, 0.08, g),
      ChristmasPick.Lamp(RoomLamp.Table)
    )
    // A mug and 2 books.
    val _     = kit.cyl(0.04, 0.035, 0.085, kit.std(0xf4eee2, 0.4), 0.13, 0.62, -0.1, g, 16)
    val hd    = Gl.mesh(Gl.torusGeometry(0.026, 0.007, 6, 12), kit.std(0xf4eee2, 0.4))
    val _     = hd.position.set(0.175, 0.62, -0.1)
    val _     = g.add(hd)
    val b1    = kit.box(0.2, 0.03, 0.14, kit.std(0x23415a, 0.8), 0.1, 0.593, 0.14, g)
    b1.rotation.y = 0.4
    val b2    = kit.box(0.18, 0.025, 0.13, kit.std(0x8e1620, 0.8), 0.1, 0.62, 0.14, g)
    b2.rotation.y = 0.2
    glass
  }

  // --- armchair (south-east corner) ------------------------------------------------------------------

  private def armchair(kit: ChristmasKit): Unit = ChristmasSoft.armchair(kit)
}
