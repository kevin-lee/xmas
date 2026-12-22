package kevinlee.xmas.three

import kevinlee.xmas.room.{ChristmasGlow, ChristmasPick, ChristmasRoom}
import kevinlee.xmas.room.ButtonGlow
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** The record console of the room at the south part of the west wall: the
  * cabinet with the records, the sleeves that lean on the wall, the turntable with its record,
  * tonearm and dust cover, the 2 speakers, and the small wreath over it.
  *
  * The visitor can click the turntable. The record turns and the tonearm moves in while the music
  * plays. The turntable glows with a slow pulse, so that the visitor sees that a click on it does
  * something, and it glows more while the pointer is on it.
  */
private[three] object ChristmasConsole {

  private val HX: Double = ChristmasRoom.HalfWidth

  /** The z of the middle of the console. */
  private val CZ: Double = 1.55

  /** The length, the depth and the height of the top of the console. */
  private val W: Double   = 1.9
  private val D: Double   = 0.5
  private val Top: Double = 0.74

  def build(kit: ChristmasKit): Unit = {
    val g     = kit.group(-HX + 0.27, 0.0, CZ)
    cabinet(kit, g)
    records(kit, g)
    sleeve(kit, g, "#8e1620", "#f0d9a0", W / 2.0 + 0.2, 0.22)
    sleeve(kit, g, "#1e2c4c", "#e6dcc6", W / 2.0 + 0.26, 0.3)
    sleeve(kit, g, "#2c5a3c", "#d9a441", W / 2.0 + 0.33, 0.36)
    val parts = turntable(kit, g)
    speakers(kit, g)
    // The part that a click finds.
    val pick  = Gl.mesh(Gl.boxGeometry(0.5, 0.42, 0.56), Gl.basic(js.Dynamic.literal(visible = false)))
    val _     = pick.position.set(0.02, Top + 0.2, 0.0)
    val _     = g.add(pick)
    kit.pick(pick, ChristmasPick.Turntable)
    // The warm glow: a soft light round the turntable, and a smaller and stronger one close to it.
    val wide  = kit.glow(GlowColour, 1.5, 0.12, Top + 0.16, 0.0, g, 0.0)
    val near  = kit.glow(GlowColour, 0.7, 0.14, Top + 0.1, -0.02, g, 0.0)
    animate(kit, parts, List(wide.material -> 0.75, near.material -> 1.0))
    // A small wreath over the console.
    val _     = kit.greenery.wreath(-HX + 0.02, 1.86, CZ, math.Pi / 2.0, 0.3, 45)
  }

  /** The cabinet of walnut with its legs and its 2 sliding doors. */
  private def cabinet(kit: ChristmasKit, g: Obj): Unit = {
    val wd  = kit.wood(ChristmasWood.Walnut, false)
    val wdV = kit.wood(ChristmasWood.Walnut, true)
    val mid = (Top + 0.26) / 2.0
    val _   = kit.box(D, 0.035, W, wd, 0.0, Top - 0.018, 0.0, g)
    val _   = kit.box(D, 0.035, W, wd, 0.0, 0.26, 0.0, g)
    List(-W / 2.0 + 0.018, -0.32, 0.32, W / 2.0 - 0.018).foreach { z =>
      val _ = kit.box(D, Top - 0.26, 0.035, wdV, 0.0, mid, z, g)
    }
    val _   = kit.box(0.02, Top - 0.26, W, kit.std(0x2a1810, 0.8), -D / 2.0 + 0.01, mid, 0.0, g)
    List((-1.0, -1.0), (1.0, -1.0), (-1.0, 1.0), (1.0, 1.0)).foreach {
      case (qx, qz) =>
        val leg = kit.cyl(0.022, 0.014, 0.25, wdV, qx * (D / 2.0 - 0.06), 0.125, qz * (W / 2.0 - 0.1), g, 10)
        leg.rotation.z = qx * 0.08
    }
    // The sliding doors at the 2 ends. The records are in the middle.
    List(-1.0, 1.0).foreach { s =>
      val _    = kit.box(0.02, Top - 0.32, 0.58, kit.wood(ChristmasWood.Oak, true), D / 2.0 - 0.02, mid, s * 0.63, g)
      val knob = kit.cyl(0.012, 0.012, 0.012, kit.brass, D / 2.0, mid, s * 0.42, g, 10)
      knob.rotation.z = math.Pi / 2.0
    }
  }

  /** The spines of 44 records in the middle of the cabinet. */
  private def records(kit: ChristmasKit, g: Obj): Unit = {
    val r     = kit.random(1984)
    val spine =
      Vector(0xb3121d, 0x1e2c4c, 0xd9a441, 0x2c5a3c, 0xe6dcc6, 0x5a3420, 0x7a3c64, 0xc96a2a, 0x23415a, 0xefe6d4)
    (0 until 44).foreach { i =>
      val z      = -0.29 + i.toDouble * 0.0134
      val colour = spine((r.next() * spine.length.toDouble).toInt)
      val x      = -0.02 + r.next() * 0.02
      val m      = kit.box(0.33, 0.33, 0.01, kit.std(colour, 0.7), x, 0.45, z, g, Shadow.Receive)
      m.rotation.x = (r.next() - 0.5) * 0.03
    }
  }

  /** A record sleeve that leans on the wall next to the console, with a picture on its 2 faces. */
  private def sleeve(kit: ChristmasKit, g: Obj, col: String, col2: String, z: Double, lean: Double): Unit = {
    val tex    = kit.ctex(128, 128, Wrap.Repeat) { (gg, ww, hh) =>
      gg.fillStyle = col
      gg.fillRect(0.0, 0.0, ww, hh)
      gg.fillStyle = col2
      gg.beginPath()
      gg.arc(64.0, 70.0, 34.0, 0.0, 6.283)
      gg.fill()
      gg.fillStyle = col
      gg.beginPath()
      gg.arc(64.0, 70.0, 12.0, 0.0, 6.283)
      gg.fill()
      gg.fillStyle = col2
      gg.fillRect(12.0, 12.0, 60.0, 8.0)
    }
    val colour = CanvasPaint.number(col)
    val m      = kit.box(
      0.012,
      0.315,
      0.315,
      kit.materials(
        kit.stdWith(0xffffff, 0.6, 0.0, js.Dynamic.literal(map = tex)),
        kit.stdWith(0xffffff, 0.6, 0.0, js.Dynamic.literal(map = tex)),
        kit.std(colour, 0.6),
        kit.std(colour, 0.6),
        kit.std(colour, 0.6),
        kit.std(colour, 0.6),
      ),
      -0.1,
      0.16,
      z,
      g,
    )
    m.rotation.z = lean
  }

  /** The label and the grooves of the record. */
  private def recordLabel(gg: CanvasPaint.Ctx, ww: Double, hh: Double): Unit = {
    gg.fillStyle = "#0c0c0d"
    gg.fillRect(0.0, 0.0, ww, hh)
    LazyList.iterate(96.0)(_ + 2.2).takeWhile(_ < 250.0).foreach { rad =>
      gg.strokeStyle = "rgba(255,255,255," + (0.02 + ((rad * 7.0) % 9.0) / 120.0).toString + ")"
      gg.lineWidth = 0.8
      gg.beginPath()
      gg.arc(256.0, 256.0, rad, 0.0, 6.283)
      gg.stroke()
    }
    List(128.0, 176.0, 214.0).foreach { rad =>
      gg.strokeStyle = "rgba(0,0,0,0.9)"
      gg.lineWidth = 3.0
      gg.beginPath()
      gg.arc(256.0, 256.0, rad, 0.0, 6.283)
      gg.stroke()
    }
    gg.fillStyle = "#b3121d"
    gg.beginPath()
    gg.arc(256.0, 256.0, 86.0, 0.0, 6.283)
    gg.fill()
    gg.fillStyle = "#f0d9a0"
    gg.beginPath()
    gg.arc(256.0, 256.0, 74.0, math.Pi, 0.0)
    gg.fill()
    gg.fillStyle = "#5a1018"
    gg.font = "700 22px Georgia, serif"
    gg.textAlign = "center"
    gg.fillText("ATELIER", 256.0, 232.0)
    gg.fillStyle = "#f0d9a0"
    gg.font = "700 15px Georgia, serif"
    gg.fillText("CHRISTMAS", 256.0, 292.0)
    gg.fillText("33 RPM", 256.0, 314.0)
    gg.fillStyle = "#d8d8dc"
    gg.beginPath()
    gg.arc(256.0, 256.0, 8.0, 0.0, 6.283)
    gg.fill()
  }

  /** The colour of the glow of the turntable. */
  private val GlowColour: Int = 0xffb050

  /** The parts of the turntable that change: the record, the group of the tonearm, the LED, and the
    * materials of the base and of the plate, which glow.
    */
  final private case class Turntable(record: Obj, arm: Obj, led: Obj, base: Obj, plate: Obj)

  /** The turntable on the console. */
  private def turntable(kit: ChristmasKit, g: Obj): Turntable = {
    val tt     = kit.group(0.02, Top, 0.0, 0.0, g)
    // The base has its own material, because it glows: the other oak things do not.
    val oak    = kit.woodTexture(ChristmasWood.Oak)
    val base   = kit.stdWith(
      0xffffff,
      0.62,
      0.0,
      js.Dynamic.literal(map = oak, emissive = GlowColour, emissiveMap = oak, emissiveIntensity = 0.0),
    )
    val _      = kit.box(0.38, 0.06, 0.46, base, 0.0, 0.03, 0.0, tt)
    val plate  = kit.stdWith(
      0x1c1a18,
      0.45,
      0.6,
      js.Dynamic.literal(envMap = kit.environment, emissive = GlowColour, emissiveIntensity = 0.0),
    )
    val _      = kit.box(0.36, 0.006, 0.44, plate, 0.0, 0.063, 0.0, tt)
    val _      = kit.cyl(0.152, 0.152, 0.022, kit.shiny(0xc8c8cc, 0.35), 0.015, 0.077, -0.045, tt, 40)
    val recTex = kit.ctex(512, 512, Wrap.Clamp)(recordLabel)
    val side   = kit.std(0x0c0c0d, 0.3)
    val record = Gl.mesh(
      Gl.cylinderGeometry(0.148, 0.148, 0.004, 48),
      kit.materials(
        side,
        kit.stdWith(
          0xffffff,
          0.32,
          0.1,
          js.Dynamic.literal(map = recTex, envMap = kit.environment, envMapIntensity = 0.7),
        ),
        side,
      ),
    )
    val _      = record.position.set(0.015, 0.091, -0.045)
    val _      = kit.add(record, tt)
    val _      = kit.cyl(0.004, 0.004, 0.02, kit.shiny(0xdddddd, 0.2), 0.015, 0.1, -0.045, tt, 8)
    // The tonearm turns on a pivot at the back right corner.
    val arm    = kit.group(-0.125, 0.095, 0.165, 0.0, tt)
    val _      =
      kit.cyl(0.022, 0.026, 0.05, kit.shiny(0xb8b8bc, 0.3), 0.0, -0.005, 0.0, tt, 16).position.set(-0.125, 0.09, 0.165)
    val tube   = kit.cyl(0.0045, 0.0045, 0.25, kit.shiny(0xd8d8dc, 0.25), 0.0, 0.03, -0.105, arm, 8)
    tube.rotation.x = math.Pi / 2.0
    val _      = kit.box(0.022, 0.012, 0.04, kit.black, 0.0, 0.026, -0.24, arm)
    val weight = kit.cyl(0.014, 0.014, 0.04, kit.shiny(0x88888c, 0.3), 0.0, 0.03, 0.05, arm, 12)
    weight.rotation.x = math.Pi / 2.0
    val _      = kit.cyl(0.016, 0.016, 0.012, kit.shiny(0xc8c8cc, 0.3), 0.14, 0.07, 0.18, tt, 16)
    val led    = kit.sph(0.006, Gl.basic(js.Dynamic.literal(color = 0xff5030)), 0.14, 0.068, 0.12, tt)
    // The dust cover is open.
    val cover  = Gl.mesh(
      Gl.boxGeometry(0.012, 0.36, 0.46),
      Gl.physical(
        js.Dynamic
          .literal(
            color = 0xcfd8e0,
            transparent = true,
            opacity = 0.2,
            roughness = 0.08,
            envMap = kit.environment,
            envMapIntensity = 1.0,
          )
      ),
    )
    val _      = cover.position.set(-0.24, 0.2, 0.0)
    cover.rotation.z = 0.32
    val _      = tt.add(cover)
    Turntable(record, arm, led, base, plate)
  }

  /** The factor of the glow of the dark plate. It is metal, so it needs less light than the base. */
  private val PlateGlow: Double = 0.35

  /** The record turns and the tonearm moves in while the music plays. The LED shows the state. The
    * base, the plate and the halos glow with a slow pulse, and more while the pointer is on the
    * turntable. `halos` has the material of each halo with the factor of its light.
    */
  private def animate(kit: ChristmasKit, parts: Turntable, halos: List[(Obj, Double)]): Unit = {
    // Mutable interop state of the animation, as in the design.
    // scalafix:off DisableSyntax.var
    var spin: Double = 0.0
    var armA: Double = 0.0
    var face: Double = 0.0
    var halo: Double = 0.0
    // scalafix:on DisableSyntax.var
    kit.onFrame { (seconds, dt, _) =>
      val on      = kit.music
      if (on && !kit.still) spin += dt * 3.49 else ()
      parts.record.rotation.y = -spin
      armA += ((if (on) 0.36 else 0.02) - armA) * math.min(1.0, dt * 3.0)
      parts.arm.rotation.y = armA
      val _       = parts.led.material.color.set(if (on) 0x50ff70 else 0xff5030)
      val pointed = kit.pointed.contains(ChristmasPick.Turntable)
      val pulse   = ButtonGlow.pulse(seconds, ChristmasGlow.TurntableSpeed, kit.still)
      val glow    = ChristmasGlow.Turntable.at(pulse, pointed)
      // The light follows the pointer softly. With reduced motion it is there at once.
      val follow  = if (kit.still) 1.0 else math.min(1.0, dt * 6.0)
      face += (glow.face - face) * follow
      halo += (glow.halo - halo) * follow
      parts.base.emissiveIntensity = face
      parts.plate.emissiveIntensity = face * PlateGlow
      halos.foreach { case (material, factor) => material.opacity = halo * factor }
    }
  }

  /** The 2 speakers at the 2 ends of the console. */
  private def speakers(kit: ChristmasKit, g: Obj): Unit = {
    val cloth = kit.std(0x2a2622, 1.0)
    val cab   = kit.wood(ChristmasWood.Walnut, true)
    List(-1.0, 1.0).foreach { s =>
      val sp     = kit.group(0.0, Top, s * 0.7, s * -0.18, g)
      val _      = kit.box(0.24, 0.36, 0.22, cab, 0.0, 0.18, 0.0, sp)
      val _      = kit.box(0.01, 0.32, 0.18, cloth, 0.121, 0.18, 0.0, sp, Shadow.Receive)
      val woofer = kit.cyl(0.062, 0.062, 0.006, kit.std(0x141210, 0.5), 0.128, 0.13, 0.0, sp, 20)
      woofer.rotation.z = math.Pi / 2.0
      val tweet  = kit.cyl(0.026, 0.026, 0.006, kit.std(0x141210, 0.5), 0.128, 0.27, 0.0, sp, 16)
      tweet.rotation.z = math.Pi / 2.0
    }
  }
}
