package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.ChristmasRoom
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** The sizes and the helpers that all files of the hall of the room use.
  *
  * The hall is behind the open south side of the living room. It goes from [[Z0]] to [[Z1]], where
  * the front door is.
  */
private[three] object ChristmasHallKit {

  val HX: Double = ChristmasRoom.HalfWidth
  val HZ: Double = ChristmasRoom.HalfDepth
  val H: Double  = ChristmasRoom.Height

  /** The start and the end of the hall, its middle and its length. */
  val Z0: Double    = ChristmasRoom.HallStart
  val Z1: Double    = ChristmasRoom.HallEnd
  val ZM: Double    = (Z0 + Z1) / 2.0
  val DEPTH: Double = Z1 - Z0

  /** The colour of the plaster of the walls, and the top of the stair well. */
  val Wall: Int   = 0xf1e4cc
  val TOP: Double = 5.7

  /** The kitchen floor: west of KX, south of KZ. */
  val KX: Double = -1.7
  val KZ: Double = 10.2

  /** The stairs: east of VX, south of VZ. */
  val VX: Double = 3.35
  val VZ: Double = 11.4

  /** The side hallway to the bathroom: from BZ0 to BZ1, to its end at BX, and the top of its opening. */
  val BZ0: Double = 4.75
  val BZ1: Double = 5.95
  val BX: Double  = -HX - 2.6
  val BH: Double  = 2.25

  /** The middle of the double doors of the other room, on the east wall. */
  val RZ: Double = 7.7

  /** The middle of the south wall. */
  val SW: Double = Z1 + 0.1

  /** The kitchen window in the south wall: its left x, its right x, its bottom and its top. */
  val KW: Vector[Double] = Vector(-3.9, -2.5, 1.05, 2.1)

  /** Half of the width and the height of the opening of the front door. */
  val DW: Double = 1.0
  val DH: Double = 2.3

  /** Plaster for a wall of `w` by `h` metres. */
  def plaster(kit: ChristmasKit, w: Double, h: Double): Obj =
    kit.stdWith(
      Wall,
      0.95,
      0.0,
      js.Dynamic.literal(map = kit.tiled(kit.plasterTexture, math.max(0.3, w / 2.2), math.max(0.3, h / 2.2))),
    )

  /** The panels of a door in a base colour, with dark edges and light middles. */
  def doorTex(kit: ChristmasKit, base: String, dark: String, light: String): Obj =
    kit.ctex(256, 512, Wrap.Clamp) { (g, w, h) =>
      g.fillStyle = base
      g.fillRect(0.0, 0.0, w, h)
      List(
        (28.0, 28.0, 88.0, 150.0),
        (140.0, 28.0, 88.0, 150.0),
        (28.0, 206.0, 88.0, 130.0),
        (140.0, 206.0, 88.0, 130.0),
        (28.0, 364.0, 200.0, 120.0),
      ).foreach {
        case (x, y, pw, ph) =>
          g.fillStyle = dark
          g.fillRect(x, y, pw, ph)
          g.fillStyle = light
          g.fillRect(x + 8.0, y + 8.0, pw - 16.0, ph - 16.0)
          g.strokeStyle = "rgba(255,255,255,0.14)"
          g.lineWidth = 2.0
          g.strokeRect(x + 8.0, y + 8.0, pw - 16.0, ph - 16.0)
      }
    }

  /** A door leaf. `face` is the side of the box that shows the panels (0 +x, 1 -x, 4 +z, 5 -z). */
  def leaf(
    kit: ChristmasKit,
    w: Double,
    h: Double,
    d: Double,
    tex: Obj,
    edge: Int,
    face: Int,
    x: Double,
    y: Double,
    z: Double,
  ): Obj = {
    val e     = kit.std(edge, 0.5)
    val panel = kit.stdWith(0xffffff, 0.42, 0.0, js.Dynamic.literal(map = tex))
    val sides = (0 until 6).map(index => if (index === face) panel else e)
    kit.box(w, h, d, kit.materials(sides*), x, y, z)
  }

  /** A wall lamp at (`x`, `y`, `z`) whose shade points along (`dx`, `dz`). */
  def sconce(kit: ChristmasKit, x: Double, y: Double, z: Double, dx: Double, dz: Double): Unit = {
    val _     = kit.box(0.05, 0.16, 0.05, kit.brass, x, y - 0.1, z)
    val shade = Gl.mesh(
      Gl.cylinderGeometry(0.05, 0.085, 0.16, 16, open = true),
      Gl.standard(
        js.Dynamic
          .literal(
            color = 0xf2e2c4,
            roughness = 0.9,
            side = Gl.DoubleSide,
            emissive = 0xffc880,
            emissiveIntensity = 1.6,
          )
      ),
    )
    val _     = shade.position.set(x + dx * 0.09, y, z + dz * 0.09)
    val _     = kit.scene.add(shade)
    val _     = kit.glow(0xffb860, 0.55, x + dx * 0.1, y, z + dz * 0.1, kit.scene, 0.7)
  }

  /** A flat rectangle of `w` by `d` on the floor, with its middle at (`x`, `y`, `z`). It takes shadows. */
  def rug(kit: ChristmasKit, w: Double, d: Double, material: Obj, x: Double, y: Double, z: Double): Obj = {
    val mesh = Gl.mesh(Gl.planeGeometry(w, d), material)
    mesh.rotation.x = -math.Pi / 2.0
    val _    = mesh.position.set(x, y, z)
    kit.add(mesh, kit.scene, Shadow.Receive)
  }

  /** A cone with its middle at (`x`, `y`, `z`) in the room, with both shadows. */
  def cone(
    kit: ChristmasKit,
    radius: Double,
    height: Double,
    segments: Int,
    material: Obj,
    x: Double,
    y: Double,
    z: Double
  ): Obj = {
    val mesh = Gl.mesh(Gl.coneGeometry(radius, height, segments), material)
    val _    = mesh.position.set(x, y, z)
    kit.add(mesh, kit.scene)
  }
}
