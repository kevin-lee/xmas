package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.{ChristmasRoom, SoftShape}
import kevinlee.xmas.model.Vec3
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** The soft furniture of the room (issue 119): the leather sofa, the velvet
  * armchair, the cushions of the window seat, the pillows and the throws. The cushions and the pillows
  * are soft blocks (`SoftShape`): round shapes that bulge, with a dent where someone sat. A throw
  * hangs in folds. The leather has a grain.
  */
private[three] object ChristmasSoft {

  // scalafix:off DisableSyntax.asInstanceOf

  private val HX: Double = ChristmasRoom.HalfWidth
  private val HZ: Double = ChristmasRoom.HalfDepth
  private val WX: Double = ChristmasRoom.WindowHalfWidth

  /** The side of a soft block that shows the picture of its material. */
  private enum Face {
    case Top
    case Front
  }

  /** The direction of the width of a throw. */
  private enum Across {
    case X
    case Z
  }

  private def soft(
    kit: ChristmasKit,
    shape: SoftShape,
    face: Face,
    material: Obj,
    x: Double,
    y: Double,
    z: Double,
    parent: Obj,
  ): Obj = {
    val geometry = Gl.geometry(SoftShape.mesh(shape)) { at =>
      face match {
        case Face.Top => (at.x / shape.width + 0.5, at.z / shape.depth + 0.5)
        case Face.Front => (at.x / shape.width + 0.5, at.y / shape.height + 0.5)
      }
    }
    val mesh     = Gl.mesh(geometry, material)
    val _        = mesh.position.set(x, y, z)
    kit.add(mesh, parent)
  }

  private def pillow(
    kit: ChristmasKit,
    w: Double,
    h: Double,
    d: Double,
    material: Obj,
    x: Double,
    y: Double,
    z: Double,
    parent: Obj,
  ): Obj = soft(kit, SoftShape.pillow(w, h, d), Face.Front, material, x, y, z, parent)

  /** A throw that lies over an arm or an edge. `path` is the line that it follows from one end to the
    * other, and `width` is its size in the direction `across`. Its 2 ends hang free, so they have
    * deeper folds.
    */
  private def throwOver(
    kit: ChristmasKit,
    path: List[Vec3],
    width: Double,
    across: Across,
    material: Obj,
    parent: Obj,
    seed: Int,
  ): Obj = {
    val curve     = Gl.curve(path)
    val phase     = kit.random(seed).next() * 6.0
    val along     = 26
    val wide      = 12
    val positions = js.Array[Double]()
    val uvs       = js.Array[Double]()
    val indices   = js.Array[Int]()
    val point     = Gl.vector3(0.0, 0.0, 0.0)
    (0 to along).foreach { i =>
      val f   = i.toDouble / along.toDouble
      val _   = curve.getPointAt(f, point)
      val px  = point.x.asInstanceOf[Double]
      val py  = point.y.asInstanceOf[Double]
      val pz  = point.z.asInstanceOf[Double]
      val end = math.pow(math.abs(f - 0.5) * 2.0, 2.0)
      (0 to wide).foreach { j =>
        val g      = j.toDouble / wide.toDouble - 0.5
        val fold   = math.sin(g * 15.0 + phase + f * 2.0) * (0.006 + end * 0.022)
        val offset = g * width * (1.0 - end * 0.06)
        val lift   = math.sin(g * 9.0 + f * 7.0) * 0.004
        val _      = across match {
          case Across.Z => positions.push(px + fold, py + lift, pz + offset)
          case Across.X => positions.push(px + offset, py + lift, pz + fold)
        }
        val _      = uvs.push(f, j.toDouble / wide.toDouble)
      }
    }
    for {
      i <- 0 until along
      j <- 0 until wide
    } {
      val a = i * (wide + 1) + j
      val b = a + wide + 1
      val _ = indices.push(a, b, a + 1, a + 1, b, b + 1)
    }
    val geometry  = Gl.bufferGeometry()
    val _         = geometry.setAttribute("position", Gl.floatAttribute(Gl.floats(positions), 3))
    val _         = geometry.setAttribute("uv", Gl.floatAttribute(Gl.floats(uvs), 2))
    val _         = geometry.setIndex(indices)
    val _         = geometry.computeVertexNormals()
    kit.add(Gl.mesh(geometry, material), parent)
  }

  /** Cloth that shows on both sides, for a throw. */
  private def cloth(kit: ChristmasKit, texture: Obj, repeatX: Double, repeatY: Double, colour: Int): Obj = {
    val material = kit.fabric(texture, repeatX, repeatY, colour)
    material.side = Gl.DoubleSide
    material
  }

  /** Leather: small cells with dark lines between them, under a thin clear coat. */
  private def leather(kit: ChristmasKit): Obj = {
    val (element, g) = kit.canvas(256, 256)
    val r            = kit.random(515)
    g.fillStyle = "#303030"
    g.fillRect(0.0, 0.0, 256.0, 256.0)
    (0 until 2600).foreach { _ =>
      val x    = r.next() * 256.0
      val y    = r.next() * 256.0
      val size = 2.5 + r.next() * 4.0
      g.fillStyle = "rgba(255,255,255," + (0.35 + r.next() * 0.4).toString + ")"
      g.beginPath()
      val _    =
        g.asInstanceOf[js.Dynamic].ellipse(x, y, size, size * (0.6 + r.next() * 0.5), r.next() * 3.0, 0.0, 6.283)
      g.fill()
    }
    val grain        = ChristmasSurface.normalMap(kit, element, 1.6)
    val _            = grain.repeat.set(5.0, 5.0)
    Gl.physical(
      js.Dynamic
        .literal(
          color = 0x66381f,
          roughness = 0.46,
          clearcoat = 0.25,
          clearcoatRoughness = 0.5,
          normalMap = grain,
          normalScale = Gl.vector2(0.55, 0.55),
          envMap = kit.environment,
          envMapIntensity = 0.4,
        )
    )
  }

  private def legs(kit: ChristmasKit, g: Obj, x: Double, z: Double, bottom: Double): Unit =
    List((-1.0, -1.0), (1.0, -1.0), (-1.0, 1.0), (1.0, 1.0)).foreach {
      case (qx, qz) =>
        val _ = kit.cyl(0.025, bottom, 0.12, kit.wood(ChristmasWood.Dark, true), qx * x, 0.06, qz * z, g, 8)
    }

  /** The leather sofa at the south wall, with 3 pillows and a plaid throw over its left arm. */
  def sofa(kit: ChristmasKit): Unit = {
    val g    = kit.group(-0.75, 0.0, HZ - 0.9)
    val skin = leather(kit)
    val w    = 2.3
    val _    = soft(kit, SoftShape.block(w, 0.3, 0.95, 0.3, 0.22), Face.Top, skin, 0.0, 0.26, 0.0, g)
    val _    = soft(kit, SoftShape.block(w, 0.66, 0.28, 0.4, 0.25), Face.Top, skin, 0.0, 0.62, 0.34, g)
    // 2 seat cushions and 2 back cushions. Someone sat on the left seat.
    List((-0.53, 0.03), (0.53, 0.012)).foreach {
      case (x, sag) =>
        val seat = SoftShape.block(1.08, 0.2, 0.76, 0.62, 0.3).copy(sag = sag, wrinkle = 0.003)
        val _    = soft(kit, seat, Face.Top, skin, x, 0.5, -0.07, g)
        val back = soft(kit, SoftShape.block(1.06, 0.5, 0.27, 0.6, 0.34), Face.Front, skin, x, 0.8, 0.19, g)
        back.rotation.x = 0.2
    }
    // each arm, with a rolled top
    List(-1.0, 1.0).foreach { s =>
      val _ = soft(kit, SoftShape.block(0.3, 0.5, 0.98, 0.4, 0.3), Face.Top, skin, s * (w / 2.0 + 0.07), 0.4, 0.0, g)
      val _ =
        soft(kit, SoftShape.block(0.36, 0.22, 1.02, 0.95, 0.3), Face.Top, skin, s * (w / 2.0 + 0.08), 0.66, 0.0, g)
    }
    legs(kit, g, w / 2.0 - 0.05, 0.38, 0.02)
    val p1   = pillow(kit, 0.48, 0.46, 0.2, kit.fabric(kit.knitTexture, 2.0, 2.0), -0.74, 0.8, 0.05, g)
    val _    = p1.rotation.set(0.28, 0.25, 0.06)
    val p2   = pillow(kit, 0.46, 0.44, 0.2, kit.fabric(kit.plaid(Plaid.Green), 1.6, 1.6), 0.8, 0.79, 0.05, g)
    val _    = p2.rotation.set(0.28, -0.3, -0.05)
    val p3   = pillow(kit, 0.4, 0.38, 0.17, kit.std(0xa8141e, 0.95), 0.44, 0.75, -0.02, g)
    val _    = p3.rotation.set(0.34, -0.1, 0.12)
    val x0   = -(w / 2.0 + 0.08)
    val over = throwOver(
      kit,
      List(
        Vec3(x0 - 0.2, 0.3, 0.0),
        Vec3(x0 - 0.19, 0.55, 0.0),
        Vec3(x0 - 0.13, 0.76, 0.0),
        Vec3(x0, 0.785, 0.0),
        Vec3(x0 + 0.13, 0.76, 0.0),
        Vec3(x0 + 0.17, 0.62, 0.0),
        Vec3(x0 + 0.2, 0.53, 0.0),
      ),
      0.66,
      Across.Z,
      cloth(kit, kit.plaid(Plaid.Red), 3.0, 2.0, 0xffffff),
      g,
      11,
    )
    over.position.z = -0.06
  }

  /** The velvet armchair in the south-east corner, with a pillow and a knitted throw over one arm. */
  def armchair(kit: ChristmasKit): Unit = {
    val g      = kit.group(HX - 1.0, 0.0, HZ - 0.95, -2.35)
    val velvet = Gl.physical(
      js.Dynamic
        .literal(
          color = 0x5a1a28,
          roughness = 0.92,
          sheen = 1.0,
          sheenRoughness = 0.45,
          sheenColor = Gl.colourOf(0xd07a8c),
        )
    )
    val _      = soft(kit, SoftShape.block(0.84, 0.28, 0.8, 0.3, 0.25), Face.Top, velvet, 0.0, 0.26, 0.0, g)
    val _      =
      soft(kit, SoftShape.block(0.64, 0.19, 0.64, 0.62, 0.32).copy(sag = 0.025), Face.Top, velvet, 0.0, 0.47, 0.04, g)
    val back   = soft(kit, SoftShape.block(0.84, 0.78, 0.24, 0.5, 0.3), Face.Front, velvet, 0.0, 0.73, -0.33, g)
    back.rotation.x = -0.14
    val pad    = soft(kit, SoftShape.block(0.6, 0.5, 0.16, 0.7, 0.36), Face.Front, velvet, 0.0, 0.82, -0.22, g)
    pad.rotation.x = -0.16
    List(-1.0, 1.0).foreach { s =>
      val _ = soft(kit, SoftShape.block(0.2, 0.42, 0.8, 0.4, 0.3), Face.Top, velvet, s * 0.4, 0.42, 0.0, g)
      val _ = soft(kit, SoftShape.block(0.25, 0.18, 0.84, 0.95, 0.3), Face.Top, velvet, s * 0.41, 0.64, 0.0, g)
    }
    legs(kit, g, 0.33, 0.32, 0.018)
    val p      = pillow(kit, 0.42, 0.4, 0.17, kit.fabric(kit.plaid(Plaid.Cream), 1.6, 1.6), 0.02, 0.7, -0.1, g)
    p.rotation.x = -0.3
    val _      = throwOver(
      kit,
      List(
        Vec3(0.56, 0.3, 0.0),
        Vec3(0.555, 0.52, 0.0),
        Vec3(0.5, 0.72, 0.0),
        Vec3(0.41, 0.745, 0.0),
        Vec3(0.32, 0.72, 0.0),
        Vec3(0.28, 0.6, 0.0),
      ),
      0.7,
      Across.Z,
      cloth(kit, kit.knitTexture, 4.0, 3.0, 0xd9cdb8),
      g,
      23,
    )
  }

  /** The soft things of the window seat in its group: 4 cushions next to each other, 5 pillows and a
    * throw over the front edge.
    */
  def windowSeat(kit: ChristmasKit, seat: Obj): Unit = {
    val navy = kit.fabric(kit.plaid(Plaid.Navy), 9.0, 1.4)
    (0 until 4).foreach { i =>
      val cushion = SoftShape
        .block(WX * 2.0 / 4.0 + 0.02, 0.13, 0.6, 0.6, 0.3)
        .copy(sag = if (i === 1) 0.02 else 0.008, wrinkle = 0.002)
      val _       = soft(kit, cushion, Face.Top, navy, -WX + (i.toDouble + 0.5) * WX * 2.0 / 4.0, 0.535, 0.0, seat)
    }
    List(
      (-1.85, kit.plaid(Plaid.Red), 0.3),
      (-1.45, kit.knitTexture, -0.2),
      (1.5, kit.plaid(Plaid.Green), 0.25),
      (1.9, kit.plaid(Plaid.Cream), -0.3),
      (0.2, kit.plaid(Plaid.Red), 0.1),
    ).zipWithIndex.foreach {
      case ((x, texture, turn), i) =>
        val made =
          pillow(kit, 0.44, 0.44, 0.18, kit.fabric(texture, 1.6, 1.6), x, 0.8, -0.13 + (i % 2).toDouble * 0.03, seat)
        val _    = made.rotation.set(-0.32, turn, if (i % 2 === 1) 0.08 else -0.06)
    }
    val _    = throwOver(
      kit,
      List(
        Vec3(-0.55, 0.615, -0.26),
        Vec3(-0.56, 0.62, 0.0),
        Vec3(-0.57, 0.615, 0.26),
        Vec3(-0.575, 0.585, 0.345),
        Vec3(-0.58, 0.42, 0.372),
        Vec3(-0.585, 0.24, 0.378),
      ),
      0.62,
      Across.X,
      cloth(kit, kit.plaid(Plaid.Red), 3.0, 2.4, 0xffffff),
      seat,
      37,
    )
  }

  // scalafix:on DisableSyntax.asInstanceOf
}
