package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.{TreeBoughs, TreeShape}
import kevinlee.xmas.three.Gl.Obj
import kevinlee.xmas.three.CanvasPaint.Ctx

import scala.scalajs.js

/** The branches of the Christmas tree (issue 119): the sprigs of fir as one instanced mesh, the limbs
  * of wood as another, and the trunk. `TreeBoughs.layout` gives the place of each sprig and each limb.
  */
private[three] object ChristmasBoughs {

  /** One bough from above: a twig with side twigs, and many thin needles that are dark at the twig
    * and light at the tip. It goes from the left (its base) to the right (its tip).
    */
  private def paint(g: Ctx, w: Double, h: Double): Unit = {
    val r     = new RoomRandom(4242)
    val mid   = h / 2.0
    g.clearRect(0.0, 0.0, w, h)
    g.lineCap = "round"
    val dark  = Vector("#0f2a17", "#14351c", "#1a4222")
    val light = Vector("#2c6332", "#3a7a3c", "#4b8c46", "#62a056")
    def needles(x0: Double, y0: Double, x1: Double, y1: Double, length: Double, count: Int): Unit = {
      val dx    = x1 - x0
      val dy    = y1 - y0
      val angle = math.atan2(dy, dx)
      (0 until count).foreach { i =>
        val k    = i.toDouble / count.toDouble
        val px   = x0 + dx * k
        val py   = y0 + dy * k
        val side = if (i % 2 === 1) 1.0 else -1.0
        val turn = angle + side * (0.5 + r.next() * 0.4)
        val long = length * (0.7 + r.next() * 0.5) * (1.0 - k * 0.3)
        val ex   = px + math.cos(turn) * long
        val ey   = py + math.sin(turn) * long
        g.strokeStyle = dark(r.below(3))
        g.lineWidth = 3.2 + r.next() * 1.4
        g.beginPath()
        g.moveTo(px, py)
        g.lineTo(ex, ey)
        g.stroke()
        g.strokeStyle = light(math.min(3, (r.next() * 3.0 + k * 1.6).toInt))
        g.lineWidth = 1.5 + r.next() * 1.0
        g.beginPath()
        g.moveTo(px + (ex - px) * 0.3, py + (ey - py) * 0.3 - 1.0)
        g.lineTo(ex, ey - 1.0)
        g.stroke()
      }
    }
    (0 until 20).foreach { i =>
      val k      = i.toDouble / 20.0
      val x      = 30.0 + k * 850.0
      val side   = if (i % 2 === 1) 1.0 else -1.0
      val length = (215.0 - k * 150.0) * (0.85 + r.next() * 0.3)
      val angle  = side * (0.62 + r.next() * 0.22)
      val x1     = x + math.cos(angle) * length
      val y1     = mid + math.sin(angle) * length
      g.strokeStyle = "#3a2a18"
      g.lineWidth = 5.0
      g.beginPath()
      g.moveTo(x, mid)
      g.lineTo(x1, y1)
      g.stroke()
      needles(x, mid, x1, y1, 34.0, math.round(length / 3.6).toInt)
      // a small twig on each side twig
      val tx     = x + math.cos(angle) * length * 0.5
      val ty     = mid + math.sin(angle) * length * 0.5
      val turn   = angle - side * 0.7
      val small  = length * 0.38
      needles(tx, ty, tx + math.cos(turn) * small, ty + math.sin(turn) * small, 26.0, math.round(small / 3.6).toInt)
    }
    g.strokeStyle = "#3a2a18"
    g.lineWidth = 8.0
    g.beginPath()
    g.moveTo(6.0, mid)
    g.lineTo(940.0, mid)
    g.stroke()
    needles(6.0, mid, 1000.0, mid, 42.0, 230)
  }

  /** 3 cards for one bough: 2 that lie almost flat in a low V, and a narrow one that stands up. Each
    * card has both windings, and its directions point up, so that both sides take the light in the
    * same way.
    */
  private def cards(): Obj = {
    val positions = js.Array[Double]()
    val uvs       = js.Array[Double]()
    val normals   = js.Array[Double]()
    val indices   = js.Array[Int]()
    List((0.3, 1.0), (-0.3, 1.0), (math.Pi / 2.0, 0.42)).zipWithIndex.foreach {
      case ((roll, width), k) =>
        val cy = math.sin(roll) * 0.5 * width
        val cz = math.cos(roll) * 0.5 * width
        val o  = k * 4
        val v0 = 0.5 - width / 2.0
        val v1 = 0.5 + width / 2.0
        val _  = positions.push(0.0, -cy, -cz, 1.0, -cy, -cz, 1.0, cy, cz, 0.0, cy, cz)
        val _  = uvs.push(0.0, v0, 1.0, v0, 1.0, v1, 0.0, v1)
        (0 until 4).foreach { _ =>
          val _ = normals.push(0.3, 0.95, 0.0)
        }
        val _  = indices.push(o, o + 1, o + 2, o, o + 2, o + 3, o, o + 2, o + 1, o, o + 3, o + 2)
    }
    val geometry  = Gl.bufferGeometry()
    val _         = geometry.setAttribute("position", Gl.floatAttribute(Gl.floats(positions), 3))
    val _         = geometry.setAttribute("uv", Gl.floatAttribute(Gl.floats(uvs), 2))
    val _         = geometry.setAttribute("normal", Gl.floatAttribute(Gl.floats(normals), 3))
    val _         = geometry.setIndex(indices)
    geometry
  }

  /** Builds the branches in the group of the tree. */
  def build(kit: ChristmasKit, tree: Obj): Unit = {
    val boughs   = TreeBoughs.layout(TreeBoughs.Seed)
    val material = Gl.standard(
      js.Dynamic
        .literal(
          map = kit.ctex(1024, 512, Wrap.Clamp)(paint),
          alphaTest = 0.36,
          alphaToCoverage = true,
          roughness = 0.8,
          emissive = 0x16301a,
          emissiveIntensity = 0.14,
        )
    )
    val sprigs   = Gl.instancedMesh(cards(), material, boughs.sprigs.length)
    val dummy    = Gl.object3d()
    dummy.rotation.order = "YZX"
    val colour   = Gl.colourOf(0xffffff)
    boughs.sprigs.zipWithIndex.foreach {
      case (sprig, index) =>
        val _ = dummy.position.set(sprig.position.x, sprig.position.y, sprig.position.z)
        val _ = dummy.rotation.set(sprig.roll, sprig.yaw, sprig.tilt)
        val _ = dummy.scale.set(sprig.length, sprig.width, sprig.width)
        val _ = dummy.updateMatrix()
        val _ = sprigs.setMatrixAt(index, dummy.matrix)
        val _ = sprigs.setColorAt(index, colour.setRGB(sprig.colour.red, sprig.colour.green, sprig.colour.blue))
    }
    sprigs.castShadow = true
    sprigs.receiveShadow = true
    val _        = tree.add(sprigs)

    // the limbs of wood: each is a thin cone from near the trunk to near the tip of its branch
    val wood  = kit.wood(ChristmasWood.Dark, true)
    val limbs = Gl.instancedMesh(Gl.cylinderGeometry(0.6, 1.0, 1.0, 5), wood, boughs.limbs.length)
    val up    = Gl.vector3(0.0, 1.0, 0.0)
    val along = Gl.vector3(0.0, 0.0, 0.0)
    val limb  = Gl.object3d()
    boughs.limbs.zipWithIndex.foreach {
      case (part, index) =>
        val length = part.from.distanceTo(part.to)
        val middle = part.from.lerp(part.to, 0.5)
        val _      = along.set(part.to.x - part.from.x, part.to.y - part.from.y, part.to.z - part.from.z).normalize()
        val _      = limb.position.set(middle.x, middle.y, middle.z)
        val _      = limb.quaternion.setFromUnitVectors(up, along)
        val _      = limb.scale.set(part.radius, length, part.radius)
        val _      = limb.updateMatrix()
        val _      = limbs.setMatrixAt(index, limb.matrix)
    }
    limbs.castShadow = true
    val _     = tree.add(limbs)

    val trunk = Gl.mesh(Gl.cylinderGeometry(0.012, 0.07, TreeShape.Top - TreeShape.Base, 8), wood)
    trunk.position.y = (TreeShape.Top + TreeShape.Base) / 2.0
    val _     = tree.add(trunk)
  }
}
