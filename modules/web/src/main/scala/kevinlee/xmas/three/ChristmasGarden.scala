package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.{Garden, GardenSnow, GardenSpruce, GardenTree, LimbSnow, SpruceBough}
import kevinlee.xmas.three.Gl.Obj
import kevinlee.xmas.three.CanvasPaint.Ctx

import scala.scalajs.js

/** The trees of the garden outside the north window of the room (issue 122): 7
  * spruces and 3 bare trees, with snow on them. `GardenSpruce.layout` and `GardenTree.layout` give
  * the place of each bough and each limb.
  *
  * A bough of a spruce is a card with a picture of needles. The card bends down along its length,
  * and its 2 sides hang lower than its middle. A second card hangs below its middle, so that a
  * bough also shows from the side. A heap of snow lies on the bough.
  *
  * A limb of a bare tree is a thin cone. Snow lies along the top of each thick limb that is not
  * steep, and the wind pressed snow on one side of each trunk.
  */
private[three] object ChristmasGarden {

  /** The number of steps along a bough card, and along and across a heap of snow. */
  private val CardSteps: Int  = 7
  private val HeapAlong: Int  = 9
  private val HeapAcross: Int = 6

  /** The card below the middle of a bough hangs this far down, for a bough of length 1. */
  private val Curtain: Double = 0.26

  private def lerp(from: Double, to: Double, t: Double): Double = from + (to - from) * t

  /** One bough from above: side twigs with needles on a clear ground. It goes from the left (its
    * root) to the right (its tip), and its outline is `GardenSpruce.outline`.
    */
  private def spray(g: Ctx, w: Double, h: Double): Unit = {
    val r      = new RoomRandom(77)
    val mid    = h / 2.0
    val greens = Vector("#16301f", "#1c3a27", "#234a31", "#2c5a3b", "#12281a", "#1a3524")
    g.clearRect(0.0, 0.0, w, h)
    // the full middle of the bough
    g.fillStyle = "#14291b"
    g.beginPath()
    g.moveTo(0.0, mid)
    (0 to 40).foreach { i =>
      val t = i.toDouble / 40.0
      g.lineTo(t * w, mid - GardenSpruce.outline(t) * mid * 0.6)
    }
    (40 to 0 by -1).foreach { i =>
      val t = i.toDouble / 40.0
      g.lineTo(t * w, mid + GardenSpruce.outline(t) * mid * 0.6)
    }
    g.fill()
    g.lineCap = "round"
    List(-1.0, 1.0).foreach { side =>
      (0 until 30).foreach { j =>
        val t      = 0.03 + j.toDouble / 30.0 * 0.94 + r.next() * 0.02
        val x0     = t * w
        val angle  = 0.5 + r.next() * 0.4
        val length = GardenSpruce.outline(t) * mid * 0.96 / math.sin(angle) * (0.72 + r.next() * 0.28)
        val ex     = x0 + math.cos(angle) * length
        val ey     = mid + side * math.sin(angle) * length
        val count  = math.max(3, (length / 5.0).toInt)
        (0 to count).foreach { k =>
          val u  = k.toDouble / count.toDouble
          val px = x0 + (ex - x0) * u
          val py = mid + (ey - mid) * u
          List(-1.0, 1.0).foreach { way =>
            val turn = side * angle + way * (0.55 + r.next() * 0.35)
            val long = 8.0 + r.next() * 9.0
            g.strokeStyle = greens(r.below(greens.length))
            g.lineWidth = 2.2 + r.next() * 1.6
            g.beginPath()
            g.moveTo(px, py)
            g.lineTo(px + math.cos(turn) * long, py + math.sin(turn) * long)
            g.stroke()
          }
        }
        g.strokeStyle = "#2a2016"
        g.lineWidth = 1.4
        g.beginPath()
        g.moveTo(x0, mid)
        g.lineTo(ex, ey)
        g.stroke()
      }
    }
    g.strokeStyle = "#2a2016"
    g.lineWidth = 3.0
    g.beginPath()
    g.moveTo(0.0, mid)
    g.lineTo(w * 0.97, mid)
    g.stroke()
  }

  /** The picture of a heap of snow: bright in its middle and blue at its edges and at its 2 ends.
    * The light of the night is flat, so this picture gives each heap its round shape.
    */
  private def heapPicture(g: Ctx, w: Double, h: Double): Unit = {
    val across = g.createLinearGradient(0.0, 0.0, 0.0, h)
    across.addColorStop(0.0, "#93a4cc")
    across.addColorStop(0.22, "#dfe6f6")
    across.addColorStop(0.5, "#ffffff")
    across.addColorStop(0.78, "#dfe6f6")
    across.addColorStop(1.0, "#93a4cc")
    g.fillStyle = across
    g.fillRect(0.0, 0.0, w, h)
    val along  = g.createLinearGradient(0.0, 0.0, w, 0.0)
    along.addColorStop(0.0, "rgba(110,128,176,0.75)")
    along.addColorStop(0.3, "rgba(110,128,176,0)")
    along.addColorStop(0.9, "rgba(110,128,176,0)")
    along.addColorStop(1.0, "rgba(110,128,176,0.4)")
    g.fillStyle = along
    g.fillRect(0.0, 0.0, w, h)
  }

  private def geometryOf(positions: js.Array[Double], uvs: js.Array[Double], indices: js.Array[Int]): Obj = {
    val geometry = Gl.bufferGeometry()
    val _        = geometry.setAttribute("position", Gl.floatAttribute(Gl.floats(positions), 3))
    val _        = geometry.setAttribute("uv", Gl.floatAttribute(Gl.floats(uvs), 2))
    val _        = geometry.setIndex(indices)
    val _        = geometry.computeVertexNormals()
    geometry
  }

  /** One bough of length 1 along +x and of width 1: the card from above, and the card that hangs
    * below its middle.
    */
  private def boughGeometry(): Obj = {
    val positions = js.Array[Double]()
    val uvs       = js.Array[Double]()
    val indices   = js.Array[Int]()
    val across    = List(-0.5, -0.25, 0.0, 0.25, 0.5)
    (0 to CardSteps).foreach { i =>
      val t = i.toDouble / CardSteps.toDouble
      across.foreach { z =>
        val _ = positions.push(t, GardenSpruce.sag(t) - GardenSpruce.Tent * math.abs(z), z)
        val _ = uvs.push(t, z + 0.5)
      }
    }
    (0 until CardSteps).foreach { i =>
      (0 until across.length - 1).foreach { j =>
        val a = i * across.length + j
        val b = a + across.length
        val _ = indices.push(a, b, a + 1, a + 1, b, b + 1)
      }
    }
    val base      = (CardSteps + 1) * across.length
    (0 to CardSteps).foreach { i =>
      val t = i.toDouble / CardSteps.toDouble
      val _ = positions.push(t, GardenSpruce.sag(t), 0.0, t, GardenSpruce.sag(t) - Curtain, 0.0)
      val _ = uvs.push(t, 0.5, t, 0.96)
    }
    (0 until CardSteps).foreach { i =>
      val a = base + i * 2
      val b = a + 2
      val _ = indices.push(a, b, a + 1, a + 1, b, b + 1)
    }
    geometryOf(positions, uvs, indices)
  }

  /** The heap of snow on a bough of length 1 and of width 1, for a load of snow. The heap follows
    * the bough: it bends down with it and it is lower at the 2 sides. `depth` is its depth in the
    * middle, and `seed` gives the small humps of its top.
    */
  private def heapGeometry(load: Double, depth: Double, seed: Int): Obj = {
    val r         = new RoomRandom(seed)
    val humps     = Vector.fill(3)(r.next() * 6.283)
    val start     = GardenSpruce.snowStart(load)
    val cover     = GardenSpruce.snowCover(load)
    val positions = js.Array[Double]()
    val uvs       = js.Array[Double]()
    val indices   = js.Array[Int]()
    (0 to HeapAlong).foreach { i =>
      val s    = i.toDouble / HeapAlong.toDouble
      val t    = lerp(start, 1.0, s)
      val half = 0.5 * GardenSpruce.outline(t) * cover + 0.012
      val ends = math.pow(math.sin(math.Pi * math.max(0.0, math.min(1.0, s * 0.94 + 0.03))), 0.45)
      (0 to HeapAcross).foreach { j =>
        val v    = j.toDouble / HeapAcross.toDouble * 2.0 - 1.0
        val z    = v * half
        val dome = math.sqrt(math.max(0.0, 1.0 - v * v * v * v)) * ends
        val hump = 1.0 + 0.32 * math.sin(t * 13.0 + humps(0)) * math.cos(v * 2.6 + humps(1)) +
          0.2 * math.sin(t * 29.0 + humps(2))
        val _    =
          positions.push(t, GardenSpruce.sag(t) - GardenSpruce.Tent * math.abs(z) + 0.004 + depth * dome * hump, z)
        val _    = uvs.push(s, j.toDouble / HeapAcross.toDouble)
      }
    }
    (0 until HeapAlong).foreach { i =>
      (0 until HeapAcross).foreach { j =>
        val a = i * (HeapAcross + 1) + j
        val b = a + HeapAcross + 1
        val _ = indices.push(a, a + 1, b, a + 1, b + 1, b)
      }
    }
    geometryOf(positions, uvs, indices)
  }

  private def instanced(geometry: Obj, material: Obj, count: Int, cast: Boolean, parent: Obj): Obj = {
    val mesh = Gl.instancedMesh(geometry, material, count)
    mesh.castShadow = cast
    mesh.receiveShadow = true
    mesh.frustumCulled = false
    val _    = parent.add(mesh)
    mesh
  }

  /** Builds the trees in the group of the street. `snow` is the material of the snow on the ground. */
  def build(kit: ChristmasKit, street: Obj, snow: Obj): Unit = {
    val bark = ChristmasStreet.outdoor(0x3a2a1c, 0.95, 0.3)
    spruces(kit, street, snow, bark)
    bareTrees(street, snow, bark)
  }

  private def spruces(kit: ChristmasKit, street: Obj, snow: Obj, bark: Obj): Unit = {
    val load                                          = GardenSnow.Load
    val trees                                         = GardenSpruce.layout(GardenSpruce.Seed, load)
    val boughs                                        = trees.flatMap(_.boughs)
    val (red, green, blue)                            = ChristmasStreet.Sky
    val needles                                       = kit.ctex(512, 256, Wrap.Clamp)(spray)
    val greenery                                      = Gl.standard(
      js.Dynamic
        .literal(
          map = needles,
          alphaTest = 0.5,
          side = Gl.DoubleSide,
          roughness = 0.95,
          emissive = Gl.colourRgb(red, green, blue),
          emissiveMap = needles,
          emissiveIntensity = 0.5,
        )
    )
    val heapMap                                       = kit.ctex(128, 64, Wrap.Clamp)(heapPicture)
    val heapSnow                                      = Gl.standard(
      js.Dynamic
        .literal(
          map = heapMap,
          roughness = 0.95,
          emissive = Gl.colourOf(0xf4f7ff).multiply(Gl.colourRgb(red, green, blue)),
          emissiveMap = heapMap,
          emissiveIntensity = 0.66,
        )
    )
    val dummy                                         = Gl.object3d()
    dummy.rotation.order = "YZX"
    def place(bough: SpruceBough, scale: Double): Obj = {
      val _ = dummy.position.set(bough.root.x, bough.root.y, bough.root.z)
      val _ = dummy.rotation.set(bough.roll, bough.yaw, bough.pitch)
      val _ = dummy.scale.set(bough.length * scale, bough.length * 0.9, bough.width * scale)
      val _ = dummy.updateMatrix()
      dummy.matrix
    }
    val cards = instanced(boughGeometry(), greenery, boughs.length, cast = true, street)
    boughs.zipWithIndex.foreach {
      case (bough, index) =>
        val _ = cards.setMatrixAt(index, place(bough, 1.0))
    }
    // 3 shapes of heaps, so that the heaps are not all the same
    val heaped                                        = boughs.flatMap(bough => bough.snow.map(bough -> _)).zipWithIndex
    (0 until 3).foreach { shape =>
      val part = heaped.collect { case (found, index) if index % 3 === shape => found }
      if (part.nonEmpty) {
        val depth = GardenSpruce.snowDepth(load) * (0.85 + shape.toDouble * 0.15)
        val heaps = instanced(heapGeometry(load, depth, 300 + shape), heapSnow, part.length, cast = false, street)
        part.zipWithIndex.foreach {
          case ((bough, scale), index) =>
            val _ = heaps.setMatrixAt(index, place(bough, scale))
        }
      } else ()
    }

    // the trunk, the dark middle that fills the tree, and the snow on the top shoot
    val upright = Gl.object3d()
    val trunks  = instanced(Gl.cylinderGeometry(0.25, 1.0, 1.0, 7), bark, trees.length, cast = true, street)
    val middles =
      instanced(
        Gl.coneGeometry(1.0, 1.0, 9),
        ChristmasStreet.outdoor(0x10241a, 0.95, 0.3),
        trees.length,
        cast = true,
        street
      )
    val tops    = instanced(Gl.coneGeometry(1.0, 1.0, 7), snow, trees.length, cast = false, street)
    def stand(mesh: Obj, index: Int, x: Double, y: Double, z: Double, wide: Double, high: Double): Unit = {
      val _ = upright.position.set(x, y, z)
      val _ = upright.scale.set(wide, high, wide)
      val _ = upright.updateMatrix()
      val _ = mesh.setMatrixAt(index, upright.matrix)
    }
    trees.zipWithIndex.foreach {
      case (tree, index) =>
        val wide = 0.035 + tree.height * 0.014
        stand(trunks, index, tree.foot.x, Garden.Ground + tree.height * 0.49, tree.foot.z, wide, tree.height * 0.98)
        stand(
          middles,
          index,
          tree.foot.x,
          Garden.Ground + tree.height * 0.56,
          tree.foot.z,
          tree.radius * 0.42,
          tree.height * 0.82,
        )
        stand(
          tops,
          index,
          tree.foot.x,
          Garden.Ground + tree.height * 0.985,
          tree.foot.z,
          0.03 + load * 0.035,
          0.2 + load * 0.12,
        )
    }
  }

  private def bareTrees(street: Obj, snow: Obj, bark: Obj): Unit = {
    val load  = GardenSnow.Load
    val limbs = GardenTree.layout(GardenTree.Seed).flatMap(_.limbs)
    val wood  = instanced(Gl.cylinderGeometry(0.8, 1.0, 1.0, 6), bark, limbs.length, cast = true, street)
    val up    = Gl.vector3(0.0, 1.0, 0.0)
    val along = Gl.vector3(0.0, 0.0, 0.0)
    val dummy = Gl.object3d()
    limbs.zipWithIndex.foreach {
      case (limb, index) =>
        val _ = dummy.position.set(limb.middle.x, limb.middle.y, limb.middle.z)
        val _ = dummy.quaternion.setFromUnitVectors(up, along.set(limb.direction.x, limb.direction.y, limb.direction.z))
        // Each piece is a little longer than its length, so that a bend has no gap.
        val _ = dummy.scale.set(limb.radius, limb.length * 1.04, limb.radius)
        val _ = dummy.updateMatrix()
        val _ = wood.setMatrixAt(index, dummy.matrix)
    }

    // the snow: a round bar along +x, which each heap turns and scales
    val heaps  = limbs.flatMap(GardenTree.lying(_, load)) ++ limbs.flatMap(GardenTree.pressed(_, load))
    val bar    = Gl.cylinderGeometry(0.5, 0.5, 1.0, 7)
    val _      = bar.rotateZ(math.Pi / 2.0)
    val white  = instanced(bar, snow, heaps.length, cast = false, street)
    val matrix = Gl.matrix()
    val x      = Gl.vector3(0.0, 0.0, 0.0)
    val y      = Gl.vector3(0.0, 0.0, 0.0)
    val z      = Gl.vector3(0.0, 0.0, 0.0)
    heaps.zipWithIndex.foreach {
      case (LimbSnow(centre, direction, out, length, depth, width), index) =>
        val _ = x.set(direction.x, direction.y, direction.z)
        val _ = y.set(out.x, out.y, out.z)
        val _ = z.crossVectors(x, y).multiplyScalar(width)
        val _ = matrix.makeBasis(x.multiplyScalar(length), y.multiplyScalar(depth), z)
        val _ = matrix.setPosition(centre.x, centre.y, centre.z)
        val _ = white.setMatrixAt(index, matrix)
    }
  }
}
