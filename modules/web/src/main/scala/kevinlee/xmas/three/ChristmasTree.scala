package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.model.Vec3
import kevinlee.xmas.room.{HeavyEffects, OrnamentPlan, TreeShape}
import kevinlee.xmas.three.Gl.Obj
import kevinlee.xmas.three.CanvasPaint.Ctx

import scala.scalajs.js

/** The Christmas tree in the middle of the room: the round rug, the tree skirt, the trunk, the
  * tree with its fir sprigs and warm lights, the star at the top, the ornaments, the gold
  * bead strings, the plain ornaments and the gift stacks.
  *
  * A bearing is an angle round the tree: the point at bearing `b` and distance `r` is
  * (sin b * r, cos b * r).
  */
private[three] object ChristmasTree {

  /** The number of the plain ornaments. */
  private val BallCount: Int = 150

  /** The colours of the plain ornaments in the classic style. Only the number of colours is used,
    * so that the random numbers stay the same as in the design.
    */
  private val ClassicColours: Vector[Int] = Vector(0xb3121d, 0xb3121d, 0x8e0e16, 0xd9a441, 0xe9bd5a, 0xd9a441, 0xf2e6cc)

  /** The colours of the plain ornaments. */
  private val Colours: Vector[Int] =
    Vector(0xb3121d, 0xd9a441, 0x1f7a8a, 0x2c5ab0, 0x2f7a46, 0xd9772a, 0xc8ccd4, 0x8a3a9a, 0xe9bd5a, 0xc8283a)

  /** A place that a plain ornament must not be near: its middle and the smallest distance. */
  final private case class Taken(at: Vec3, distance: Double)

  def build(kit: ChristmasKit): Unit = {
    rugAndSkirt(kit)
    val tree = kit.group(0.0, 0.0, 0.0)
    kit.treeGroup = tree.some
    // A dark cone hides the middle of the tree. The branches have dark sprigs near the trunk, so the
    // cone is thin. The light in the tree is inside the cone, so the cone casts no shadow then.
    val core = Gl.mesh(Gl.coneGeometry(0.66, 2.0, 18), kit.std(0x0e2414, 1.0))
    core.position.y = TreeShape.Base + 0.95
    val _    = core.scale.set(0.62, 1.0, 0.62)
    val _    = kit.add(core, tree, if (kit.quality.heavy === HeavyEffects.On) Shadow.Receive else Shadow.Both)
    ChristmasBoughs.build(kit, tree)
    lights(kit, tree)
    star(kit)

    val gold      = kit.shiny(0xd9a441, 0.25)
    ChristmasOrnaments.build(kit, tree)
    // The places of the red bows of the classic style. This style is not built, but the plain
    // ornaments keep away from these places, as in the design.
    val bowPlaces = (0 until 5).toList.flatMap { i =>
      List((0.26, 0.2), (0.63, 0.16)).zipWithIndex.map {
        case ((u, _), k) =>
          val b = TreeShape.FirstBearing + (i.toDouble + 0.5) * TreeShape.Step + (if (k === 0) -0.08 else 0.12)
          Taken(TreeShape.onTree(b, u, 1.04, 0.0), 0.2)
      }
    }
    val taken     = OrnamentPlan.all.map(o => Taken(o.middle, o.clearance)) ++ bowPlaces
    val colourful = kit.group(0.0, 0.0, 0.0, 0.0, tree)
    beads(colourful, gold)
    balls(kit, tree, taken)

    ChristmasGifts.build(kit)
  }

  // --- rug and tree skirt --------------------------------------------------------------------------

  private def rugAndSkirt(kit: ChristmasKit): Unit = {
    val rugPicture = kit.ctex(1024, 1024, Wrap.Clamp)(drawRug)
    val rug        =
      Gl.mesh(Gl.circleGeometry(2.35, 64), kit.stdWith(0xffffff, 1.0, 0.0, js.Dynamic.literal(map = rugPicture)))
    rug.rotation.x = -math.Pi / 2.0
    rug.position.y = 0.008
    val _          = kit.add(rug, kit.scene, Shadow.Receive)

    val skirt = Gl.mesh(
      Gl.openConeGeometry(1.1, 0.14, 40),
      Gl.physical(
        js.Dynamic
          .literal(
            color = 0xf6f0e4,
            roughness = 1.0,
            sheen = 1.0,
            sheenRoughness = 0.6,
            sheenColor = Gl.colourOf(0xffffff),
            side = Gl.DoubleSide,
          )
      ),
    )
    skirt.position.y = 0.085
    val _     = kit.add(skirt, kit.scene, Shadow.Receive)
    val edge  = Gl.mesh(Gl.torusGeometry(1.1, 0.035, 8, 48), kit.std(0xa8141e, 1.0))
    edge.rotation.x = math.Pi / 2.0
    edge.position.y = 0.035
    val _     = kit.add(edge, kit.scene)
    val _     = kit.cyl(0.055, 0.075, 0.6, kit.wood(ChristmasWood.Dark, true), 0.0, 0.3, 0.0, kit.scene, 10)
  }

  private def drawRug(g: Ctx, w: Double, h: Double): Unit = {
    val r                                                         = new RoomRandom(12)
    val cx                                                        = w / 2.0
    g.fillStyle = "#efe4cf"
    g.fillRect(0.0, 0.0, w, h)
    def ring(radius: Double, width: Double, colour: String): Unit = {
      g.strokeStyle = colour
      g.lineWidth = width
      g.beginPath()
      g.arc(cx, cx, radius, 0.0, CanvasPaint.Tau)
      g.stroke()
    }
    ring(492.0, 30.0, "#9c2a26")
    ring(462.0, 6.0, "#d9b98a")
    ring(440.0, 14.0, "#c9a57b")
    ring(360.0, 4.0, "#b4483c")
    ring(250.0, 3.0, "#c9a57b")
    (0 until 40).foreach { i =>
      val a = i.toDouble / 40.0 * CanvasPaint.Tau
      g.save()
      g.translate(cx + math.cos(a) * 400.0, cx + math.sin(a) * 400.0)
      g.rotate(a)
      g.fillStyle = if (i % 2 === 1) "#9c2a26" else "#35604a"
      g.beginPath()
      g.moveTo(0.0, -14.0)
      g.lineTo(12.0, 0.0)
      g.lineTo(0.0, 14.0)
      g.lineTo(-12.0, 0.0)
      g.fill()
      g.restore()
    }
    (0 until 24).foreach { i =>
      val a = i.toDouble / 24.0 * CanvasPaint.Tau + 0.13
      val x = cx + math.cos(a) * 305.0
      val y = cx + math.sin(a) * 305.0
      g.strokeStyle = "#b4483c"
      g.lineWidth = 3.0
      (0 until 3).foreach { k =>
        val b = a + k.toDouble * math.Pi / 3.0
        g.beginPath()
        g.moveTo(x - math.cos(b) * 16.0, y - math.sin(b) * 16.0)
        g.lineTo(x + math.cos(b) * 16.0, y + math.sin(b) * 16.0)
        g.stroke()
      }
    }
    CanvasPaint.speckle(g, w, h, 9000, r, 0.06)
  }

  // --- the tree ------------------------------------------------------------------------------------

  /** 560 warm lights all over the tree. */
  private def lights(kit: ChristmasKit, tree: Obj): Unit = {
    val r      = kit.random(77)
    val points = (0 until 560).toList.flatMap { _ =>
      val u       = 1.0 - math.sqrt(r.next()) * 0.97
      val bearing = r.next() * 6.283
      val scale   = 0.8 + r.next() * 0.2
      val drop    = (r.next() - 0.3) * 0.08
      val p       = TreeShape.onTree(bearing, u, scale, drop)
      List(p.x, p.y, p.z)
    }
    val _      = kit.greenery.fairy(points, 0.082, tree, 0xffbf6a, 1.0)
  }

  /** The star at the top. It always turns to the camera. */
  private def star(kit: ChristmasKit): Unit = {
    val group    = kit.group(0.0, TreeShape.Top + 0.13, 0.0)
    val material = Gl.standard(
      js.Dynamic
        .literal(color = 0xffe2a0, emissive = 0xffc860, emissiveIntensity = 2.2, roughness = 0.3, metalness = 0.6)
    )
    val mesh     = Gl.mesh(
      Gl.extrudeGeometry(
        kit.starShape,
        js.Dynamic
          .literal(depth = 0.18, bevelEnabled = true, bevelThickness = 0.12, bevelSize = 0.1, bevelSegments = 1),
      ),
      material,
    )
    val _        = mesh.scale.setScalar(0.15)
    mesh.position.z = -0.02
    val _        = group.add(mesh)
    val glow     = kit.glow(0xffc866, 1.3, 0.0, 0.0, 0.05, group, 0.75)
    kit.onFrame { (seconds, _, look) =>
      group.rotation.y = kit.cameraYaw
      glow.material.opacity = (0.6 + 0.12 * math.sin(seconds * 2.1)) * look.glow
    }
  }

  // --- beads and plain ornaments -------------------------------------------------------------------

  /** 760 gold beads in strings that go round the tree. */
  private def beads(parent: Obj, gold: Obj): Unit = {
    val n     = 760
    val mesh  = Gl.instancedMesh(Gl.sphereGeometry(0.013, 8, 6), gold, n)
    val dummy = Gl.object3d()
    (0 until n).foreach { i =>
      val k   = i.toDouble / n.toDouble
      val u   = 0.06 + k * 0.86
      val b   = k * 6.283 * 5.5
      val sag = math.abs(math.sin(b * 2.5)) * 0.07
      val p   = TreeShape.onTree(b, u, 1.02, sag)
      val _   = dummy.position.set(p.x, p.y, p.z)
      val _   = dummy.updateMatrix()
      val _   = mesh.setMatrixAt(i, dummy.matrix)
    }
    val _     = parent.add(mesh)
  }

  /** The distance between 2 points, as the design computes it. */
  private def distance(a: Vec3, b: Vec3): Double =
    js.Math.hypot(a.x - b.x, a.y - b.y, a.z - b.z)

  /** 150 plain ornaments as one instanced mesh. Each one keeps away from the big ornaments, from
    * the places of the bows and from the ornaments before it.
    */
  private def balls(kit: ChristmasKit, tree: Obj, start: List[Taken]): Unit = {
    val r     = kit.random(424)
    val mesh  = Gl.instancedMesh(
      Gl.sphereGeometry(1.0, 20, 14),
      Gl.standard(
        js.Dynamic
          .literal(
            color = 0xffffff,
            metalness = 0.85,
            roughness = 0.24,
            envMap = kit.environment,
            envMapIntensity = 0.8,
          )
      ),
      BallCount,
    )
    val dummy = Gl.object3d()

    // Gives the colours of the placed ornaments, the last one first.
    @scala.annotation.tailrec
    def place(placed: Int, guard: Int, taken: List[Taken], colours: List[Int]): List[Int] =
      if (placed >= BallCount || guard >= 5000) colours
      else {
        val u    = 0.03 + (1.0 - math.sqrt(r.next())) * 0.9
        val b    = r.next() * 6.283
        val s    = 0.03 + r.next() * 0.02
        val p    = TreeShape.onTree(b, u, 0.99, 0.05)
        val free = !taken.exists(q => distance(p, q.at) < q.distance)
        if (!free) place(placed, guard + 1, taken, colours)
        else {
          val _      = dummy.position.set(p.x, p.y, p.z)
          val _      = dummy.scale.setScalar(s)
          val _      = dummy.updateMatrix()
          val _      = mesh.setMatrixAt(placed, dummy.matrix)
          // The design takes a number for the classic colour first. This call keeps the same colours.
          val _      = (r.next() * ClassicColours.length.toDouble).toInt
          val colour = Colours((r.next() * Colours.length.toDouble).toInt)
          place(placed + 1, guard + 1, taken :+ Taken(p, s * 2.4), colour :: colours)
        }
      }

    val colours = place(0, 0, start, Nil).reverse
    mesh.count = colours.length
    mesh.castShadow = true
    val _       = tree.add(mesh)
    val tint    = Gl.colourOf(0xffffff)
    colours.zipWithIndex.foreach {
      case (colour, index) =>
        val _ = mesh.setColorAt(index, tint.setHex(colour))
    }
    if (colours.nonEmpty) mesh.instanceColor.needsUpdate = true else ()
  }
}
