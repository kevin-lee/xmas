package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.{ChristmasRoom, Garden}
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** The street outside the north window of the room as 3D models (issue 119): the
  * snow on the ground with low drifts and a road, 4 houses with light in their windows and snow on
  * their roofs, a fence, 3 street lamps, a snowman, and the 7 spruces and the 3 bare trees of
  * [[ChristmasGarden]].
  *
  * The moon lights these things and makes their shadows on the snow. Each material also has a
  * little light of its own, for the light of the night sky. The ground outside is 0.32 m below the
  * floor of the room. North is -z.
  */
private[three] object ChristmasStreet {

  // scalafix:off DisableSyntax.asInstanceOf

  private val HZ: Double = ChristmasRoom.HalfDepth

  /** The height of the ground outside. */
  private val Ground: Double = Garden.Ground

  /** The z of the outer side of the north wall. */
  private val Wall: Double = Garden.Wall

  /** The colour of the night sky, as 3 linear parts. */
  val Sky: (Double, Double, Double) = (0.22, 0.28, 0.48)

  /** The place of each house of `ChristmasOutsidePaint.Houses`: the x and the z of the middle of its
    * front, and its turn to the window.
    */
  private val Places: List[(Double, Double, Double)] =
    List((-11.0, -13.4, 0.3), (-3.7, -14.6, 0.08), (4.3, -14.2, -0.1), (11.6, -13.0, -0.32))

  /** The depth of a house, from its front to its back. */
  private val Depth: Double = 5.2

  /** A material for a thing outside: the moon lights it, and it has a little light of its own. */
  def outdoor(colour: Obj, roughness: Double, glow: Double): Obj = {
    val (red, green, blue) = Sky
    val own                = colour.applyDynamic("clone")().multiply(Gl.colourRgb(red, green, blue))
    Gl.standard(js.Dynamic.literal(color = colour, roughness = roughness, emissive = own, emissiveIntensity = glow))
  }

  def outdoor(hex: Int, roughness: Double, glow: Double): Obj = outdoor(Gl.colourOf(hex), roughness, glow)

  private def put(mesh: Obj, parent: Obj, x: Double, y: Double, z: Double, cast: Boolean): Obj = {
    val _ = mesh.position.set(x, y, z)
    mesh.castShadow = cast
    mesh.receiveShadow = true
    val _ = parent.add(mesh)
    mesh
  }

  private def block(
    w: Double,
    h: Double,
    d: Double,
    material: Obj,
    x: Double,
    y: Double,
    z: Double,
    parent: Obj,
    cast: Boolean,
  ): Obj = put(Gl.mesh(Gl.boxGeometry(w, h, d), material), parent, x, y, z, cast)

  def build(kit: ChristmasKit): Unit = {
    val street = Gl.group()
    val _      = kit.scene.add(street)
    val snow   = outdoor(0xf4f7ff, 0.95, 0.62)
    val packed = outdoor(0xc9d3e6, 0.95, 0.5)
    ground(street, snow, packed)
    houses(kit, street, snow)
    fenceAndLamps(kit, street, snow)
    snowman(street, snow)
    ChristmasGarden.build(kit, street, snow)
  }

  /** The snow on the ground with low drifts, the flat road, and the snow on the sill of the window. */
  private def ground(street: Obj, snow: Obj, packed: Obj): Unit = {
    val geometry  = Gl.planeGeometry(46.0, 22.0, 92, 44)
    val positions = geometry.attributes.position
    (0 until positions.count.asInstanceOf[Int]).foreach { i =>
      val x     = positions.getX(i).asInstanceOf[Double]
      // the plane lies down later: its y is north
      val y     = positions.getY(i).asInstanceOf[Double]
      val drift =
        if (math.abs(y - 3.2) < 1.0) 0.0
        else math.sin(x * 0.7 + y * 0.4) * 0.07 + math.sin(x * 1.9 - y * 1.3) * 0.035 + math.sin(x * 0.23) * 0.06
      val _     = positions.setZ(i, drift)
    }
    val _         = geometry.computeVertexNormals()
    val land      = Gl.mesh(geometry, snow)
    land.rotation.x = -math.Pi / 2.0
    val _         = put(land, street, 0.0, Ground, Wall - 11.0, cast = false)
    // the road: snow that cars pressed flat
    val road      = Gl.mesh(Gl.planeGeometry(46.0, 2.0), packed)
    road.rotation.x = -math.Pi / 2.0
    val _         = put(road, street, 0.0, Ground + 0.012, Wall - 7.8, cast = false)
    val _         = block(4.3, 0.07, 0.12, snow, 0.0, 0.66, -HZ - 0.26, street, cast = false)
  }

  private def houses(kit: ChristmasKit, street: Obj, snow: Obj): Unit = {
    val boards   = kit.ctex(64, 256, Wrap.Repeat) { (g, w, h) =>
      g.fillStyle = "#fff"
      g.fillRect(0.0, 0.0, w, h)
      (0 until 16).foreach { i =>
        g.fillStyle = "rgba(0,0,0,0.3)"
        g.fillRect(0.0, i.toDouble * 16.0, w, 2.0)
        g.fillStyle = "rgba(0,0,0,0.08)"
        g.fillRect(0.0, i.toDouble * 16.0 + 2.0, w, 5.0)
      }
    }
    val cream    = outdoor(0xf2ead8, 0.7, 0.5)
    // The light in a window is brighter than white, so that the bloom shows it.
    val lit      = Vector(
      Gl.basic(js.Dynamic.literal(color = Gl.colourRgb(1.9, 1.25, 0.6))),
      Gl.basic(js.Dynamic.literal(color = Gl.colourRgb(2.0, 1.55, 0.9))),
    )
    val dark     = Gl.standard(js.Dynamic.literal(color = 0x1a2438, roughness = 0.15, metalness = 0.2))
    val bars     = Gl.basic(js.Dynamic.literal(color = 0x5a3414))
    val doorWood = outdoor(0x5a2a22, 0.6, 0.4)
    val wreath   = outdoor(0x2f5a3c, 0.9, 0.5)
    val chimney  = outdoor(0x5a4038, 0.9, 0.4)
    val strings  = Vector(0xffd68c, 0xff785a, 0x8cdc96, 0x8cb4ff)
    ChristmasOutsidePaint.Houses.zip(Places).zipWithIndex.foreach {
      case ((house, (px, pz, turn)), hi) =>
        val h      = Gl.group()
        val _      = h.position.set(px, Ground, pz)
        h.rotation.y = turn
        val _      = street.add(h)
        val wall   = outdoor(Gl.colour(house.wall), 0.85, 0.5)
        wall.map = kit.tiled(boards, 1.0, house.h / 3.5)
        val _      = block(house.w, house.h, Depth, wall, 0.0, house.h / 2.0, -Depth / 2.0, h, cast = true)
        // the roof: its ridge goes from the front to the back, so the front shows a triangle
        val half   = house.w / 2.0 + 0.4
        val roof   = Gl.shape()
        val _      = roof.moveTo(-half, 0.0)
        val _      = roof.lineTo(0.0, house.roof)
        val _      = roof.lineTo(half, 0.0)
        val _      = roof.lineTo(-half, 0.0)
        val _      = put(
          Gl.mesh(
            Gl.extrudeGeometry(roof, js.Dynamic.literal(depth = Depth + 0.5, bevelEnabled = false)),
            outdoor(Gl.colour(house.roofColour), 0.9, 0.4),
          ),
          h,
          0.0,
          house.h,
          -Depth - 0.25,
          cast = true,
        )
        val gable  = Gl.shape()
        val _      = gable.moveTo(-house.w / 2.0, 0.0)
        val _      = gable.lineTo(0.0, house.roof * (house.w / (house.w + 0.8)))
        val _      = gable.lineTo(house.w / 2.0, 0.0)
        val _      = gable.lineTo(-house.w / 2.0, 0.0)
        val _      = put(
          Gl.mesh(Gl.shapeGeometry(gable, 12), outdoor(Gl.colour(house.wall).multiplyScalar(0.92), 0.85, 0.5)),
          h,
          0.0,
          house.h,
          0.262,
          cast = false,
        )
        // snow on the 2 sides of the roof
        val slope  = math.atan2(house.roof, half)
        val length = math.hypot(house.roof, half)
        List(-1.0, 1.0).foreach { s =>
          val side = block(
            length + 0.18,
            0.16,
            Depth + 0.7,
            snow,
            s * (house.w / 4.0 + 0.2),
            house.h + house.roof / 2.0 + 0.07,
            -Depth / 2.0,
            h,
            cast = true,
          )
          side.rotation.z = -s * slope
        }
        val _      = block(house.w + 0.1, 0.12, 0.08, cream, 0.0, house.h, 0.05, h, cast = false)
        // chimney with a cap of snow
        val _      = block(
          0.5,
          house.roof * 0.8,
          0.5,
          chimney,
          house.w * 0.22,
          house.h + house.roof * 0.75,
          -Depth * 0.6,
          h,
          cast = true
        )
        val _      = block(
          0.62,
          0.14,
          0.62,
          snow,
          house.w * 0.22,
          house.h + house.roof * 1.15 + 0.07,
          -Depth * 0.6,
          h,
          cast = false
        )
        // windows: most of them have light
        house.windows.zipWithIndex.foreach {
          case ((wx, wy), wi) =>
            val x     = -house.w / 2.0 + wx + 0.4
            val y     = wy + 0.4
            val on    = (hi + wi) % 4 =!= 3
            val _     = block(0.96, 1.16, 0.05, cream, x, y, 0.02, h, cast = false)
            val glass = put(
              Gl.mesh(Gl.planeGeometry(0.8, 1.0), if (on) lit((hi + wi) % 2) else dark),
              h,
              x,
              y,
              0.05,
              cast = false
            )
            glass.receiveShadow = false
            if (on) {
              val _ = kit.glow(0xffa64a, 2.4, x, y, 0.3, h, 0.35)
            } else ()
            val bar   = if (on) bars else cream
            val _     = block(0.05, 1.0, 0.02, bar, x, y, 0.055, h, cast = false)
            val _     = block(0.8, 0.05, 0.02, bar, x, y, 0.055, h, cast = false)
            val _     = block(1.0, 0.07, 0.12, snow, x, y - 0.6, 0.08, h, cast = false)
        }
        // the door, its wreath, its step with snow and its lamp
        val dx     = -house.w / 2.0 + house.door + 0.45
        val _      = block(0.9, 1.9, 0.06, doorWood, dx, 0.95, 0.03, h, cast = false)
        val _      = put(Gl.mesh(Gl.torusGeometry(0.2, 0.06, 6, 14), wreath), h, dx, 1.35, 0.08, cast = false)
        val _      = block(1.3, 0.12, 0.7, snow, dx, 0.06, 0.35, h, cast = false)
        val _      = kit.glow(0xffbe6e, 1.7, dx, 2.2, 0.25, h, 0.85)
        // a string of lights along the edge of the roof
        val points = (0 to 26).toList.flatMap { k =>
          val f    = k.toDouble / 26.0
          val rise = if (f < 0.5) f * 2.0 else (1.0 - f) * 2.0
          val side = if (f < 0.5) -1.0 else 1.0
          List(side * half * (1.0 - rise), house.h + house.roof * rise - 0.04, 0.3)
        }
        val _      = kit.greenery.fairy(points, 0.2, h, if (hi % 2 === 1) strings(0) else strings((hi + 1) % 4), 1.5)
    }
  }

  /** The fence between the garden and the road, and 3 street lamps with their light on the snow. */
  private def fenceAndLamps(kit: ChristmasKit, street: Obj, snow: Obj): Unit = {
    val white   = outdoor(0xe9eef6, 0.8, 0.55)
    val count   = 110
    val pickets = Gl.instancedMesh(Gl.boxGeometry(0.13, 0.8, 0.04), white, count)
    val dummy   = Gl.object3d()
    (0 until count).foreach { i =>
      val _ = dummy.position.set(-18.5 + i.toDouble * 0.34, Ground + 0.4, Wall - 5.9)
      val _ = dummy.updateMatrix()
      val _ = pickets.setMatrixAt(i, dummy.matrix)
    }
    pickets.castShadow = true
    pickets.receiveShadow = true
    val _       = street.add(pickets)
    List(0.25, 0.58).foreach { y =>
      val _ = block(37.4, 0.07, 0.03, white, 0.0, Ground + y, Wall - 5.93, street, cast = false)
    }
    val _       = block(37.4, 0.05, 0.1, snow, 0.0, Ground + 0.82, Wall - 5.9, street, cast = false)

    val pool = kit.ctex(128, 128, Wrap.Clamp) { (g, w, h) =>
      g.clearRect(0.0, 0.0, w, h)
      CanvasPaint.blob(g, 64.0, 64.0, 64.0, "255,190,110", 0.9)
    }
    val post = Gl.standard(js.Dynamic.literal(color = 0x14141a, roughness = 0.6))
    val lamp = Gl.basic(js.Dynamic.literal(color = Gl.colourRgb(2.2, 1.6, 0.9)))
    Garden.LampXs.foreach { x =>
      val z     = Garden.LampZ
      val _     = put(Gl.mesh(Gl.cylinderGeometry(0.05, 0.07, 3.1, 8), post), street, x, Ground + 1.55, z, cast = true)
      val _     = block(0.26, 0.34, 0.26, lamp, x, Ground + Garden.LampHeight, z, street, cast = false)
      val cap   = put(Gl.mesh(Gl.coneGeometry(0.26, 0.16, 4), post), street, x, Ground + 3.5, z, cast = false)
      cap.rotation.y = math.Pi / 4.0
      val _     = block(0.34, 0.06, 0.34, snow, x, Ground + 3.6, z, street, cast = false)
      val _     = kit.glow(0xffc070, 2.6, x, Ground + Garden.LampHeight, z, street, 0.9)
      // the light of the lamp on the snow
      val light = Gl.mesh(
        Gl.planeGeometry(7.0, 7.0),
        Gl.basic(
          js.Dynamic
            .literal(map = pool, blending = Gl.AdditiveBlending, transparent = true, depthWrite = false, opacity = 0.5)
        ),
      )
      light.rotation.x = -math.Pi / 2.0
      val _     = put(light, street, x, Ground + 0.12, z, cast = false)
      light.receiveShadow = false
    }
  }

  /** A snowman in the garden, with a hat, a scarf, a carrot and 2 arms of wood. */
  private def snowman(street: Obj, snow: Obj): Unit = {
    val man   = Gl.group()
    val _     = man.position.set(2.5, Ground, -HZ - 3.1)
    man.rotation.y = 0.35
    val _     = street.add(man)
    List((0.34, 0.3), (0.25, 0.78), (0.17, 1.13)).foreach {
      case (radius, y) =>
        val _ = put(Gl.mesh(Gl.sphereGeometry(radius, 18, 12), snow), man, 0.0, y, 0.0, cast = true)
    }
    val nose  = Gl.mesh(Gl.coneGeometry(0.03, 0.16, 8), outdoor(0xe8762a, 0.7, 0.5))
    nose.rotation.x = math.Pi / 2.0
    val _     = put(nose, man, 0.0, 1.13, 0.22, cast = false)
    val coal  = Gl.standard(js.Dynamic.literal(color = 0x0c0c10, roughness = 0.8))
    List((-0.06, 1.19, 0.15), (0.06, 1.19, 0.15), (0.0, 0.86, 0.24), (0.0, 0.74, 0.25)).foreach {
      case (x, y, z) =>
        val _ = put(Gl.mesh(Gl.sphereGeometry(0.02, 8, 6), coal), man, x, y, z, cast = false)
    }
    val _     = put(Gl.mesh(Gl.cylinderGeometry(0.13, 0.13, 0.17, 14), coal), man, 0.0, 1.36, 0.0, cast = true)
    val _     = put(Gl.mesh(Gl.cylinderGeometry(0.2, 0.2, 0.02, 14), coal), man, 0.0, 1.275, 0.0, cast = true)
    val scarf = Gl.mesh(Gl.torusGeometry(0.15, 0.04, 8, 16), outdoor(0xb3121d, 0.95, 0.5))
    scarf.rotation.x = math.Pi / 2.0
    val _     = put(scarf, man, 0.0, 0.99, 0.0, cast = true)
    val wood  = outdoor(0x3a2a1c, 0.9, 0.3)
    List(-1.0, 1.0).foreach { s =>
      val arm = put(Gl.mesh(Gl.cylinderGeometry(0.012, 0.016, 0.5, 5), wood), man, s * 0.42, 0.86, 0.0, cast = true)
      arm.rotation.z = s * 1.05
    }
  }

  // scalafix:on DisableSyntax.asInstanceOf
}
