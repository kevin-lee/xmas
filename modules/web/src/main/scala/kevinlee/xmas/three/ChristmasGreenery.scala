package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.model.Vec3
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js
import scala.scalajs.js.typedarray.Float32Array

/** One fir sprig: its base at (`x`, `y`, `z`), the direction that it points along as `yaw` about
  * the vertical axis, its `tilt` up and its `roll` about its own length, in radians, and its
  * `length` and `width` in metres.
  */
final private[three] case class Sprig(
  x: Double,
  y: Double,
  z: Double,
  yaw: Double,
  tilt: Double,
  roll: Double,
  length: Double,
  width: Double,
)

/** The greenery of the room: fir sprigs as instanced cards, garlands, wreaths,
  * bows, and points of warm light that twinkle. The tree, the window, the mantel, the bookcase and
  * the hall all use them.
  */
final private[three] class ChristmasGreenery(kit: ChristmasKit) {

  // scalafix:off DisableSyntax.asInstanceOf

  private val firTexture: Obj = kit.ctex(512, 256, Wrap.Clamp)(ChristmasPaint.fir)

  /** 2 crossed cards, each with both windings, and normals that point up and out, so that both
    * sides take the light in the same way.
    */
  private val sprigGeometry: Obj = {
    val positions = js.Array[Double]()
    val uvs       = js.Array[Double]()
    val normals   = js.Array[Double]()
    val indices   = js.Array[Int]()
    List(0.55, -0.55).zipWithIndex.foreach {
      case (roll, k) =>
        val cy = math.cos(roll) * 0.5
        val sy = math.sin(roll) * 0.5
        val o  = k * 4
        val _  = positions.push(0.0, -sy, -cy, 1.0, -sy, -cy, 1.0, sy, cy, 0.0, sy, cy)
        val _  = uvs.push(0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0)
        (0 until 4).foreach { _ =>
          val _ = normals.push(0.35, 0.94, 0.0)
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

  private val firMaterial: Obj = Gl.standard(
    js.Dynamic
      .literal(
        map = firTexture,
        alphaTest = 0.38,
        alphaToCoverage = true,
        roughness = 0.85,
        emissive = 0x16301a,
        emissiveIntensity = 0.12,
      )
  )

  private val dummy: Obj = {
    val result = Gl.object3d()
    result.rotation.order = "YZX"
    result
  }

  /** Many sprigs as one instanced mesh in `parent`. `tint` gives the brightness of the sprig with
    * a number, from 0 to 1.
    */
  def sprigs(items: List[Sprig], parent: Obj, tint: Int => Double): Obj = {
    val mesh   = Gl.instancedMesh(sprigGeometry, firMaterial, items.length)
    val colour = Gl.colourOf(0xffffff)
    items.zipWithIndex.foreach {
      case (sprig, index) =>
        val _     = dummy.position.set(sprig.x, sprig.y, sprig.z)
        val _     = dummy.rotation.set(sprig.roll, sprig.yaw, sprig.tilt)
        val _     = dummy.scale.set(sprig.length, sprig.width * 0.6, sprig.width)
        val _     = dummy.updateMatrix()
        val _     = mesh.setMatrixAt(index, dummy.matrix)
        val light = tint(index)
        val _     = mesh.setColorAt(index, colour.setRGB(light, light, light))
    }
    mesh.castShadow = true
    mesh.receiveShadow = true
    val _      = parent.add(mesh)
    mesh
  }

  /** Many sprigs with the brightness of the design for garlands and wreaths. */
  def sprigs(items: List[Sprig], parent: Obj): Obj =
    sprigs(items, parent, index => 0.82 + ((index * 7919) % 100).toDouble / 280.0)

  // --- points of light -------------------------------------------------------------------------------

  private var fairyMaterials: List[(Obj, Double)] = Nil // scalafix:ok DisableSyntax.var

  private val FairyVertex: String =
    "attribute float aPhase; uniform float uTime, uSize, uScale; varying float vTw;" +
      "void main(){ vec4 mv = modelViewMatrix * vec4(position, 1.0); vTw = 0.74 + 0.26 * sin(uTime * (1.1 + fract(aPhase * 7.0) * 2.4) + aPhase * 6.283);" +
      "gl_PointSize = uSize * uScale * vTw / (-mv.z); gl_Position = projectionMatrix * mv; }"

  private val FairyFragment: String =
    "uniform vec3 uColor; uniform float uK; varying float vTw;" +
      "void main(){ float r = length(gl_PointCoord - 0.5) * 2.0; float halo = smoothstep(1.0, 0.0, r); float core = smoothstep(0.34, 0.06, r);" +
      "float a = halo * halo * 0.42 + core; gl_FragColor = vec4(uColor * uK * (0.55 + vTw * 0.6) * a + vec3(1.0, 0.92, 0.8) * core * uK * 0.5, 1.0); }"

  /** Points of light that twinkle. `points` has x, y and z of each point, one after the other.
    * `size` is the size of a point in metres, and `gain` makes the points brighter.
    */
  def fairy(points: List[Double], size: Double, parent: Obj, colour: Int, gain: Double): Obj = {
    val count    = points.length / 3
    val random   = kit.random(count * 13 + 1)
    val phases   = new Float32Array(count)
    (0 until count).foreach(index => phases(index) = random.next().toFloat)
    val geometry = Gl.bufferGeometry()
    val _        = geometry.setAttribute("position", Gl.floatAttribute(Gl.floats(points), 3))
    val _        = geometry.setAttribute("aPhase", Gl.floatAttribute(phases, 1))
    val material = Gl.shader(
      js.Dynamic
        .literal(
          uniforms = js
            .Dynamic
            .literal(
              uTime = js.Dynamic.literal(value = 0.0),
              uSize = js.Dynamic.literal(value = size),
              uScale = js.Dynamic.literal(value = 600.0),
              uColor = js.Dynamic.literal(value = Gl.colourOf(colour)),
              uK = js.Dynamic.literal(value = 1.0),
            ),
          vertexShader = FairyVertex,
          fragmentShader = FairyFragment,
          blending = Gl.AdditiveBlending,
          depthWrite = false,
          transparent = true,
        )
    )
    fairyMaterials = (material, gain) :: fairyMaterials
    val result   = Gl.points(geometry, material)
    result.frustumCulled = false
    val _        = parent.add(result)
    result
  }

  /** Points of warm light with the colour of the design. */
  def fairy(points: List[Double], size: Double, parent: Obj): Obj = fairy(points, size, parent, 0xffc070, 1.0)

  /** The size of the points of light for a camera whose picture is not the page, such as the camera
    * of the picture of the reflections. The next frame sets the size for the page again.
    */
  def fairyScale(scale: Double): Unit =
    fairyMaterials.foreach { case (material, _) => material.uniforms.uScale.value = scale }

  kit.onFrame { (seconds, _, look) =>
    val fov   = kit.camera.fov.asInstanceOf[Double]
    val scale = kit.pixelHeight / (2.0 * math.tan(math.toRadians(fov / 2.0)))
    fairyMaterials.foreach {
      case (material, gain) =>
        material.uniforms.uTime.value = seconds
        material.uniforms.uScale.value = scale
        material.uniforms.uK.value = 2.3 * look.glow * gain
    }
  }

  // --- garlands, bows and wreaths ----------------------------------------------------------------------

  private val berryMaterial: Obj = kit.shiny(0xb3121d, 0.25)
  private val bowMaterial: Obj   = kit.std(0xb3121d, 0.5)
  private val bowDark: Obj       = kit.std(0x7e0c14, 0.55)

  /** A garland along a list of points in `parent`, with warm lights. `thick` is its thickness in
    * metres. A garland that is not `bare` has red berries.
    */
  def garland(points: List[Vec3], thick: Double, seed: Int, parent: Obj, bare: Boolean): Unit = {
    val r       = kit.random(seed)
    val curve   = Gl.curve(points)
    val length  = curve.getLength().asInstanceOf[Double]
    val count   = math.round(length * 60.0).toInt
    val at      = Gl.vector3(0.0, 0.0, 0.0)
    val tangent = Gl.vector3(0.0, 0.0, 0.0)
    val items   = js.Array[Sprig]()
    val lights  = js.Array[Double]()
    (0 until count).foreach { i =>
      val k    = math.min(1.0, (i.toDouble + r.next()) / count.toDouble)
      val _    = curve.getPointAt(k, at)
      val _    = curve.getTangentAt(k, tangent)
      val px   = at.x.asInstanceOf[Double]
      val py   = at.y.asInstanceOf[Double]
      val pz   = at.z.asInstanceOf[Double]
      val yaw  = math.atan2(-tangent.z.asInstanceOf[Double], tangent.x.asInstanceOf[Double]) +
        (if (r.next() < 0.5) 0.0 else math.Pi)
      val long = thick * (1.9 + r.next() * 1.5)
      val x    = px + (r.next() - 0.5) * thick * 0.5
      val y    = py + (r.next() - 0.5) * thick * 0.5
      val z    = pz + (r.next() - 0.5) * thick * 0.5
      val turn = yaw + (r.next() - 0.5) * 1.5
      val tilt = (r.next() - 0.5) * 1.4
      val roll = r.next() * 6.28
      val _    = items.push(Sprig(x, y, z, turn, tilt, roll, long, long * 0.62))
      if (i          % 3 === 0) {
        val lx = px + (r.next() - 0.5) * thick * 1.6
        val ly = py + (r.next() - 0.5) * thick * 1.6
        val lz = pz + (r.next() - 0.5) * thick * 1.6
        val _  = lights.push(lx, ly, lz)
      } else ()
      if (!bare && i % 11 === 5) {
        val bx = px + (r.next() - 0.5) * thick
        val by = py - thick * 0.5 * r.next()
        val bz = pz + (r.next() - 0.5) * thick
        val _  = kit.sph(thick * 0.3, berryMaterial, bx, by, bz, parent)
      } else ()
    }
    val _       = sprigs(items.toList, parent)
    val _       = fairy(lights.toList, 0.085, parent)
  }

  /** A garland with berries in the room, not in a group. */
  def garland(points: List[Vec3], thick: Double, seed: Int): Unit =
    garland(points, thick, seed, kit.scene, bare = false)

  /** A bow of `size` metres at a place in `parent`, turned by `turnY`. `tails` adds the 2 ends
    * that hang down. It gives the group of the bow.
    */
  def bow(
    size: Double,
    x: Double,
    y: Double,
    z: Double,
    turnY: Double,
    parent: Obj,
    material: Obj,
    knot: Obj,
    tails: Boolean,
  ): Obj = {
    val group = kit.group(x, y, z, turnY, parent)
    List(-1.0, 1.0).foreach { side =>
      val loop = Gl.mesh(Gl.torusGeometry(size * 0.3, size * 0.075, 8, 18), material)
      val _    = loop.position.set(side * size * 0.34, size * 0.05, 0.0)
      val _    = loop.scale.set(1.15, 0.72, 1.5)
      loop.rotation.z = side * 0.35
      val _    = kit.add(loop, group)
      if (tails) {
        val tail = Gl.mesh(Gl.boxGeometry(size * 0.22, size * 0.75, size * 0.03), material)
        val _    = tail.position.set(side * size * 0.2, -size * 0.42, 0.0)
        tail.rotation.z = side * 0.32
        val _    = kit.add(tail, group)
      } else ()
    }
    val _     = kit.sph(size * 0.11, knot, 0.0, 0.0, size * 0.03, group)
    group
  }

  /** A bow in one material. */
  def bow(
    size: Double,
    x: Double,
    y: Double,
    z: Double,
    turnY: Double,
    parent: Obj,
    material: Obj,
    tails: Boolean
  ): Obj =
    bow(size, x, y, z, turnY, parent, material, material, tails)

  /** A red bow with tails. */
  def bow(size: Double, x: Double, y: Double, z: Double, turnY: Double, parent: Obj): Obj =
    bow(size, x, y, z, turnY, parent, bowMaterial, bowDark, tails = true)

  /** A red bow with tails in the room, not in a group. */
  def bow(size: Double, x: Double, y: Double, z: Double, turnY: Double): Obj = bow(size, x, y, z, turnY, kit.scene)

  /** A wreath on a wall. `turnY` turns it to face into the room. It gives the group of the wreath. */
  def wreath(x: Double, y: Double, z: Double, turnY: Double, radius: Double, seed: Int): Obj = {
    val group  = kit.group(x, y, z, turnY)
    val r      = kit.random(seed)
    val count  = math.round(radius * 420.0).toInt
    val items  = js.Array[Sprig]()
    val lights = js.Array[Double]()
    (0 until count).foreach { i =>
      val angle = i.toDouble / count.toDouble * 6.283 + r.next() * 0.1
      val ring  = radius * (0.88 + r.next() * 0.3)
      val long  = radius * (0.6 + r.next() * 0.35)
      // The design takes one number here that it does not use. This call keeps the same wreath.
      val _     = r.next()
      val cx    = math.cos(angle) * ring
      val cy    = math.sin(angle) * ring
      val depth = 0.03 + r.next() * 0.07
      val yaw   = (r.next() - 0.5) * 0.9
      val tilt  = angle + math.Pi / 2.0 + (r.next() - 0.5) * 0.9
      val roll  = math.Pi / 2.0 + (r.next() - 0.5) * 1.4
      val _     = items.push(Sprig(cx, cy, depth, yaw, tilt, roll, long, long * 0.62))
      if (i % 4 === 0) {
        val _ = lights.push(cx, cy, 0.13 + r.next() * 0.04)
      } else ()
      if (i % 13 === 3) {
        val _ =
          kit.sph(radius * 0.085, if (r.next() < 0.6) berryMaterial else kit.shiny(0xd9a441, 0.25), cx, cy, 0.12, group)
      } else ()
    }
    val _      = sprigs(items.toList, group)
    val _      = fairy(lights.toList, 0.08, group)
    val _      = bow(radius * 0.75, 0.0, -radius * 0.98, 0.16, 0.0, group)
    group
  }

  // scalafix:on DisableSyntax.asInstanceOf
}
