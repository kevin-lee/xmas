package kevinlee.xmas.three

import kevinlee.xmas.model.Vec3
import kevinlee.xmas.room.Mesh

import scala.scalajs.js
import scala.scalajs.js.typedarray.{Float32Array, Uint32Array}
import typings.three.examplesJsmEnvironmentsRoomEnvironmentMod.RoomEnvironment
import typings.three.examplesJsmGeometriesRoundedBoxGeometryMod.RoundedBoxGeometry
import typings.three.examplesJsmPostprocessingGtaopassMod.GTAOPass
import typings.three.examplesJsmPostprocessingPassMod.FullScreenQuad
import typings.three.mod as THREE
import typings.three.srcCoreObject3DMod.Object3DEventMap
import typings.three.srcTexturesTextureMod.Texture

/** Small helpers that make three.js objects for the room.
  *
  * The room has many kinds of objects with long type parameters in the generated three.js types.
  * These helpers take the constructor of each class from those types, so that the bundle has only
  * the classes that the code uses, and they give the objects as `js.Dynamic`. All of this stays in
  * the package `three`.
  */
private[three] object Gl {

  // scalafix:off DisableSyntax.asInstanceOf

  type Obj = js.Dynamic

  private type EventMap = Object3DEventMap

  private def make(constructor: js.Dynamic, args: js.Any*): Obj = js.Dynamic.newInstance(constructor)(args*)

  def dynamic(value: js.Any): Obj = value.asInstanceOf[js.Dynamic]

  val DoubleSide: js.Any       = THREE.DoubleSide.asInstanceOf[js.Any]
  val AdditiveBlending: js.Any = THREE.AdditiveBlending.asInstanceOf[js.Any]
  val SrgbColorSpace: js.Any   = THREE.SRGBColorSpace.asInstanceOf[js.Any]
  val RepeatWrapping: js.Any   = THREE.RepeatWrapping.asInstanceOf[js.Any]

  val FrontSide: js.Any             = THREE.FrontSide.asInstanceOf[js.Any]
  val BackSide: js.Any              = THREE.BackSide.asInstanceOf[js.Any]
  val NoColorSpace: js.Any          = THREE.NoColorSpace.asInstanceOf[js.Any]
  val ClampToEdgeWrapping: js.Any   = THREE.ClampToEdgeWrapping.asInstanceOf[js.Any]
  val LinearFilter: js.Any          = THREE.LinearFilter.asInstanceOf[js.Any]
  val PcfShadowMap: js.Any          = THREE.PCFShadowMap.asInstanceOf[js.Any]
  val AcesFilmicToneMapping: js.Any = THREE.ACESFilmicToneMapping.asInstanceOf[js.Any]
  val HalfFloatType: js.Any         = THREE.HalfFloatType.asInstanceOf[js.Any]

  val NeutralToneMapping: js.Any       = THREE.NeutralToneMapping.asInstanceOf[js.Any]
  val LinearMipmapLinearFilter: js.Any = THREE.LinearMipmapLinearFilter.asInstanceOf[js.Any]

  /** A shader with no code from three.js in front of it. */
  def rawShader(params: js.Object): Obj = make(js.constructorOf[THREE.RawShaderMaterial], params)

  /** A picture that the renderer draws into. It gets its size later. */
  def renderTarget(params: js.Object): Obj = make(js.constructorOf[THREE.WebGLRenderTarget[Texture]], 4, 4, params)

  /** The depth of each pixel of a picture, as a texture that a shader can read. */
  def depthTexture(): Obj = make(js.constructorOf[THREE.DepthTexture], 4, 4)

  /** 6 square pictures of `size` pixels, for a view in all directions. */
  def cubeRenderTarget(size: Int, params: js.Object): Obj =
    make(js.constructorOf[THREE.WebGLCubeRenderTarget], size, params)

  /** A camera that looks in all 6 directions and draws into `target`. */
  def cubeCamera(near: Double, far: Double, target: Obj): Obj =
    make(js.constructorOf[THREE.CubeCamera], near, far, target)

  /** A triangle that covers the picture, for a pass that changes each pixel. */
  def fullScreenQuad(material: Obj): Obj = make(js.constructorOf[FullScreenQuad], material)

  /** The pass that finds how much the things round a pixel hide the light (ambient occlusion). */
  def occlusionPass(scene: Obj, camera: Obj): Obj = make(js.constructorOf[GTAOPass], scene, camera, 4, 4)

  def perspectiveCamera(): Obj = make(js.constructorOf[THREE.PerspectiveCamera])

  def plane(): Obj = make(js.constructorOf[THREE.Plane])

  def vector4(x: Double, y: Double, z: Double, w: Double): Obj = dynamic(new THREE.Vector4(x, y, z, w))

  /** A colour from a number such as `0x5a3420`. */
  def colourOf(hex: Int): Obj = dynamic(new THREE.Color(hex.toDouble))

  /** A colour from 3 linear parts. A part above 1 is brighter than white, for the bloom. */
  def colourRgb(red: Double, green: Double, blue: Double): Obj = dynamic(new THREE.Color(red, green, blue))

  def vector2(x: Double, y: Double): Obj = dynamic(new THREE.Vector2(x, y))

  def vector3(x: Double, y: Double, z: Double): Obj = dynamic(new THREE.Vector3(x, y, z))

  def euler(x: Double, y: Double, z: Double): Obj = make(js.constructorOf[THREE.Euler], x, y, z)

  def emptyQuaternion(): Obj = dynamic(new THREE.Quaternion())

  def object3d(): Obj = make(js.constructorOf[THREE.Object3D[EventMap]])

  /** A plane with `widthSegments` by `heightSegments` parts, for a surface that is not flat. */
  def planeGeometry(width: Double, height: Double, widthSegments: Int, heightSegments: Int): Obj =
    make(js.constructorOf[THREE.PlaneGeometry], width, height, widthSegments, heightSegments)

  def sphereGeometry(radius: Double, widthSegments: Int, heightSegments: Int): Obj =
    make(js.constructorOf[THREE.SphereGeometry], radius, widthSegments, heightSegments)

  /** A shape that turns about the vertical axis. `profile` has the points of its side as (radius, height). */
  def latheGeometry(profile: List[(Double, Double)], segments: Int): Obj =
    make(
      js.constructorOf[THREE.LatheGeometry],
      js.Array(profile.map { case (radius, height) => vector2(radius, height) }*),
      segments,
    )

  /** A smooth curve through points. */
  def curve(points: List[Vec3]): Obj =
    make(js.constructorOf[THREE.CatmullRomCurve3], js.Array(points.map(vector)*))

  /** A smooth curve through points, with the tension of the design for a handle. */
  def curve(points: List[Vec3], tension: Double): Obj =
    make(js.constructorOf[THREE.CatmullRomCurve3], js.Array(points.map(vector)*), false, "catmullrom", tension)

  def tubeGeometry(path: Obj, tubularSegments: Int, radius: Double, radialSegments: Int): Obj =
    make(js.constructorOf[THREE.TubeGeometry], path, tubularSegments, radius, radialSegments)

  def torusGeometry(radius: Double, tube: Double, radialSegments: Int, tubularSegments: Int, arc: Double): Obj =
    make(js.constructorOf[THREE.TorusGeometry], radius, tube, radialSegments, tubularSegments, arc)

  /** An empty flat shape. Draw it with `moveTo`, `lineTo`, `quadraticCurveTo` and `bezierCurveTo`. */
  def shape(): Obj = make(js.constructorOf[THREE.Shape])

  /** An empty path, for a hole of a shape. */
  def path(): Obj = make(js.constructorOf[THREE.Path])

  def shapeGeometry(shape: Obj, curveSegments: Int): Obj =
    make(js.constructorOf[THREE.ShapeGeometry], shape, curveSegments)

  def extrudeGeometry(shape: Obj, options: js.Object): Obj =
    make(js.constructorOf[THREE.ExtrudeGeometry], shape, options)

  /** A box with round edges. */
  def roundedBoxGeometry(width: Double, height: Double, depth: Double, radius: Double): Obj =
    make(js.constructorOf[RoundedBoxGeometry], width, height, depth, 4, radius)

  /** The simple room that gives the reflections of the shiny things. */
  def roomEnvironment(): Obj = make(js.constructorOf[RoomEnvironment])

  /** A material with a sheen or a clear coat: carpet and leather. */
  def physical(params: js.Object): Obj = make(js.constructorOf[THREE.MeshPhysicalMaterial], params)

  def shader(params: js.Object): Obj = make(js.constructorOf[THREE.ShaderMaterial], params)

  def spotLight(hex: Int, intensity: Double, distance: Double, angle: Double, penumbra: Double, decay: Double): Obj =
    make(js.constructorOf[THREE.SpotLight], colourOf(hex), intensity, distance, angle, penumbra, decay)

  def canvasTexture(canvas: org.scalajs.dom.html.Canvas): Obj = make(js.constructorOf[THREE.CanvasTexture], canvas)

  def raycaster(): Obj = make(js.constructorOf[THREE.Raycaster])

  def colour(hex: String): Obj = dynamic(new THREE.Color(hex))

  def vector(v: Vec3): Obj = dynamic(new THREE.Vector3(v.x, v.y, v.z))

  def group(): Obj = make(js.constructorOf[THREE.Group[EventMap]])

  def boxGeometry(width: Double, height: Double, depth: Double): Obj =
    make(js.constructorOf[THREE.BoxGeometry], width, height, depth)

  /** A box with its height in `heightSegments` parts, so that the points of its sides can have colours at each height. */
  def boxGeometry(width: Double, height: Double, depth: Double, heightSegments: Int): Obj =
    make(js.constructorOf[THREE.BoxGeometry], width, height, depth, 1, heightSegments, 1)

  def planeGeometry(width: Double, height: Double): Obj =
    make(js.constructorOf[THREE.PlaneGeometry], width, height)

  def circleGeometry(radius: Double, segments: Int): Obj =
    make(js.constructorOf[THREE.CircleGeometry], radius, segments)

  def cylinderGeometry(top: Double, bottom: Double, height: Double, segments: Int, open: Boolean): Obj =
    make(js.constructorOf[THREE.CylinderGeometry], top, bottom, height, segments, 1, open)

  /** A closed cylinder. */
  def cylinderGeometry(top: Double, bottom: Double, height: Double, segments: Int): Obj =
    cylinderGeometry(top, bottom, height, segments, open = false)

  /** A part of the side of a cylinder with no ends, from the angle `start` for the angle `length`. */
  def cylinderArcGeometry(radius: Double, height: Double, segments: Int, start: Double, length: Double): Obj =
    make(js.constructorOf[THREE.CylinderGeometry], radius, radius, height, segments, 1, true, start, length)

  /** A cone with `segments` sides. Its tip is at the top. */
  def coneGeometry(radius: Double, height: Double, segments: Int): Obj =
    make(js.constructorOf[THREE.ConeGeometry], radius, height, segments)

  /** The side of a cone with no base. */
  def openConeGeometry(radius: Double, height: Double, segments: Int): Obj =
    make(js.constructorOf[THREE.ConeGeometry], radius, height, segments, 1, true)

  /** The lower half of a sphere, as a bowl. */
  def bowlGeometry(radius: Double, widthSegments: Int, heightSegments: Int): Obj =
    make(
      js.constructorOf[THREE.SphereGeometry],
      radius,
      widthSegments,
      heightSegments,
      0.0,
      math.Pi * 2.0,
      math.Pi / 2.0,
      math.Pi / 2.0,
    )

  /** A full ring. */
  def torusGeometry(radius: Double, tube: Double, radialSegments: Int, tubularSegments: Int): Obj =
    torusGeometry(radius, tube, radialSegments, tubularSegments, math.Pi * 2.0)

  /** A flat picture that always faces the camera. */
  def sprite(material: Obj): Obj = make(js.constructorOf[THREE.Sprite[EventMap]], material)

  def spriteMaterial(params: js.Object): Obj = make(js.constructorOf[THREE.SpriteMaterial], params)

  def bufferGeometry(): Obj = make(js.constructorOf[THREE.BufferGeometry[js.Any]])

  def floatAttribute(values: Float32Array, itemSize: Int): Obj =
    make(js.constructorOf[THREE.BufferAttribute], values, itemSize)

  /** Numbers as an array of 32-bit numbers, for an attribute of a geometry. */
  def floats(values: Iterable[Double]): Float32Array = {
    val result = new Float32Array(values.size)
    values.iterator.zipWithIndex.foreach { case (value, index) => result(index) = value.toFloat }
    result
  }

  private def indexed(positions: Float32Array, normals: Float32Array, triangles: Uint32Array): Obj = {
    val geometry = bufferGeometry()
    val _        = geometry.setAttribute("position", floatAttribute(positions, 3))
    val _        = geometry.setAttribute("normal", floatAttribute(normals, 3))
    val _        = geometry.setIndex(make(js.constructorOf[THREE.BufferAttribute], triangles, 1))
    geometry
  }

  private def put(target: Float32Array, index: Int, value: Vec3): Unit = {
    target(index * 3) = value.x.toFloat
    target(index * 3 + 1) = value.y.toFloat
    target(index * 3 + 2) = value.z.toFloat
  }

  /** The geometry of a mesh. `uv` gives the place in the picture of the material for a point of
    * the mesh, from 0 to 1 on each axis.
    */
  def geometry(mesh: Mesh)(uv: Vec3 => (Double, Double)): Obj = {
    val count     = mesh.positions.length
    val positions = new Float32Array(count * 3)
    val normals   = new Float32Array(count * 3)
    val uvs       = new Float32Array(count * 2)
    mesh.positions.indices.foreach { index =>
      val at     = mesh.positions(index)
      put(positions, index, at)
      put(normals, index, mesh.normals(index))
      val (u, v) = uv(at)
      uvs(index * 2) = u.toFloat
      uvs(index * 2 + 1) = v.toFloat
    }
    val triangles = new Uint32Array(mesh.triangles.length)
    mesh.triangles.indices.foreach(index => triangles(index) = mesh.triangles(index).toDouble)
    val result    = indexed(positions, normals, triangles)
    val _         = result.setAttribute("uv", floatAttribute(uvs, 2))
    result
  }

  /** One geometry for many meshes, each in one colour. The material must use the colours of the
    * points.
    */
  def colouredGeometry(parts: List[(Mesh, String)]): Obj = {
    val count     = parts.map { case (mesh, _) => mesh.positions.length }.sum
    val positions = new Float32Array(count * 3)
    val normals   = new Float32Array(count * 3)
    val colours   = new Float32Array(count * 3)
    val triangles = new Uint32Array(parts.map { case (mesh, _) => mesh.triangles.length }.sum)
    val _         = parts.foldLeft((0, 0)) {
      case ((pointStart, triangleStart), (mesh, hex)) =>
        // The 3 parts of a colour are linear numbers, as the colours of the points must be.
        val tint  = colour(hex)
        val red   = tint.r.asInstanceOf[Double].toFloat
        val green = tint.g.asInstanceOf[Double].toFloat
        val blue  = tint.b.asInstanceOf[Double].toFloat
        mesh.positions.indices.foreach { index =>
          val at = pointStart + index
          put(positions, at, mesh.positions(index))
          put(normals, at, mesh.normals(index))
          colours(at * 3) = red
          colours(at * 3 + 1) = green
          colours(at * 3 + 2) = blue
        }
        mesh.triangles.indices.foreach { index =>
          triangles(triangleStart + index) = (pointStart + mesh.triangles(index)).toDouble
        }
        (pointStart + mesh.positions.length, triangleStart + mesh.triangles.length)
    }
    val result    = indexed(positions, normals, triangles)
    val _         = result.setAttribute("color", floatAttribute(colours, 3))
    result
  }

  /** A material that the lights of the room change. */
  def standard(params: js.Object): Obj = make(js.constructorOf[THREE.MeshStandardMaterial], params)

  /** A material that no light changes: screens, the sky, glows. */
  def basic(params: js.Object): Obj = make(js.constructorOf[THREE.MeshBasicMaterial], params)

  def pointsMaterial(params: js.Object): Obj = make(js.constructorOf[THREE.PointsMaterial], params)

  def mesh(geometry: Obj, material: Obj): Obj =
    make(js.constructorOf[THREE.Mesh[THREE.BoxGeometry, THREE.MeshStandardMaterial, EventMap]], geometry, material)

  def instancedMesh(geometry: Obj, material: Obj, count: Int): Obj =
    make(
      js.constructorOf[THREE.InstancedMesh[THREE.BoxGeometry, THREE.MeshStandardMaterial, js.Any]],
      geometry,
      material,
      count,
    )

  def points(geometry: Obj, material: Obj): Obj =
    make(
      js.constructorOf[THREE.Points[THREE.BufferGeometry[js.Any], THREE.PointsMaterial, EventMap]],
      geometry,
      material,
    )

  def hemisphereLight(sky: String, ground: String, intensity: Double): Obj =
    make(js.constructorOf[THREE.HemisphereLight], colour(sky), colour(ground), intensity)

  def directionalLight(hex: String, intensity: Double): Obj =
    make(js.constructorOf[THREE.DirectionalLight], colour(hex), intensity)

  def pointLight(hex: String, intensity: Double, distance: Double, decay: Double): Obj =
    make(js.constructorOf[THREE.PointLight], colour(hex), intensity, distance, decay)

  def matrix(): Obj = make(js.constructorOf[THREE.Matrix4])

  def place(obj: Obj, at: Vec3): Unit = {
    val _ = obj.position.set(at.x, at.y, at.z)
  }

  def add(parent: Obj, children: Obj*): Unit =
    children.foreach { child =>
      val _ = parent.add(child)
    }

  /** Frees the geometries, the materials and the textures of a tree of objects. */
  def disposeTree(root: Obj): Unit = {
    val visit: js.Function1[js.Dynamic, Unit] = obj => {
      if (!js.isUndefined(obj.geometry)) {
        val _ = obj.geometry.applyDynamic("dispose")()
      } else ()
      if (!js.isUndefined(obj.material)) {
        val materials: js.Array[js.Dynamic] =
          if (js.Array.isArray(obj.material)) obj.material.asInstanceOf[js.Array[js.Dynamic]]
          else js.Array(obj.material)
        materials.foreach { material =>
          List("map", "emissiveMap", "alphaMap", "bumpMap").foreach { key =>
            val texture = material.selectDynamic(key)
            if (!js.isUndefined(texture) && texture != null) { // scalafix:ok DisableSyntax.null
              val _ = texture.applyDynamic("dispose")()
            } else ()
          }
          val _ = material.applyDynamic("dispose")()
        }
      } else ()
    }
    val _                                     = root.traverse(visit)
  }

  // scalafix:on DisableSyntax.asInstanceOf
}
