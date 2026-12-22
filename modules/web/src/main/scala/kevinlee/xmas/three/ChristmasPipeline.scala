package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.*
import kevinlee.xmas.three.Gl.Obj
import kevinlee.xmas.three.CanvasPaint.Ctx

import scala.scalajs.js
import typings.three.examplesJsmPostprocessingUnrealBloomPassMod.UnrealBloomPass
import typings.three.mod as THREE

/** The render passes of the room (issue 119), from the mock-up `xr-cine.js`:
  *
  *   1. The scene, into a picture that also has the depth of each pixel.
  *   1. The contact shadows from that depth, at half the width and half the height.
  *   1. The scene picture with the contact shadows, the haze and the moonlight shafts.
  *   1. The bloom.
  *   1. Tone mapping, the colour grade, the vignette, the grain and the colour fringe.
  *
  * It also makes the reflection picture from the room itself, the mirror picture of the glossy
  * floor, and the shadows of the 2 lamps and of the light in the tree. The contact shadows, the
  * mirror picture, these shadows and the shafts are the heavy effects: a phone does not get them.
  *
  * Call `ready` after all parts of the room are built.
  */
final private[three] class ChristmasPipeline(
  renderer: THREE.WebGLRenderer,
  kit: ChristmasKit,
  pmrem: Obj,
  quality: ChristmasQuality,
) {

  // scalafix:off DisableSyntax.asInstanceOf

  private val scene: Obj  = kit.scene
  private val camera: Obj = kit.camera
  private val gl: Obj     = Gl.dynamic(renderer)

  private val heavy: Boolean = quality.heavy === HeavyEffects.On

  private def uniform(value: js.Any): js.Dynamic = js.Dynamic.literal(value = value)

  private def colour(tint: kevinlee.xmas.room.Tint): Obj = Gl.colourRgb(tint.red, tint.green, tint.blue)

  // --- the scene picture, and the pass for the air ------------------------------------------------

  private val depth: Obj       = Gl.depthTexture()
  private val sceneTarget: Obj = Gl.renderTarget(
    js.Dynamic.literal(`type` = Gl.HalfFloatType, samples = quality.samples, depthTexture = depth)
  )
  private val workTarget: Obj  = Gl.renderTarget(js.Dynamic.literal(`type` = Gl.HalfFloatType))

  /** The parts of the window that let the moonlight through: 3 sashes, each with 2 by 3 panes. */
  private val windowMask: Obj = kit.dataTex(256, 256, Wrap.Clamp)(ChristmasPipeline.paintWindowMask)

  private val air: Obj     = Gl.shader(
    js.Dynamic
      .literal(
        uniforms = js
          .Dynamic
          .literal(
            tDiffuse = uniform(windowMask),
            tDepth = uniform(depth),
            tMask = uniform(windowMask),
            tAO = uniform(windowMask),
            uAO = uniform(0.0),
            uProjInv = uniform(Gl.matrix()),
            uCamWorld = uniform(Gl.matrix()),
            uCamPos = uniform(Gl.vector3(0.0, 0.0, 0.0)),
            uLight = uniform(Gl.vector(MoonShaft.Direction)),
            uWin = uniform(
              Gl.vector4(ChristmasRoom.WindowHalfWidth, ChristmasRoom.Sill, ChristmasRoom.WindowTop, MoonShaft.WindowZ)
            ),
            uHaze = uniform(ChristmasHaze.Density),
            uShaft = uniform(if (heavy) MoonShaft.Strength else 0.0),
            uWarm = uniform(colour(ChristmasHaze.Warm)),
            uCold = uniform(colour(ChristmasHaze.Cold)),
            uMoon = uniform(colour(MoonShaft.Colour)),
          ),
        vertexShader = ChristmasShaders.QuadVertex,
        fragmentShader = ChristmasShaders.Air,
        depthTest = false,
        depthWrite = false,
      )
  )
  private val airQuad: Obj = Gl.fullScreenQuad(air)

  /** The pass of the contact shadows. `GTAOPass` of three.js 0.170 throws when it gets a depth
    * texture as a parameter (`setGBuffer` reads `normalRenderTarget`, which does not exist then).
    * So the pass is made with its own buffers, and then it gets the depth of the scene picture. It
    * finds the directions of the surfaces from the depth, and it does not draw the scene again.
    * Its output is off: the pass for the air darkens the scene picture with the result.
    */
  private val occlusion: Option[Obj] = Option.when(heavy) {
    val pass = Gl.occlusionPass(scene, camera)
    pass.depthTexture = depth
    pass.normalTexture = js.undefined
    pass.updateDynamic("_renderGBuffer")(false)
    List(pass.gtaoMaterial, pass.pdMaterial).foreach { material =>
      material.defines.NORMAL_VECTOR_TYPE = 0
      material.defines.DEPTH_SWIZZLING = "x"
      material.uniforms.tNormal.value = js.undefined
      material.uniforms.tDepth.value = depth
      material.needsUpdate = true
    }
    val _    = pass.updateGtaoMaterial(
      js.Dynamic
        .literal(
          radius = ContactShadow.Radius,
          distanceExponent = 1.3,
          thickness = 1.2,
          distanceFallOff = 1.0,
          scale = 1.15,
          samples = 16,
          screenSpaceRadius = false,
        )
    )
    val _    = pass.updatePdMaterial(
      js.Dynamic
        .literal(
          lumaPhi = 10.0,
          depthPhi = 2.0,
          normalPhi = 3.0,
          radius = 6.0,
          radiusExponent = 1.4,
          rings = 2.0,
          samples = 16
        )
    )
    pass.output = ChristmasPipeline.OcclusionOutputOff
    pass
  }

  val bloom: UnrealBloomPass = new UnrealBloomPass(new THREE.Vector2(256.0, 256.0), 0.5, 0.75, 0.9)

  private val last: Obj     = {
    val grade = ChristmasGrade.Hearth
    val lens  = ChristmasLens.Film
    Gl.rawShader(
      js.Dynamic
        .literal(
          uniforms = js
            .Dynamic
            .literal(
              tDiffuse = uniform(windowMask),
              toneMappingExposure = uniform(1.0),
              uTime = uniform(0.0),
              uPx = uniform(1.0),
              uShadowTint = uniform(Gl.vector3(grade.shadow.red, grade.shadow.green, grade.shadow.blue)),
              uHighTint = uniform(Gl.vector3(grade.highlight.red, grade.highlight.green, grade.highlight.blue)),
              uContrast = uniform(grade.contrast),
              uSat = uniform(grade.saturation),
              uLift = uniform(grade.lift),
              uVignette = uniform(lens.vignette),
              uGrain = uniform(lens.grain),
              uFringe = uniform(lens.fringe),
            ),
          vertexShader = ChristmasShaders.FinalVertex,
          fragmentShader = ChristmasShaders.Final,
          depthTest = false,
          depthWrite = false,
        )
    )
  }
  private val lastQuad: Obj = Gl.fullScreenQuad(last)

  // --- lights that draw their shadows only when something changes -----------------------------------

  /** The light in the tree. It casts the shadows of the branches and of the gifts into the room. */
  private val treeCore: Option[Obj] = Option.when(heavy) {
    val light = Gl.pointLight("#ffb468", 0.0, 6.5, 1.7)
    val _     = light.position.set(0.0, 1.05, 0.0)
    light.castShadow = true
    val _     = light.shadow.mapSize.set(1024, 1024)
    light.shadow.bias = -0.004
    light.shadow.normalBias = 0.015
    light.shadow.radius = 2.5
    light.shadow.autoUpdate = false
    light.shadow.camera.near = 0.05
    val _     = scene.add(light)
    light
  }

  // Mutable interop state, confined to this three.js boundary.
  // scalafix:off DisableSyntax.var
  private var shadowLamps: List[Obj]                   = Nil
  private var fixedLights: List[Obj]                   = Nil
  private var reflecting: List[(Obj, Double, Boolean)] = Nil
  private var roomPicture: Option[Obj]                 = none[Obj]
  private var stale: Boolean                           = true
  private var mirrorUniforms: List[js.Dynamic]         = Nil
  // scalafix:on DisableSyntax.var

  private def staleShadows(): Unit = {
    fixedLights.foreach(_.shadow.needsUpdate = true)
    shadowLamps.foreach(_.shadow.needsUpdate = true)
    treeCore.foreach(_.shadow.needsUpdate = true)
  }

  // --- the reflection picture, from the room itself -------------------------------------------------

  private val cubeTarget: Obj = Gl.cubeRenderTarget(256, js.Dynamic.literal(`type` = Gl.HalfFloatType))
  private val cubeCamera: Obj = {
    val result = Gl.cubeCamera(0.1, 40.0, cubeTarget)
    val _      = result.position.set(0.0, 1.3, 0.0)
    val _      = scene.add(result)
    result
  }

  private def materialsOf(obj: js.Dynamic): js.Array[js.Dynamic] =
    if (js.isUndefined(obj.material)) js.Array()
    else if (js.Array.isArray(obj.material)) obj.material.asInstanceOf[js.Array[js.Dynamic]]
    else js.Array(obj.material)

  /** The materials that show the reflection picture, each with its strength in the design and if it is metal. */
  private def findReflecting(): List[(Obj, Double, Boolean)] = {
    val found                                 = js.Array[Obj]()
    val visit: js.Function1[js.Dynamic, Unit] = obj =>
      materialsOf(obj).foreach { material =>
        if (!js.isUndefined(material.envMap) && (material.envMap eq kit.environment) && !found.exists(_ eq material)) {
          val _ = found.push(material)
        } else ()
      }
    val _                                     = scene.traverse(visit)
    found.toList.map { material =>
      val metal = !js.isUndefined(material.metalness) && material.metalness.asInstanceOf[Double] >= 0.5
      (material, material.envMapIntensity.asInstanceOf[Double], metal)
    }
  }

  private def use(picture: Obj): Unit = {
    scene.environment = picture
    reflecting.foreach {
      case (material, _, _) =>
        if (!(material.envMap eq picture)) {
          material.envMap = picture
          material.needsUpdate = true
        } else ()
    }
  }

  /** Makes the reflection picture again. Its camera is in the middle of the tree, so the tree hides,
    * apart from its small lights. For this picture the room has the weak studio picture of the first
    * design as its reflections.
    */
  private def capture(): Unit = {
    val hidden    = kit
      .treeGroup
      .toList
      .flatMap(_.children.asInstanceOf[js.Array[js.Dynamic]].toList)
      .filter(child => js.isUndefined(child.isPoints))
      .concat(kit.reflectionsHide)
      .filter(_.visible.asInstanceOf[Boolean])
    hidden.foreach(_.visible = false)
    val intensity = scene.environmentIntensity
    use(kit.environment)
    scene.environmentIntensity = ChristmasLook.Design.environment
    kit.greenery.fairyScale(ChristmasPipeline.CubeSize.toDouble / 2.0)
    val _         = cubeCamera.update(gl, scene)
    roomPicture.foreach(_.applyDynamic("dispose")())
    val made      = pmrem.fromCubemap(cubeTarget.texture)
    roomPicture = made.some
    hidden.foreach(_.visible = true)
    scene.environmentIntensity = intensity
    use(made.texture)
    stale = false
    staleShadows()
  }

  // --- the mirror picture for the glossy floor ------------------------------------------------------

  private val mirrorTarget: Obj = Gl.renderTarget(
    js.Dynamic.literal(`type` = Gl.HalfFloatType, generateMipmaps = true, minFilter = Gl.LinearMipmapLinearFilter)
  )
  private val mirrorCamera: Obj = Gl.perspectiveCamera()
  private val mirrorMatrix: Obj = Gl.matrix()
  private val up: Obj           = Gl.vector3(0.0, 1.0, 0.0)
  private val floorPoint: Obj   = Gl.vector3(0.0, 0.004, 0.0)
  private val eye: Obj          = Gl.vector3(0.0, 0.0, 0.0)
  private val turn: Obj         = Gl.matrix()
  private val ahead: Obj        = Gl.vector3(0.0, 0.0, 0.0)
  private val floorPlane: Obj   = Gl.plane()
  private val clip: Obj         = Gl.vector4(0.0, 0.0, 0.0, 0.0)
  private val corner: Obj       = Gl.vector4(0.0, 0.0, 0.0, 0.0)

  private def glossy(material: Obj): js.Dynamic = {
    val uniforms                                =
      js.Dynamic.literal(tRefl = uniform(mirrorTarget.texture), uReflM = uniform(mirrorMatrix), uReflK = uniform(0.0))
    val compile: js.Function1[js.Dynamic, Unit] = shader => {
      shader.uniforms.tRefl = uniforms.tRefl
      shader.uniforms.uReflM = uniforms.uReflM
      shader.uniforms.uReflK = uniforms.uReflK
      shader.vertexShader = shader
        .vertexShader
        .asInstanceOf[String]
        .replace("#include <common>", ChristmasShaders.GlossVertexHead)
        .replace("#include <project_vertex>", ChristmasShaders.GlossVertexBody)
      shader.fragmentShader = shader
        .fragmentShader
        .asInstanceOf[String]
        .replace("#include <common>", ChristmasShaders.GlossFragmentHead)
        .replace("#include <opaque_fragment>", ChristmasShaders.Gloss + "\n#include <opaque_fragment>")
    }
    val key: js.Function0[String]               = () => "christmas-gloss"
    material.onBeforeCompile = compile
    material.customProgramCacheKey = key
    material.needsUpdate = true
    uniforms
  }

  /** Draws the room as a camera under the floor sees it: the same picture as in a mirror on the floor. */
  private def renderMirror(): Unit = {
    val _ = camera.updateMatrixWorld()
    val _ = eye.setFromMatrixPosition(camera.matrixWorld)
    val _ = turn.extractRotation(camera.matrixWorld)
    val _ = mirrorCamera.position.copy(eye).negate().reflect(up).negate()
    val _ = ahead.set(0.0, 0.0, -1.0).applyMatrix4(turn).add(eye).negate().reflect(up).negate()
    val _ = mirrorCamera.up.set(0.0, 1.0, 0.0).applyMatrix4(turn).reflect(up)
    val _ = mirrorCamera.lookAt(ahead)
    mirrorCamera.near = camera.near
    mirrorCamera.far = camera.far
    val _ = mirrorCamera.updateMatrixWorld()
    val _ = mirrorCamera.projectionMatrix.copy(camera.projectionMatrix)
    val _ = mirrorMatrix
      .set(0.5, 0.0, 0.0, 0.5, 0.0, 0.5, 0.0, 0.5, 0.0, 0.0, 0.5, 0.5, 0.0, 0.0, 0.0, 1.0)
      .multiply(mirrorCamera.projectionMatrix)
      .multiply(mirrorCamera.matrixWorldInverse)
    // The mirror camera must not see things below the floor.
    val _ = floorPlane.setFromNormalAndCoplanarPoint(up, floorPoint).applyMatrix4(mirrorCamera.matrixWorldInverse)
    val _ = clip.set(floorPlane.normal.x, floorPlane.normal.y, floorPlane.normal.z, floorPlane.constant)
    val elements = mirrorCamera.projectionMatrix.elements.asInstanceOf[js.Array[Double]]
    val _        = corner.set(
      (math.signum(clip.x.asInstanceOf[Double]) + elements(8)) / elements(0),
      (math.signum(clip.y.asInstanceOf[Double]) + elements(9)) / elements(5),
      -1.0,
      (1.0 + elements(10)) / elements(14),
    )
    val _        = clip.multiplyScalar(2.0 / clip.dot(corner).asInstanceOf[Double])
    elements(2) = clip.x.asInstanceOf[Double]
    elements(6) = clip.y.asInstanceOf[Double]
    elements(10) = clip.z.asInstanceOf[Double] + 1.0 - 0.003
    elements(14) = clip.w.asInstanceOf[Double]
    kit.floors.foreach { case (mesh, _) => mesh.visible = false }
    val _        = gl.setRenderTarget(mirrorTarget)
    val _        = gl.clear()
    val _        = gl.render(scene, mirrorCamera)
    kit.floors.foreach { case (mesh, _) => mesh.visible = true }
  }

  // --- what the scene tells the pipeline ------------------------------------------------------------

  /** Finds the lamps, the materials and the floors of the room. Call it after all parts are built.
    *
    * `fixed` has the lights of the first design that cast shadows: the moon and the fire. They and
    * the things in their light do not move, so their shadow maps are drawn only when something
    * changes, as the shadow maps of the lamps. Before, they were drawn in each frame, and that was
    * more than half of the draw calls of a frame.
    */
  def ready(fixed: List[Obj]): Unit = {
    ChristmasSurface(kit)
    fixedLights = fixed.filter(_.castShadow.asInstanceOf[Boolean])
    fixedLights.foreach(_.shadow.autoUpdate = false)
    reflecting = findReflecting()
    if (heavy) {
      shadowLamps = kit.lamps.collect { case (light, _, Some(_)) => light }
      shadowLamps.foreach { light =>
        light.castShadow = true
        val _ = light.shadow.mapSize.set(1024, 1024)
        light.shadow.bias = -0.004
        light.shadow.normalBias = 0.02
        light.shadow.radius = 3.0
        light.shadow.autoUpdate = false
      }
      mirrorUniforms = kit.floors.map { case (_, material) => glossy(material) }
    } else ()
    staleShadows()
  }

  /** The strengths that the look of the room gives to the reflections, the light in the tree and the
    * mirror picture of the floor.
    */
  def applyLook(look: ChristmasLook): Unit = {
    scene.environmentIntensity = look.environment
    reflecting.foreach {
      case (material, base, metal) => material.envMapIntensity = base * (if (metal) look.metal else look.reflections)
    }
    if (heavy) {
      kit.floors.foreach {
        case (_, material) =>
          material.envMapIntensity = material.envMapIntensity.asInstanceOf[Double] * FloorMirror.StudioShare
      }
      mirrorUniforms.foreach(_.uReflK.value = FloorMirror.Strength)
    } else ()
    treeCore.foreach(_.intensity = look.treeCore * look.tree)
    last.uniforms.toneMappingExposure.value = look.exposure
    bloom.strength = look.bloom
    stale = true
  }

  /** A lamp is on or off now: the reflection picture and the shadows of the lamps are drawn again. */
  def lampsChanged(): Unit = {
    stale = true
    staleShadows()
  }

  /** The size of the page in CSS pixels, and the number of device pixels for each CSS pixel. */
  def setSize(width: Double, height: Double, ratio: Double): Unit = {
    val w = math.max(2, math.round(width * ratio).toInt)
    val h = math.max(2, math.round(height * ratio).toInt)
    val _ = sceneTarget.setSize(w, h)
    val _ = workTarget.setSize(w, h)
    bloom.setSize(w.toDouble, h.toDouble)
    occlusion.foreach(_.setSize(w / 2, h / 2))
    if (heavy) {
      val _ = mirrorTarget.setSize(math.max(2, w / 2), math.max(2, h / 2))
    } else ()
    last.uniforms.uPx.value = math.max(1.0, ratio * 0.75)
  }

  /** Draws one frame. `seconds` is the clock of the things that move: it stops with reduced motion,
    * so the grain is still then.
    */
  def render(seconds: Double, dt: Double): Unit = {
    if (stale) capture() else ()
    if (heavy) {
      renderMirror()
      // The mirror picture drew the shadows of this frame.
      gl.shadowMap.autoUpdate = false
    } else ()
    val _ = gl.setRenderTarget(sceneTarget)
    val _ = gl.clear()
    val _ = gl.render(scene, camera)
    gl.shadowMap.autoUpdate = true

    occlusion.foreach { pass =>
      val _ = pass.render(gl)
      air.uniforms.tAO.value = pass.gtaoMap
      air.uniforms.uAO.value = ContactShadow.Strength
    }
    air.uniforms.tDiffuse.value = sceneTarget.texture
    val _ = air.uniforms.uProjInv.value.copy(camera.projectionMatrixInverse)
    val _ = air.uniforms.uCamWorld.value.copy(camera.matrixWorld)
    val _ = air.uniforms.uCamPos.value.setFromMatrixPosition(camera.matrixWorld)
    val _ = gl.setRenderTarget(workTarget)
    val _ = airQuad.render(gl)

    // The bloom adds its light to the picture that it reads.
    val _ = Gl.dynamic(bloom).render(gl, workTarget, workTarget, dt, false)

    last.uniforms.tDiffuse.value = workTarget.texture
    last.uniforms.uTime.value = seconds
    renderer.setRenderTarget(null) // scalafix:ok DisableSyntax.null
    val _ = lastQuad.render(gl)
  }

  def dispose(): Unit = {
    List(sceneTarget, workTarget, mirrorTarget, cubeTarget, depth, windowMask, air, last, airQuad, lastQuad)
      .foreach(_.applyDynamic("dispose")())
    occlusion.foreach(_.applyDynamic("dispose")())
    roomPicture.foreach(_.applyDynamic("dispose")())
    bloom.dispose()
  }

  // scalafix:on DisableSyntax.asInstanceOf
}

private[three] object ChristmasPipeline {

  /** The number of pixels of one side of the reflection picture. */
  private val CubeSize: Int = 256

  /** `GTAOPass.OUTPUT.Off`: the pass makes its picture and does not draw into the scene picture. */
  private val OcclusionOutputOff: Int = -1

  /** White where the window has glass, with soft edges, and black where it has wood. */
  private def paintWindowMask(g: Ctx, w: Double, h: Double): Unit = {
    g.fillStyle = "#000"
    g.fillRect(0.0, 0.0, w, h)
    g.asInstanceOf[js.Dynamic].filter = "blur(1.5px)" // scalafix:ok DisableSyntax.asInstanceOf
    g.fillStyle = "#fff"
    val sashWidth  = w / 3.0
    val paneWidth  = (sashWidth - 14.0) / 2.0
    val paneHeight = (h - 16.0) / 3.0
    for {
      sash   <- 0 until 3
      column <- 0 until 2
      row    <- 0 until 3
    } g.fillRect(
      sash.toDouble * sashWidth + 5.0 + column.toDouble * (paneWidth + 4.0),
      5.0 + row.toDouble * (paneHeight + 3.0),
      paneWidth,
      paneHeight,
    )
    g.asInstanceOf[js.Dynamic].filter = "none" // scalafix:ok DisableSyntax.asInstanceOf
  }
}
