package kevinlee.xmas.three

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*
import kevinlee.xmas.room.{ChristmasLook, ChristmasPick, ChristmasQuality, LampLevels, MinorLamps, RoomLamp, RoomLamps}
import kevinlee.xmas.three.ChristmasPaint.Paper
import kevinlee.xmas.three.Gl.Obj
import kevinlee.xmas.three.CanvasPaint.Ctx
import org.scalajs.dom

import scala.scalajs.js

/** The kinds of wood of the room. */
private[three] enum ChristmasWood derives Eq, Show {
  case Beam
  case Walnut
  case Oak
  case Frame
  case Dark
}

/** The tartans of the room. */
private[three] enum Plaid {
  case Red
  case Green
  case Cream
  case Navy
}

/** The shared things of the parts of the room, and helpers with the names of the
  * design (`box`, `rbox`, `cyl`, `sph`, `plane`, `group`, `std`, `shiny`, `tiled`, `glow`), so that
  * each part reads like the design file that it comes from.
  *
  * The design gives each part one object `c`. This class is that object:
  *
  *  - A part adds its meshes to `scene`, or to a group that it adds to `scene`.
  *  - `onFrame` registers what a part does in each frame, and `onLook` registers what it does with
  *    the look of the room, once at the start. The scene runs them.
  *  - `pick` registers a mesh that the visitor can point at and click.
  *  - `pointed`, `cameraYaw`, `still` and `music` are what the scene tells
  *    the parts in each frame.
  *
  * `environment` is the picture of the reflections. `anisotropy` is the largest value that the
  * graphics card allows for sharp pictures at a flat angle.
  */
final private[three] class ChristmasKit(
  val scene: Obj,
  val camera: Obj,
  val environment: Obj,
  anisotropy: Int,
  val quality: ChristmasQuality,
) {

  // Mutable interop state, confined to this three.js boundary.
  // scalafix:off DisableSyntax.var

  /** The thing under the pointer, or the thing whose button has the keyboard focus. */
  var pointed: Option[ChristmasPick] = none[ChristmasPick]

  /** The bearing of the camera round the tree in this frame. */
  var cameraYaw: Double = 0.0

  /** True while the music plays: the tonearm is on the record, and the record turns. */
  var music: Boolean = false

  /** True when the visitor wants reduced motion: things that turn all the time do not turn. */
  var still: Boolean = false

  /** The height of the canvas in device pixels, for the size of the points of light. */
  var pixelHeight: Double = 720.0

  /** The level of the light of each lamp that the visitor turns on and off, from 0 to 1. */
  var lampLevels: LampLevels = LampLevels.of(RoomLamps.Default)

  private var frames: List[(Double, Double, ChristmasLook) => Unit] = Nil
  private var looks: List[ChristmasLook => Unit]                    = Nil
  private var picks: List[(Obj, ChristmasPick)]                     = Nil
  private var lampList: List[(Obj, Double, Option[RoomLamp])]       = Nil
  private var redraws: List[() => Unit]                             = Nil
  private var floorList: List[(Obj, Obj)]                           = Nil

  /** The group of the Christmas tree. The picture of the reflections does not show the branches. */
  var treeGroup: Option[Obj] = none[Obj]

  /** Things that the picture of the reflections must not show. */
  var reflectionsHide: List[Obj] = Nil

  // scalafix:on DisableSyntax.var

  // --- what the parts register ---------------------------------------------------------------------

  /** Registers what a part does in each frame. `run` gets the seconds of the scene clock, the
    * seconds since the last frame, and the look of now.
    */
  def onFrame(run: (Double, Double, ChristmasLook) => Unit): Unit = frames = run :: frames

  /** Registers what a part does when the look changes, and once at the start. */
  def onLook(run: ChristmasLook => Unit): Unit = looks = run :: looks

  def runFrame(seconds: Double, dt: Double, look: ChristmasLook): Unit =
    frames.reverse.foreach(run => run(seconds, dt, look))

  def runLook(look: ChristmasLook): Unit = looks.reverse.foreach(run => run(look))

  /** Registers a mesh that the visitor can point at and click. */
  def pick(mesh: Obj, target: ChristmasPick): Unit = picks = (mesh, target) :: picks

  /** Registers a floor of boards and its material. The render pipeline makes it glossy. */
  def floor(mesh: Obj, material: Obj): Unit = floorList = (mesh, material) :: floorList

  /** The floors of boards, each with its material. */
  def floors: List[(Obj, Obj)] = floorList

  /** The meshes that the visitor can point at. */
  def pickTargets: js.Array[Obj] = js.Array(picks.map { case (mesh, _) => mesh }*)

  /** What a mesh of `pickTargets` is. */
  def pickOf(mesh: Obj): Option[ChristmasPick] = picks.collectFirst { case (found, target) if found eq mesh => target }

  private def lampAt(
    x: Double,
    y: Double,
    z: Double,
    intensity: Double,
    distance: Double,
    switch: Option[RoomLamp]
  ): Obj = {
    val light = Gl.pointLight("#ffc98a", intensity, distance, 1.8)
    val _     = light.position.set(x, y, z)
    val _     = scene.add(light)
    lampList = (light, intensity, switch) :: lampList
    light
  }

  /** A warm lamp at a place. The look of the room has one factor for all lamps. */
  def addLamp(x: Double, y: Double, z: Double, intensity: Double, distance: Double): Obj =
    lampAt(x, y, z, intensity, distance, none[RoomLamp])

  /** The light of a lamp that the visitor turns on and off. */
  def addRoomLamp(lamp: RoomLamp, x: Double, y: Double, z: Double, intensity: Double, distance: Double): Unit = {
    val _ = lampAt(x, y, z, intensity, distance, lamp.some)
  }

  /** A small lamp far from the tree. It is a real light only when the quality allows it. */
  def addMinorLamp(x: Double, y: Double, z: Double, intensity: Double, distance: Double): Unit =
    quality.minorLamps match {
      case MinorLamps.On =>
        val _ = addLamp(x, y, z, intensity, distance)
      case MinorLamps.Off => ()
    }

  /** The lamps with their intensity at night, and the switch of a lamp that the visitor turns on and off. */
  def lamps: List[(Obj, Double, Option[RoomLamp])] = lampList

  // --- canvas pictures -----------------------------------------------------------------------------

  def random(seed: Int): RoomRandom = new RoomRandom(seed)

  /** A new canvas, and its drawing context. */
  def canvas(width: Int, height: Int): (dom.html.Canvas, Ctx) = {
    val element =
      dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas] // scalafix:ok DisableSyntax.asInstanceOf
    element.width = width
    element.height = height
    (element, element.getContext("2d").asInstanceOf[Ctx]) // scalafix:ok DisableSyntax.asInstanceOf
  }

  private def textureOf(element: dom.html.Canvas, wrap: Wrap, colour: Boolean): Obj = {
    val texture = Gl.canvasTexture(element)
    texture.colorSpace = if (colour) Gl.SrgbColorSpace else Gl.NoColorSpace
    val mode    = wrap match {
      case Wrap.Repeat => Gl.RepeatWrapping
      case Wrap.Clamp => Gl.ClampToEdgeWrapping
    }
    texture.wrapS = mode
    texture.wrapT = mode
    texture.anisotropy = math.min(8, anisotropy)
    texture
  }

  /** A colour picture. `draw` gets the context, the width and the height. */
  def ctex(width: Int, height: Int, wrap: Wrap)(draw: (Ctx, Double, Double) => Unit): Obj = {
    val (element, g) = canvas(width, height)
    draw(g, width.toDouble, height.toDouble)
    textureOf(element, wrap, colour = true)
  }

  /** A picture of heights and not of colours, for the bumps of a surface. */
  def dataTex(width: Int, height: Int, wrap: Wrap)(draw: (Ctx, Double, Double) => Unit): Obj = {
    val (element, g) = canvas(width, height)
    draw(g, width.toDouble, height.toDouble)
    textureOf(element, wrap, colour = false)
  }

  /** A picture of numbers and not of colours, from a canvas that is ready. It repeats. */
  def dataTexture(element: dom.html.Canvas): Obj = textureOf(element, Wrap.Repeat, colour = false)

  /** A picture with a hand-written text, and the function that draws it again. It does not repeat.
    * The scene draws all such pictures again when the hand-writing font arrives. A part draws its
    * picture again when its text changes, for example for another language or when a logo arrives.
    */
  def liveTexture(width: Int, height: Int)(draw: (Ctx, Double, Double) => Unit): (Obj, () => Unit) = {
    val (element, g) = canvas(width, height)
    draw(g, width.toDouble, height.toDouble)
    val result       = textureOf(element, Wrap.Clamp, colour = true)
    val redraw       = () => {
      g.clearRect(0.0, 0.0, width.toDouble, height.toDouble)
      draw(g, width.toDouble, height.toDouble)
      result.needsUpdate = true
    }
    redraws = redraw :: redraws
    (result, redraw)
  }

  /** Draws the pictures with hand-written texts again. */
  def redrawTexts(): Unit = redraws.foreach(redraw => redraw())

  /** A copy of a picture that repeats `repeatX` by `repeatY` times, moved by the offsets, and
    * turned by `rotation` radians about its middle.
    */
  def tiled(texture: Obj, repeatX: Double, repeatY: Double, offsetX: Double, offsetY: Double, rotation: Double): Obj = {
    val copy = texture.applyDynamic("clone")()
    val _    = copy.repeat.set(repeatX, repeatY)
    val _    = copy.offset.set(offsetX, offsetY)
    if (rotation =!= 0.0) {
      copy.rotation = rotation
      val _ = copy.center.set(0.5, 0.5)
    } else ()
    copy.needsUpdate = true
    copy
  }

  def tiled(texture: Obj, repeatX: Double, repeatY: Double): Obj = tiled(texture, repeatX, repeatY, 0.0, 0.0, 0.0)

  // --- materials -----------------------------------------------------------------------------------

  /** A material that the lights change, with more parameters such as `map` in `extra`. */
  def stdWith(colour: Int, roughness: Double, metalness: Double, extra: js.Dynamic): Obj = {
    val params = js.Dynamic.literal(color = colour, roughness = roughness, metalness = metalness)
    val _      = js.Dynamic.global.Object.assign(params, extra)
    Gl.standard(params)
  }

  def std(colour: Int, roughness: Double, metalness: Double): Obj =
    stdWith(colour, roughness, metalness, js.Dynamic.literal())

  /** A material that is not metal. */
  def std(colour: Int, roughness: Double): Obj = std(colour, roughness, 0.0)

  /** Metal that shows the reflections of the room, with more parameters in `extra`. */
  def shinyWith(colour: Int, roughness: Double, extra: js.Dynamic): Obj = {
    val params = js.Dynamic.literal(envMap = environment, envMapIntensity = 1.0)
    val _      = js.Dynamic.global.Object.assign(params, extra)
    stdWith(colour, roughness, 1.0, params)
  }

  def shiny(colour: Int, roughness: Double): Obj = shinyWith(colour, roughness, js.Dynamic.literal())

  /** Several materials for one mesh, for example one for each side of a box. */
  def materials(all: Obj*): Obj = Gl.dynamic(js.Array(all*))

  // --- meshes --------------------------------------------------------------------------------------

  /** Adds a mesh to a parent, with its part in the shadows. It gives the mesh back. */
  def add(mesh: Obj, parent: Obj, shadow: Shadow): Obj = {
    val (cast, receive) = shadow match {
      case Shadow.Both => (true, true)
      case Shadow.Cast => (true, false)
      case Shadow.Receive => (false, true)
      case Shadow.Neither => (false, false)
    }
    mesh.castShadow = cast
    mesh.receiveShadow = receive
    val _               = parent.add(mesh)
    mesh
  }

  def add(mesh: Obj, parent: Obj): Obj = add(mesh, parent, Shadow.Both)

  /** A box of `w` by `h` by `d` with its middle at (`x`, `y`, `z`) in `parent`. */
  def box(
    w: Double,
    h: Double,
    d: Double,
    material: Obj,
    x: Double,
    y: Double,
    z: Double,
    parent: Obj,
    shadow: Shadow,
  ): Obj = {
    val mesh = Gl.mesh(Gl.boxGeometry(w, h, d), material)
    val _    = mesh.position.set(x, y, z)
    add(mesh, parent, shadow)
  }

  def box(w: Double, h: Double, d: Double, material: Obj, x: Double, y: Double, z: Double, parent: Obj): Obj =
    box(w, h, d, material, x, y, z, parent, Shadow.Both)

  /** A box in the room, not in a group. */
  def box(w: Double, h: Double, d: Double, material: Obj, x: Double, y: Double, z: Double): Obj =
    box(w, h, d, material, x, y, z, scene, Shadow.Both)

  /** A box with round edges of `radius`. */
  def rbox(
    w: Double,
    h: Double,
    d: Double,
    radius: Double,
    material: Obj,
    x: Double,
    y: Double,
    z: Double,
    parent: Obj,
  ): Obj = {
    val mesh = Gl.mesh(Gl.roundedBoxGeometry(w, h, d, radius), material)
    val _    = mesh.position.set(x, y, z)
    add(mesh, parent, Shadow.Both)
  }

  def rbox(w: Double, h: Double, d: Double, radius: Double, material: Obj, x: Double, y: Double, z: Double): Obj =
    rbox(w, h, d, radius, material, x, y, z, scene)

  /** A cylinder with `segments` sides. Its axis is vertical. */
  def cyl(
    radiusTop: Double,
    radiusBottom: Double,
    height: Double,
    material: Obj,
    x: Double,
    y: Double,
    z: Double,
    parent: Obj,
    segments: Int,
  ): Obj = {
    val mesh = Gl.mesh(Gl.cylinderGeometry(radiusTop, radiusBottom, height, segments), material)
    val _    = mesh.position.set(x, y, z)
    add(mesh, parent, Shadow.Both)
  }

  def cyl(
    radiusTop: Double,
    radiusBottom: Double,
    height: Double,
    material: Obj,
    x: Double,
    y: Double,
    z: Double,
    parent: Obj,
  ): Obj = cyl(radiusTop, radiusBottom, height, material, x, y, z, parent, 24)

  /** A ball of `radius` with its middle at (`x`, `y`, `z`) in `parent`. */
  def sph(radius: Double, material: Obj, x: Double, y: Double, z: Double, parent: Obj): Obj = {
    val mesh = Gl.mesh(Gl.sphereGeometry(radius, 20, 14), material)
    val _    = mesh.position.set(x, y, z)
    add(mesh, parent, Shadow.Both)
  }

  def sph(radius: Double, material: Obj, x: Double, y: Double, z: Double): Obj = sph(radius, material, x, y, z, scene)

  /** A flat rectangle that faces +z, turned by `turnY` radians about the vertical axis. It gives no shadow. */
  def plane(w: Double, h: Double, material: Obj, x: Double, y: Double, z: Double, turnY: Double, parent: Obj): Obj = {
    val mesh = Gl.mesh(Gl.planeGeometry(w, h), material)
    val _    = mesh.position.set(x, y, z)
    mesh.rotation.y = turnY
    add(mesh, parent, Shadow.Receive)
  }

  /** An empty group at a place in `parent`, turned by `turnY` radians about the vertical axis. */
  def group(x: Double, y: Double, z: Double, turnY: Double, parent: Obj): Obj = {
    val result = Gl.group()
    val _      = result.position.set(x, y, z)
    result.rotation.y = turnY
    val _      = parent.add(result)
    result
  }

  def group(x: Double, y: Double, z: Double, turnY: Double): Obj = group(x, y, z, turnY, scene)

  def group(x: Double, y: Double, z: Double): Obj = group(x, y, z, 0.0, scene)

  // --- the glow ------------------------------------------------------------------------------------

  /** The picture of a soft round light. */
  val glowTexture: Obj = ctex(128, 128, Wrap.Clamp)(ChristmasPaint.glow)

  /** A soft round light that always faces the camera. It adds its colour to what is behind it. */
  def glow(colour: Int, size: Double, x: Double, y: Double, z: Double, parent: Obj, opacity: Double): Obj = {
    val material = Gl.spriteMaterial(
      js.Dynamic
        .literal(
          map = glowTexture,
          color = colour,
          blending = Gl.AdditiveBlending,
          depthWrite = false,
          transparent = true,
          opacity = opacity,
        )
    )
    val sprite   = Gl.sprite(material)
    val _        = sprite.scale.set(size, size, 1.0)
    val _        = sprite.position.set(x, y, z)
    val _        = parent.add(sprite)
    sprite
  }

  // --- wood, plaster, stone, cloth and paper -------------------------------------------------------

  private val woodTextures: Map[ChristmasWood, Obj] = Map(
    ChristmasWood.Beam   -> ctex(512, 256, Wrap.Repeat)(ChristmasPaint.wood("#6a4428", "#33190a", "#96683e", 11)),
    ChristmasWood.Walnut -> ctex(512, 256, Wrap.Repeat)(ChristmasPaint.wood("#5a3420", "#2a1408", "#8a5a36", 23)),
    ChristmasWood.Oak    -> ctex(512, 256, Wrap.Repeat)(ChristmasPaint.wood("#8a5e36", "#4a2c14", "#b4844e", 37)),
    ChristmasWood.Frame  -> ctex(512, 256, Wrap.Repeat)(ChristmasPaint.wood("#efe6d6", "#cdbfa8", "#fffaf0", 41)),
    ChristmasWood.Dark   -> ctex(512, 256, Wrap.Repeat)(ChristmasPaint.wood("#3a2216", "#1a0c06", "#5e3a24", 53)),
  )

  private val woodCache: scala.collection.mutable.Map[(ChristmasWood, Boolean, Double), Obj] =
    scala.collection.mutable.Map.empty

  /** The picture of a kind of wood, for a material that a part makes itself. */
  def woodTexture(kind: ChristmasWood): Obj = woodTextures(kind)

  /** The material of a kind of wood. `vertical` turns the grain, and `repeat` repeats the picture
    * along the grain.
    */
  def wood(kind: ChristmasWood, vertical: Boolean, repeat: Double): Obj =
    woodCache.getOrElseUpdate(
      (kind, vertical, repeat),
      stdWith(
        0xffffff,
        if (kind === ChristmasWood.Frame) 0.5 else 0.62,
        0.0,
        js.Dynamic
          .literal(map = tiled(woodTextures(kind), repeat, 1.0, 0.0, 0.0, if (vertical) math.Pi / 2.0 else 0.0)),
      ),
    )

  def wood(kind: ChristmasWood, vertical: Boolean): Obj = wood(kind, vertical, 1.0)

  /** The floor boards and the plaster of the walls. */
  val plankTexture: Obj   = ctex(1024, 1024, Wrap.Repeat)(ChristmasPaint.planks)
  val plasterTexture: Obj = ctex(512, 512, Wrap.Repeat)(ChristmasPaint.plaster)

  private val stoneSeed: Int                     = 301
  private val stones: List[ChristmasPaint.Stone] = ChristmasPaint.stones(stoneSeed)
  private val stoneMap: Obj  = ctex(512, 512, Wrap.Repeat)(ChristmasPaint.stoneWall(stones, stoneSeed, bump = false))
  private val stoneBump: Obj = dataTex(512, 512, Wrap.Repeat)(ChristmasPaint.stoneWall(stones, stoneSeed, bump = true))

  /** Field stones that repeat `repeatX` by `repeatY` times. */
  def stone(repeatX: Double, repeatY: Double): Obj =
    stdWith(
      0xffffff,
      0.92,
      0.0,
      js.Dynamic
        .literal(
          map = tiled(stoneMap, repeatX, repeatY),
          bumpMap = tiled(stoneBump, repeatX, repeatY),
          bumpScale = 2.2,
        ),
    )

  /** The dark bricks of the firebox. */
  val darkBrickTexture: Obj = ctex(512, 512, Wrap.Repeat)(ChristmasPaint.bricks((70.0, 44.0, 36.0), 19))

  private val plaidTextures: Map[Plaid, Obj] = Map(
    Plaid.Red   -> ctex(256, 256, Wrap.Repeat)(ChristmasPaint.plaid("#8e1620", "#3a0a10", "#1d3a2a", "#f0d9a0", 1)),
    Plaid.Green -> ctex(256, 256, Wrap.Repeat)(ChristmasPaint.plaid("#24503a", "#10281c", "#8e1620", "#f0d9a0", 2)),
    Plaid.Cream -> ctex(256, 256, Wrap.Repeat)(ChristmasPaint.plaid("#e6dcc6", "#a8443c", "#6a7a5a", "#5a3420", 3)),
    Plaid.Navy  -> ctex(256, 256, Wrap.Repeat)(ChristmasPaint.plaid("#1e2c4c", "#0e1628", "#8e1620", "#e6dcc6", 4)),
  )

  /** The picture of a tartan. */
  def plaid(kind: Plaid): Obj = plaidTextures(kind)

  /** The picture of knitted wool. */
  val knitTexture: Obj = ctex(256, 256, Wrap.Repeat)(ChristmasPaint.knit)

  /** Cloth with a picture that repeats `repeatX` by `repeatY` times, in a colour. */
  def fabric(texture: Obj, repeatX: Double, repeatY: Double, colour: Int): Obj =
    Gl.standard(js.Dynamic.literal(map = tiled(texture, repeatX, repeatY), color = colour, roughness = 1.0))

  def fabric(texture: Obj, repeatX: Double, repeatY: Double): Obj = fabric(texture, repeatX, repeatY, 0xffffff)

  private val paperCache: scala.collection.mutable.Map[String, Obj] = scala.collection.mutable.Map.empty

  /** A wrapping paper: a pattern in the colour `fg` on the colour `bg`, as `#rrggbb`. */
  def paper(kind: Paper, bg: String, fg: String): Obj = {
    val key = kind.code + bg + fg
    paperCache.getOrElseUpdate(
      key,
      stdWith(
        0xffffff,
        0.55,
        0.0,
        js.Dynamic.literal(map = ctex(256, 256, Wrap.Repeat)(ChristmasPaint.paper(kind, bg, fg, key.length * 7))),
      ),
    )
  }

  // --- shapes and materials that more than one part uses -------------------------------------------

  val brass: Obj = shiny(0xc9a04a, 0.3)
  val black: Obj = std(0x15120f, 0.6, 0.4)
  val white: Obj = std(0xf4ecdc, 0.5)

  /** A star with 5 points. Its points are 1 unit from its middle. */
  val starShape: Obj = {
    val outline = Gl.shape()
    (0 until 10).foreach { k =>
      val angle  = k.toDouble * math.Pi / 5.0 + math.Pi / 2.0
      val radius = if (k % 2 === 1) 0.42 else 1.0
      val _      =
        if (k === 0) outline.moveTo(math.cos(angle) * radius, math.sin(angle) * radius)
        else outline.lineTo(math.cos(angle) * radius, math.sin(angle) * radius)
    }
    outline
  }

  /** The painted winter street outside, and its lights at night. The shell sets their pictures.
    * The hall shows the same street behind its front door and its kitchen window.
    */
  val outsideBack: Obj   = Gl.basic(js.Dynamic.literal(side = Gl.BackSide))
  val outsideLights: Obj = Gl.basic(
    js.Dynamic.literal(side = Gl.BackSide, blending = Gl.AdditiveBlending, transparent = true, depthWrite = false)
  )

  /** The fir sprigs, the garlands, the wreaths, the bows and the points of light. */
  val greenery: ChristmasGreenery = new ChristmasGreenery(this)
}
