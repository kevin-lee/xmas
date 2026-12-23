package kevinlee.xmas.three

import cats.effect.{Deferred, IO}
import cats.effect.std.{Dispatcher, Queue}
import cats.syntax.all.*
import fs2.Stream
import kevinlee.xmas.i18n.Language
import kevinlee.xmas.message.{GiftBox, GiftTag, MessageFont, MessageLine}
import kevinlee.xmas.model.{GiftCard, PersonName, Vec3}
import kevinlee.xmas.room.*
import kevinlee.xmas.three.Gl.Obj
import kevinlee.xmas.util.FontService
import org.scalajs.dom

import scala.concurrent.duration.*
import scala.scalajs.js
import typings.three.mod as THREE
import typings.three.srcRenderersWebGLRendererMod.WebGLRendererParameters

/** The living room at Christmas in 3D, with a tree in the middle and a big gift box in front of it.
  * The camera goes round the tree. A click on the box opens it, and the letters of the message come
  * out. Another click puts them back.
  *
  * This class is the imperative three.js boundary of the room. The camera, the light values, the
  * places of the gifts and the way of the letters are pure functions in `kevinlee.xmas.room` and
  * `kevinlee.xmas.message`. The parts of the room are `ChristmasShell`, `ChristmasFurniture`,
  * `ChristmasHall`, `ChristmasTree` and `ChristmasGift`.
  */
final class ChristmasScene private (
  container: dom.Element,
  quality: ChristmasQuality,
  queue: Queue[IO, ChristmasEvent],
  drawn: Deferred[IO, Unit],
  dispatcher: Dispatcher[IO],
  releaseDispatcher: IO[Unit],
) {

  // scalafix:off DisableSyntax.asInstanceOf

  val events: Stream[IO, ChristmasEvent] = Stream.fromQueueUnterminated(queue)

  /** A press of a pointer: where it started, and if it moved far enough to be a drag. */
  final private case class Press(x: Double, y: Double, moved: Boolean)

  // --- the renderer and the parts of the room ----------------------------------------------------

  private val renderer: THREE.WebGLRenderer = {
    val params = js
      .Dynamic
      .literal(antialias = true, powerPreference = "high-performance")
      .asInstanceOf[WebGLRendererParameters]
    new THREE.WebGLRenderer(params)
  }

  private val scene: THREE.Scene              = new THREE.Scene()
  private val camera: THREE.PerspectiveCamera =
    new THREE.PerspectiveCamera(ChristmasCamera.BaseFov, 16.0 / 9.0, 0.08, 80.0)

  private val root: Obj      = Gl.dynamic(scene)
  private val eye: Obj       = Gl.dynamic(camera)
  private val canvas: Obj    = Gl.dynamic(renderer.domElement)
  private val raycaster: Obj = Gl.raycaster()

  private val pmrem: Obj       = Gl.dynamic(new THREE.PMREMGenerator(renderer))
  private val environment: Obj = pmrem.fromScene(Gl.roomEnvironment(), 0.04).texture

  private val kit: ChristmasKit =
    new ChristmasKit(
      root,
      eye,
      environment,
      Gl.dynamic(renderer).capabilities.getMaxAnisotropy().asInstanceOf[Double].toInt,
      quality,
    )

  // --- the lights --------------------------------------------------------------------------------

  private val hemisphere: Obj = Gl.hemisphereLight("#ffe9c8", "#5a3a24", 0.3)

  /** The moon. Its light comes in through the north window. */
  private val moon: Obj = {
    val light  = Gl.directionalLight("#fff0d0", 4.0)
    light.castShadow = true
    val _      = light.shadow.mapSize.set(quality.moonShadow, quality.moonShadow)
    val window = light.shadow.camera
    window.left = -13.5
    window.right = 13.5
    window.top = 13.5
    window.bottom = -13.5
    window.near = 1.0
    window.far = 66.0
    light.shadow.bias = -0.0004
    light.shadow.normalBias = 0.03
    light.shadow.radius = 2.5
    Gl.place(light.target, ChristmasScene.MoonTarget)
    light
  }

  private def lightAt(hex: String, intensity: Double, distance: Double, decay: Double, at: Vec3): Obj = {
    val light = Gl.pointLight(hex, intensity, distance, decay)
    Gl.place(light, at)
    light
  }

  /** The soft light from the window panes into the room. */
  private val skyFill: Obj =
    lightAt("#fff4e0", 3.0, 9.0, 1.6, Vec3(0.0, 1.9, -ChristmasRoom.HalfDepth + 0.7))

  /** The lights of the tree: 3 warm lights around it, and one at its top. */
  private val treeLights: List[Obj] = List(0, 1, 2).map { index =>
    val angle = index.toDouble * 2.094 + 0.5
    lightAt("#ffb866", ChristmasScene.TreeLight, 5.5, 1.8, Vec3(math.sin(angle) * 1.5, 1.2, math.cos(angle) * 1.5))
  }
  private val treeTop: Obj          = lightAt("#ffd08a", ChristmasScene.TreeTopLight, 4.5, 1.8, Vec3(0.0, 2.75, 0.0))

  /** The fire: it flickers, and it casts shadows. */
  private val fire: Obj = {
    val light = lightAt("#ff8a3a", ChristmasScene.FireLight, 8.0, 1.8, LogPlace.FireLight)
    if (quality.fireShadow > 0) {
      light.castShadow = true
      val _ = light.shadow.mapSize.set(quality.fireShadow, quality.fireShadow)
      light.shadow.bias = -0.002
      light.shadow.radius = 4.0
    } else ()
    light
  }

  /** The gift box with the letters. */
  private lazy val gift: ChristmasGift = new ChristmasGift(kit)

  // --- the render passes: see [[ChristmasPipeline]] ----------------------------------------------

  private val pipeline: ChristmasPipeline = new ChristmasPipeline(renderer, kit, pmrem, quality)

  // Mutable interop state, confined to this three.js boundary.
  // scalafix:off DisableSyntax.var
  private var orbit: TreeOrbit                        = ChristmasCamera.Home
  private var goal: TreeOrbit                         = ChristmasCamera.Home
  private var seconds: Double                         = 0.0
  private var framesDrawn: Int                        = 0
  private var lastFrameMs: Double                     = 0.0
  private var lastTouchSec: Double                    = -10.0
  private var hovered: Option[ChristmasPick]          = none[ChristmasPick]
  // The gift box as the application wants it, the last end that the application knows, and the time
  // of the last click on the box.
  private var box: GiftBox                            = GiftBox.Closed
  private var toldSettled: Option[GiftBox]            = GiftBox.Closed.some
  private var lastGiftPress: Double                   = -10.0
  // The switches of the 2 lamps, and the levels of their light. The levels move to the switches.
  private var lamps: RoomLamps                        = RoomLamps.Default
  private var lampLevels: LampLevels                  = LampLevels.of(RoomLamps.Default)
  private var pickTargets: js.Array[Obj]              = js.Array()
  private var pointers: Map[Double, (Double, Double)] = Map.empty
  private var pinch: Double                           = 0.0
  private var press: Option[Press]                    = none[Press]
  private var rafHandle: Option[Int]                  = none[Int]
  private var disposed: Boolean                       = false
  private var writes: Int                             = 0
  // scalafix:on DisableSyntax.var

  // --- size --------------------------------------------------------------------------------------

  private def cssWidth: Double  = math.max(2.0, container.clientWidth.toDouble)
  private def cssHeight: Double = math.max(2.0, container.clientHeight.toDouble)

  private def applySize(): Unit = {
    val ratio = math.min(dom.window.devicePixelRatio, quality.pixelRatio)
    renderer.setPixelRatio(ratio)
    renderer.setSize(cssWidth, cssHeight)
    pipeline.setSize(cssWidth, cssHeight, ratio)
    camera.aspect = cssWidth / cssHeight
    camera.fov = ChristmasCamera.fieldOfView(camera.aspect)
    camera.updateProjectionMatrix()
    kit.pixelHeight = renderer.domElement.height.toDouble
  }

  private val onResize: js.Function1[dom.Event, Unit] = _ => if (container.isConnected) applySize() else ()

  // --- the look of the night ---------------------------------------------------------------------

  /** The room is always at night. A device with no heavy effects has no light in the tree. */
  private val look: ChristmasLook = ChristmasLook.night(quality.heavy)

  private def applyLook(): Unit = {
    val direction = look.moonDirection.normalized
    val _         = moon.color.set(look.moonColour)
    moon.intensity = look.moonIntensity
    Gl.place(moon, ChristmasScene.MoonTarget + (direction * ChristmasScene.MoonDistance))
    val _         = hemisphere.color.set(look.hemiSky)
    val _         = hemisphere.groundColor.set(look.hemiGround)
    hemisphere.intensity = look.hemiIntensity
    val _         = skyFill.color.set(look.fillColour)
    skyFill.intensity = look.fillIntensity
    treeLights.foreach(_.intensity = ChristmasScene.TreeLight * look.tree * look.treeOuter)
    treeTop.intensity = ChristmasScene.TreeTopLight * look.tree
    applyLamps()
    renderer.toneMappingExposure = look.exposure
    pipeline.applyLook(look)
    kit.runLook(look)
  }

  /** The light of each lamp: its own light, the factor of the look of the room, and the level of a lamp
    * that the visitor turns on and off.
    */
  private def applyLamps(): Unit = {
    kit.lampLevels = lampLevels
    kit.lamps.foreach {
      case (lamp, base, switch) => lamp.intensity = base * look.lamp * switch.fold(1.0)(lampLevels.of)
    }
  }

  /** Moves the levels of the lamps toward their switches. */
  private def stepLamps(dt: Double): Unit = {
    val target = LampLevels.of(lamps)
    if (lampLevels =!= target) {
      lampLevels = lampLevels.stepped(lamps, dt)
      applyLamps()
      // A lamp that reached its new state changes the shadows and the reflections of the room.
      if (lampLevels === target) pipeline.lampsChanged() else ()
    } else ()
  }

  // --- events ------------------------------------------------------------------------------------

  private def emit(event: ChristmasEvent): Unit =
    dispatcher.unsafeRunAndForget(queue.offer(event))

  private def setCursor(cursor: String): Unit = canvas.style.cursor = cursor

  private def touched(): Unit = lastTouchSec = seconds

  // --- the pointer -------------------------------------------------------------------------------

  /** The thing that the pointer hits at a point of the page. */
  private def pickAt(clientX: Double, clientY: Double): Option[ChristmasPick] = {
    val rect = renderer.domElement.getBoundingClientRect()
    if (rect.width <= 0.0 || rect.height <= 0.0) none[ChristmasPick]
    else {
      val x  = (clientX - rect.left) / rect.width * 2.0 - 1.0
      val y  = -((clientY - rect.top) / rect.height * 2.0 - 1.0)
      val _  = raycaster.setFromCamera(Gl.vector2(x, y), eye)
      val at = Vec3(camera.position.x, camera.position.y, camera.position.z)
      raycaster
        .intersectObjects(pickTargets, false)
        .asInstanceOf[js.Array[js.Dynamic]]
        .toList
        .flatMap { hit =>
          val point = Vec3(
            hit.point.x.asInstanceOf[Double],
            hit.point.y.asInstanceOf[Double],
            hit.point.z.asInstanceOf[Double],
          )
          kit.pickOf(hit.selectDynamic("object")).map(pick => (pick, point))
        }
        // The click areas are the only things on the line, so the line goes through the tree. A thing
        // behind the tree is not a thing that the visitor points at.
        .collectFirst { case (pick, point) if !TreeShape.hides(at, point) => pick }
    }
  }

  private def setHovered(next: Option[ChristmasPick]): Unit =
    if (next =!= hovered) {
      hovered = next
      setCursor(if (next.isDefined) "pointer" else "grab")
    } else ()

  private def clickAt(clientX: Double, clientY: Double): Unit =
    pickAt(clientX, clientY).foreach {
      case ChristmasPick.Gift =>
        // 2 fast clicks are one click. Else a double-click opens the box and closes it at once.
        if (seconds - lastGiftPress < ChristmasScene.PressPause) ()
        else {
          lastGiftPress = seconds
          emit(ChristmasEvent.GiftPressed)
        }
      case ChristmasPick.Turntable => emit(ChristmasEvent.TurntablePressed)
      case ChristmasPick.Lamp(lamp) => emit(ChristmasEvent.LampPressed(lamp))
    }

  private val onPointerDown: js.Function1[dom.PointerEvent, Unit] = e => {
    pointers = pointers.updated(e.pointerId, (e.clientX, e.clientY))
    val _ = scala.util.Try(renderer.domElement.setPointerCapture(e.pointerId))
    press = Press(e.clientX, e.clientY, moved = false).some
    touched()
  }

  private val onPointerMove: js.Function1[dom.PointerEvent, Unit] = e =>
    pointers.get(e.pointerId) match {
      case None => if (e.pointerType === "mouse") setHovered(pickAt(e.clientX, e.clientY)) else ()
      case Some((lastX, lastY)) =>
        val dx     = e.clientX - lastX
        val dy     = e.clientY - lastY
        val before = pointers
        pointers = pointers.updated(e.pointerId, (e.clientX, e.clientY))
        press = press.map { pressed =>
          val far = math.hypot(e.clientX - pressed.x, e.clientY - pressed.y) > ChristmasScene.TapSlop
          pressed.copy(moved = pressed.moved || far)
        }
        touched()
        if (pointers.size === 1) {
          goal = ChristmasCamera.dragged(goal, dx, dy)
        } else if (pointers.size === 2) {
          val apart = ChristmasScene.spread(pointers)
          val from  = if (pinch > 0.0) pinch else ChristmasScene.spread(before)
          goal = ChristmasCamera.pinched(goal, from, apart)
          pinch = apart
        } else ()
    }

  private val onPointerUp: js.Function1[dom.PointerEvent, Unit] = e => {
    val had = pointers.contains(e.pointerId)
    pointers = pointers - e.pointerId
    pinch = 0.0
    val tap = had && press.exists(!_.moved) && e.`type` === "pointerup"
    press = none[Press]
    if (tap) clickAt(e.clientX, e.clientY) else ()
  }

  private val onPointerLeave: js.Function1[dom.PointerEvent, Unit] = e =>
    if (e.pointerType === "mouse" && pointers.isEmpty) setHovered(none[ChristmasPick]) else ()

  private val onWheel: js.Function1[dom.WheelEvent, Unit] = e => {
    e.preventDefault()
    goal = ChristmasCamera.wheeled(goal, e.deltaY)
    touched()
  }

  /** A double-click goes back to the first view, but not on a thing that takes a click. */
  private val onDoubleClick: js.Function1[dom.MouseEvent, Unit] = e =>
    if (pickAt(e.clientX, e.clientY).isDefined) ()
    else {
      goal = ChristmasCamera.home(goal)
      touched()
    }

  // --- the camera --------------------------------------------------------------------------------

  /** Puts the camera in its place for this frame. */
  private def stepCamera(dt: Double): Unit = {
    goal = ChristmasCamera.drifted(goal, ChristmasCamera.drift(seconds - lastTouchSec, box), dt)
    orbit = ChristmasCamera.followed(orbit, goal, dt)
    val view = ChristmasCamera.view(orbit)
    // The camera moves a little, as in a hand.
    val sway = ChristmasSway.at(seconds)
    Gl.place(eye, view.position)
    camera.lookAt(view.target.x, view.target.y, view.target.z)
    val _    = camera.position.set(view.position.x + sway.x, view.position.y + sway.y, view.position.z)
    val _    = camera.rotateZ(sway.roll)
    val _    = camera.rotateX(sway.pitch)
    val _    = camera.rotateY(sway.yaw)
    camera.updateMatrixWorld()
  }

  /** Tells the application when all letters reached an end of their way. */
  private def tellSettled(): Unit = {
    val now = gift.settled
    if (now =!= toldSettled) {
      toldSettled = now
      now.foreach(end => emit(ChristmasEvent.LettersSettled(end)))
    } else ()
  }

  /** Tells `drawn` when the room is on the page. The first frame is slow, because the browser prepares the drawing of
    * each part then, so the room is there only after some frames.
    */
  private def tellDrawn(): Unit =
    if (framesDrawn < ChristmasScene.FirstFrames) {
      framesDrawn += 1
      if (framesDrawn === ChristmasScene.FirstFrames) dispatcher.unsafeRunAndForget(drawn.complete(()).void) else ()
    } else ()

  // --- the loop ----------------------------------------------------------------------------------

  private val frame: js.Function1[Double, Unit] = timeMs =>
    if (!disposed) {
      rafHandle = dom.window.requestAnimationFrame(frame).some
      if (container.isConnected) {
        val dt = if (lastFrameMs === 0.0) 0.0 else math.min(0.05, (timeMs - lastFrameMs) / 1000.0)
        lastFrameMs = timeMs
        seconds = seconds + dt

        stepCamera(dt)
        stepLamps(dt)
        kit.pointed = hovered
        kit.cameraYaw = orbit.yaw

        val flicker = 0.8 + 0.2 * math.sin(seconds * 11.3) * math.sin(seconds * 7.1) + 0.1 * math.sin(seconds * 23.7)
        // The fire light flickers in its strength only. Its place is fixed, because its shadow map is
        // drawn only when something changes.
        fire.intensity = ChristmasScene.FireLight * look.fire * flicker

        kit.runFrame(seconds, dt, look)
        pipeline.render(seconds, dt)
        tellSettled()
        tellDrawn()
      } else ()
    } else ()

  private def initialise(): Unit = {
    val gl = Gl.dynamic(renderer)
    gl.shadowMap.enabled = true
    gl.shadowMap.updateDynamic("type")(THREE.PCFSoftShadowMap.asInstanceOf[js.Any])
    // The last pass of the pipeline does the tone mapping. This value is for a draw with no pipeline.
    gl.toneMapping = Gl.NeutralToneMapping
    gl.outputColorSpace = Gl.SrgbColorSpace
    root.background = Gl.colour(ChristmasScene.Background)
    root.environment = environment

    renderer.domElement.setAttribute("class", "christmas-canvas")
    val _ = container.appendChild(renderer.domElement)

    Gl.add(root, hemisphere, moon, moon.target, skyFill, treeTop, fire, eye)
    treeLights.foreach(light => Gl.add(root, light))

    // The parts, in the order of the design.
    ChristmasShell.build(kit)
    ChristmasFurniture.build(kit)
    ChristmasHall.build(kit)
    ChristmasTree.build(kit)
    gift.reset()
    pickTargets = kit.pickTargets
    pipeline.ready(List(moon, fire))

    applyLook()
    applySize()
    setCursor("grab")
    canvas.style.touchAction = "none"

    dom.window.addEventListener("resize", onResize)
    renderer.domElement.addEventListener("pointerdown", onPointerDown)
    renderer.domElement.addEventListener("pointermove", onPointerMove)
    renderer.domElement.addEventListener("pointerup", onPointerUp)
    renderer.domElement.addEventListener("pointercancel", onPointerUp)
    renderer.domElement.addEventListener("pointerleave", onPointerLeave)
    renderer.domElement.addEventListener("wheel", onWheel, ChristmasScene.NotPassive)
    renderer.domElement.addEventListener("dblclick", onDoubleClick)

    rafHandle = dom.window.requestAnimationFrame(frame).some
  }

  // --- what the application tells the scene ------------------------------------------------------

  /** Puts the name of the receiver on the tag of the box, and the message of a card into it. The
    * browser loads the parts of the fonts that these texts need, and then the texts are drawn again.
    */
  def write(to: Option[PersonName], language: Language, card: Option[GiftCard]): IO[Unit] = {
    val tag  = GiftTag.of(to, language)
    val font = MessageFont.of(language, to.toList ++ card.toList.map(_.from))
    val draw = IO(if (disposed) () else gift.write(tag, font, ready = to.isDefined || card.isDefined, card))
    val text = (tag.text :: tag.above.toList ++ card.toList.flatMap(MessageLine.of).map(_.text)).mkString
    // A large font can take some seconds. When another gift came in that time, the old one must not come back.
    IO { writes = writes + 1; writes }.flatMap { mine =>
      draw *> ChristmasScene.awaitFonts(font, text) *> IO(writes === mine).ifM(draw, IO.unit)
    }
  }

  /** Opens or closes the gift box. An open box turns the camera to the front of the gift. */
  def turnGift(next: GiftBox): IO[Unit] = IO {
    box = next
    gift.turn(next)
    if (next.isOpen) goal = ChristmasCamera.home(goal) else ()
    touched()
  }

  /** Closes the gift box at once, for another page. */
  val resetGift: IO[Unit] = IO {
    box = GiftBox.Closed
    toldSettled = GiftBox.Closed.some
    gift.reset()
  }

  /** The visitor turns a lamp on or off. Its light fades to the new state. */
  def setLamps(next: RoomLamps): IO[Unit] = IO {
    lamps = next
  }

  /** The stored switches of the lamps. The lamps are in that state at once, with no fade. */
  def restoreLamps(stored: RoomLamps): IO[Unit] = IO {
    lamps = stored
    lampLevels = LampLevels.of(stored)
    applyLamps()
    pipeline.lampsChanged()
  }

  /** An arrow key: +1 turns the camera to the right, and -1 to the left. */
  def turn(steps: Int): IO[Unit] = IO {
    goal = ChristmasCamera.turned(goal, steps)
    touched()
  }

  /** True while the music plays: the record on the turntable turns. */
  def setMusic(playing: Boolean): IO[Unit] = IO {
    kit.music = playing
  }

  def dispose: IO[Unit] =
    IO {
      disposed = true
      rafHandle.foreach(dom.window.cancelAnimationFrame)
      rafHandle = none[Int]
      dom.window.removeEventListener("resize", onResize)
      renderer.domElement.removeEventListener("pointerdown", onPointerDown)
      renderer.domElement.removeEventListener("pointermove", onPointerMove)
      renderer.domElement.removeEventListener("pointerup", onPointerUp)
      renderer.domElement.removeEventListener("pointercancel", onPointerUp)
      renderer.domElement.removeEventListener("pointerleave", onPointerLeave)
      renderer.domElement.removeEventListener("wheel", onWheel)
      renderer.domElement.removeEventListener("dblclick", onDoubleClick)
      Gl.disposeTree(root)
      val _ = environment.applyDynamic("dispose")()
      val _ = pmrem.applyDynamic("dispose")()
      pipeline.dispose()
      renderer.dispose()
      Option(renderer.domElement.parentNode).foreach { parent =>
        val _ = parent.removeChild(renderer.domElement)
      }
    } *> releaseDispatcher

  // scalafix:on DisableSyntax.asInstanceOf
}

object ChristmasScene {

  private val Background: String = "#05070c"

  /** The moon shines at this point of the floor of the hall, from this distance. */
  private val MoonTarget: Vec3     = Vec3(0.0, 0.0, 5.6)
  private val MoonDistance: Double = 28.0

  /** The strength at night of each light round the tree, of the light at its top, and of the fire. */
  private val TreeLight: Double    = 1.5
  private val TreeTopLight: Double = 0.9
  private val FireLight: Double    = 5.0

  /** The room is ready after this many frames. */
  private val FirstFrames: Int = 3

  /** The browser draws no frame while its tab is in the background, so the wait for the first frames has a limit. */
  private val FirstFramesLimit: FiniteDuration = 20.seconds

  /** A click on the gift box counts only this many seconds after the last one. */
  private val PressPause: Double = 0.45

  /** A press that moves less than this number of pixels is a tap or a click. */
  private val TapSlop: Double = 6.0

  /** The wheel listener stops the scroll of the page, so it cannot be passive. */
  private val NotPassive: dom.EventListenerOptions = {
    val options = js.Dynamic.literal(passive = false)
    options.asInstanceOf[dom.EventListenerOptions] // scalafix:ok DisableSyntax.asInstanceOf
  }

  /** The distance between the first 2 pointers, for a pinch. */
  private def spread(pointers: Map[Double, (Double, Double)]): Double =
    pointers.values.toList match {
      case (x1, y1) :: (x2, y2) :: _ => math.hypot(x1 - x2, y1 - y2)
      case _ => 0.0
    }

  /** Waits a short time until the browser has the parts of the hand-written fonts for `text`. */
  private def awaitFonts(messageFont: MessageFont, text: String): IO[Unit] = {
    val limit = if (messageFont.han.isDefined) 20.seconds else 2.seconds
    val parts = messageFont
      .familiesFor(text)
      .traverse_ { family =>
        IO.fromPromise(
          IO(
            js.Dynamic
              .global
              .document
              .fonts
              .load("40px '" + family + "'", "Merry Christmas" + text)
              .asInstanceOf[js.Promise[js.Any]] // scalafix:ok DisableSyntax.asInstanceOf
          )
        ).void
      }
    (FontService.load(messageFont) *> parts).timeoutTo(limit, IO.unit).handleError(_ => ())
  }

  /** Makes the room. It ends when the room is on the page. */
  def create(
    container: dom.Element,
    quality: ChristmasQuality,
  ): IO[ChristmasScene] =
    for {
      _         <- awaitFonts(MessageFont.Default, "")
      allocated <- Dispatcher.sequential[IO].allocated
      queue     <- Queue.unbounded[IO, ChristmasEvent]
      drawn     <- Deferred[IO, Unit]
      scene     <- IO {
                     val (dispatcher, release) = allocated
                     val result                =
                       new ChristmasScene(
                         container,
                         quality,
                         queue,
                         drawn,
                         dispatcher,
                         release,
                       )
                     result.initialise()
                     result
                   }
      _         <- drawn.get.timeoutTo(FirstFramesLimit, IO.unit)
    } yield scene
}
