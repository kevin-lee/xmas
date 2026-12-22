package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.message.GiftBox
import kevinlee.xmas.model.{Motion, Vec3}

/** The camera of the Christmas Living Room: it goes round the tree and always looks at the trunk.
  * `yaw` is the bearing of the camera round the tree in radians, with no limit. `pitch` is the
  * angle above the horizontal in radians. `distance` is the distance to the trunk. `targetHeight`
  * is the height of the point on the trunk that the camera looks at.
  */
final case class TreeOrbit(yaw: Double, pitch: Double, distance: Double, targetHeight: Double) derives Eq, Show

/** Where the camera is, and the point that it looks at. */
final case class TreeView(position: Vec3, target: Vec3) derives Eq, Show

/** The camera of the Christmas Living Room, as pure functions, with the values of the approved design. */
object ChristmasCamera {

  /** The height of the point on the trunk that the camera looks at in the room view. */
  val TargetHeight: Double = 0.82

  /** The first view, and the view after a double-click: the window and fireplace side, with the whole
    * gift box in the picture.
    */
  val Home: TreeOrbit = TreeOrbit(TreeShape.FirstBearing, 0.11, 3.7, TargetHeight)

  val MinDistance: Double = 2.3
  val MaxDistance: Double = 3.7
  val MinPitch: Double    = -0.18
  val MaxPitch: Double    = 0.5

  /** How much a drag of 1 pixel turns the camera, in radians. */
  val YawPerPixel: Double   = 0.0045
  val PitchPerPixel: Double = 0.003

  /** How much the wheel changes the distance: the exponent for 1 unit of the wheel. */
  val ZoomPerWheel: Double = 0.0012

  /** How much one press of an arrow key turns the camera, in radians. */
  val KeyTurn: Double = 0.28

  /** How fast the camera follows its goal, as the part of the way in 1 second in the exponent. */
  val Follow: Double = 5.0

  /** After this time with no input the camera starts to turn slowly, and it gets its full speed
    * [[DriftRiseSec]] later. The design turns 0.00055 radians in each frame of 1/60 second.
    */
  val DriftStartsSec: Double = 3.0
  val DriftRiseSec: Double   = 4.0
  val DriftPerSec: Double    = 0.00055 * 60.0

  /** The camera keeps these distances to the walls, the floor and the ceiling. */
  val WestMargin: Double  = 0.55
  val EastMargin: Double  = 0.75
  val NorthMargin: Double = 0.75
  val SouthMargin: Double = 0.5
  val FloorMargin: Double = 0.35

  /** The vertical field of view in degrees on a page of 3 by 2 or wider. A narrower page keeps the
    * same horizontal field of view, up to [[MaxFov]].
    */
  val BaseFov: Double      = 60.0
  val DesignAspect: Double = 1.5
  val MaxFov: Double       = 84.0

  private def clamp(value: Double, low: Double, high: Double): Double = math.max(low, math.min(high, value))

  /** An orbit inside the limits of the pitch and the distance. The yaw has no limit. */
  def limited(orbit: TreeOrbit): TreeOrbit =
    orbit.copy(
      pitch = clamp(orbit.pitch, MinPitch, MaxPitch),
      distance = clamp(orbit.distance, MinDistance, MaxDistance),
    )

  /** The orbit after a drag of (`dx`, `dy`) pixels. */
  def dragged(orbit: TreeOrbit, dx: Double, dy: Double): TreeOrbit =
    limited(orbit.copy(yaw = orbit.yaw - dx * YawPerPixel, pitch = orbit.pitch + dy * PitchPerPixel))

  /** The orbit after a turn of the wheel by `delta`. A positive `delta` moves the camera away. */
  def wheeled(orbit: TreeOrbit, delta: Double): TreeOrbit =
    limited(orbit.copy(distance = orbit.distance * math.exp(delta * ZoomPerWheel)))

  /** The orbit after a pinch: the 2 fingers were `before` pixels apart, and now they are `after`. */
  def pinched(orbit: TreeOrbit, before: Double, after: Double): TreeOrbit =
    if (before <= 0.0 || after <= 0.0) orbit else limited(orbit.copy(distance = orbit.distance * before / after))

  /** The orbit after `steps` presses of an arrow key: the right key is +1 and the left key is -1. */
  def turned(orbit: TreeOrbit, steps: Int): TreeOrbit = orbit.copy(yaw = orbit.yaw + steps.toDouble * KeyTurn)

  /** The yaw that shows the bearing `to` with the shortest turn from the yaw `from`. */
  def nearestYaw(from: Double, to: Double): Double = from + TreeShape.wrapped(to - from)

  /** The goal after a double-click: the first view, with the shortest turn. */
  def home(goal: TreeOrbit): TreeOrbit = Home.copy(yaw = nearestYaw(goal.yaw, Home.yaw))

  /** The orbit that the camera shows, `seconds` later on its way from `current` to `goal`. */
  def followed(current: TreeOrbit, goal: TreeOrbit, seconds: Double): TreeOrbit = {
    val k = 1.0 - math.exp(-math.max(0.0, seconds) * Follow)
    TreeOrbit(
      current.yaw + (goal.yaw - current.yaw) * k,
      current.pitch + (goal.pitch - current.pitch) * k,
      current.distance + (goal.distance - current.distance) * k,
      current.targetHeight + (goal.targetHeight - current.targetHeight) * k,
    )
  }

  /** How much the camera turns by itself, from 0 to 1, when the visitor last touched the view
    * `idleSec` seconds ago. While the gift box is open and with reduced motion, the camera does not turn.
    */
  def drift(idleSec: Double, box: GiftBox, motion: Motion): Double =
    if (motion.isReduced || box.isOpen) 0.0 else clamp((idleSec - DriftStartsSec) / DriftRiseSec, 0.0, 1.0)

  /** The goal after `seconds` of the slow turn, with `drift` from 0 to 1. */
  def drifted(goal: TreeOrbit, drift: Double, seconds: Double): TreeOrbit =
    goal.copy(yaw = goal.yaw + DriftPerSec * drift * math.max(0.0, seconds))

  /** The place of the camera and the point that it looks at. The camera stays inside the living room. */
  def view(orbit: TreeOrbit): TreeView = {
    val flat = math.cos(orbit.pitch)
    TreeView(
      Vec3(
        clamp(
          orbit.distance * math.sin(orbit.yaw) * flat,
          -ChristmasRoom.HalfWidth + WestMargin,
          ChristmasRoom.HalfWidth - EastMargin,
        ),
        clamp(
          orbit.targetHeight + orbit.distance * math.sin(orbit.pitch),
          FloorMargin,
          ChristmasRoom.Height - FloorMargin,
        ),
        clamp(
          orbit.distance * math.cos(orbit.yaw) * flat,
          -ChristmasRoom.HalfDepth + NorthMargin,
          ChristmasRoom.HalfDepth - SouthMargin,
        ),
      ),
      Vec3(0.0, orbit.targetHeight, 0.0),
    )
  }

  /** The vertical field of view in degrees for a page of `aspect` (width / height). */
  def fieldOfView(aspect: Double): Double =
    if (aspect >= DesignAspect || aspect <= 0.0) BaseFov
    else {
      val base = math.tan(math.toRadians(BaseFov / 2.0))
      math.min(MaxFov, 2.0 * math.toDegrees(math.atan(base * DesignAspect / aspect)))
    }
}
