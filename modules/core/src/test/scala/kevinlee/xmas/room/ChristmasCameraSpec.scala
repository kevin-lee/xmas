package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.message.GiftBox
import kevinlee.xmas.model.Motion

object ChristmasCameraSpec extends Properties {

  override def tests: List[Test] = List(
    example("the first view is the window and fireplace side, with the values of the design", home),
    property("a drag turns the camera with no limit, and the pitch stays in its limits", dragKeepsLimits),
    property("the wheel and a pinch keep the distance in its limits", zoomKeepsLimits),
    property("a pinch with fingers that move apart moves the camera nearer", pinchNearer),
    property("an arrow key turns the camera by one step", arrowKey),
    property("the nearest yaw shows the wanted bearing with at most half a turn", nearestYaw),
    property("the camera stays inside the living room and looks at the trunk", staysInRoom),
    property("the camera goes all the way to its goal", followReachesGoal),
    property("no time moves the camera not at all", followNoTime),
    property("the camera turns by itself only while the gift is closed, with motion, after 3 seconds", driftRule),
    property("the slow turn changes only the yaw", driftOnlyYaw),
    property("a double-click goes to the first view with the shortest turn", homeShortest),
    property("the field of view is 60 degrees on a wide page and at most 84 degrees on a narrow page", fieldOfView),
  )

  private val genOrbit: Gen[TreeOrbit] =
    for {
      yaw      <- Gen.double(Range.linearFrac(-30.0, 30.0))
      pitch    <- Gen.double(Range.linearFrac(ChristmasCamera.MinPitch, ChristmasCamera.MaxPitch))
      distance <- Gen.double(Range.linearFrac(ChristmasCamera.MinDistance, ChristmasCamera.MaxDistance))
      height   <- Gen.double(Range.linearFrac(0.4, 1.5))
    } yield TreeOrbit(yaw, pitch, distance, height)

  private def sameDirection(a: Double, b: Double): Boolean = math.abs(TreeShape.wrapped(a - b)) < 1e-9

  def home: Result =
    Result.all(
      List(
        ChristmasCamera.Home ==== TreeOrbit(-0.52, 0.11, 3.7, 0.82),
        ChristmasCamera.MinDistance ==== 2.3,
        ChristmasCamera.MaxDistance ==== 3.7,
        ChristmasCamera.limited(ChristmasCamera.Home) ==== ChristmasCamera.Home,
      )
    )

  def dragKeepsLimits: Property =
    for {
      orbit <- genOrbit.forAll
      dx    <- Gen.double(Range.linearFrac(-5000.0, 5000.0)).forAll
      dy    <- Gen.double(Range.linearFrac(-5000.0, 5000.0)).forAll
    } yield {
      val dragged = ChristmasCamera.dragged(orbit, dx, dy)
      Result.all(
        List(
          Result.assert(math.abs(dragged.yaw - (orbit.yaw - dx * ChristmasCamera.YawPerPixel)) < 1e-9).log("yaw"),
          Result
            .assert(dragged.pitch >= ChristmasCamera.MinPitch && dragged.pitch <= ChristmasCamera.MaxPitch)
            .log("pitch"),
          dragged.distance ==== orbit.distance,
          dragged.targetHeight ==== orbit.targetHeight,
        )
      )
    }

  def zoomKeepsLimits: Property =
    for {
      orbit  <- genOrbit.forAll
      delta  <- Gen.double(Range.linearFrac(-4000.0, 4000.0)).forAll
      before <- Gen.double(Range.linearFrac(-10.0, 600.0)).forAll
      after  <- Gen.double(Range.linearFrac(-10.0, 600.0)).forAll
    } yield {
      def inLimits(distance: Double): Boolean =
        distance >= ChristmasCamera.MinDistance && distance <= ChristmasCamera.MaxDistance
      Result.all(
        List(
          Result.assert(inLimits(ChristmasCamera.wheeled(orbit, delta).distance)).log("wheel"),
          Result.assert(inLimits(ChristmasCamera.pinched(orbit, before, after).distance)).log("pinch"),
          ChristmasCamera.wheeled(orbit, delta).yaw ==== orbit.yaw,
        )
      )
    }

  def pinchNearer: Property =
    for {
      orbit  <- genOrbit.forAll
      before <- Gen.double(Range.linearFrac(20.0, 300.0)).forAll
      more   <- Gen.double(Range.linearFrac(1.0, 300.0)).forAll
    } yield Result.assert(ChristmasCamera.pinched(orbit, before, before + more).distance <= orbit.distance)

  def arrowKey: Property =
    for {
      orbit <- genOrbit.forAll
      steps <- Gen.element1(-1, 1).forAll
    } yield {
      val turned = ChristmasCamera.turned(orbit, steps)
      Result.all(
        List(
          Result.assert(math.abs(turned.yaw - orbit.yaw - steps.toDouble * 0.28) < 1e-9).log("yaw"),
          turned.copy(yaw = orbit.yaw) ==== orbit,
        )
      )
    }

  def nearestYaw: Property =
    for {
      from <- Gen.double(Range.linearFrac(-30.0, 30.0)).forAll
      to   <- Gen.double(Range.linearFrac(-30.0, 30.0)).forAll
    } yield {
      val result = ChristmasCamera.nearestYaw(from, to)
      Result.all(
        List(
          Result.assert(math.abs(result - from) <= math.Pi + 1e-9).log("at most half a turn"),
          Result.assert(sameDirection(result, to)).log("the wanted bearing"),
        )
      )
    }

  def staysInRoom: Property =
    genOrbit.forAll.map { orbit =>
      val view = ChristmasCamera.view(orbit)
      Result.all(
        List(
          Result
            .assert(
              math.abs(view.position.x) < ChristmasRoom.HalfWidth && math.abs(view.position.z) < ChristmasRoom.HalfDepth
            )
            .log("inside the walls"),
          Result
            .assert(view.position.y > 0.0 && view.position.y < ChristmasRoom.Height)
            .log("between floor and ceiling"),
          view.target ==== kevinlee.xmas.model.Vec3(0.0, orbit.targetHeight, 0.0),
        )
      )
    }

  def followReachesGoal: Property =
    for {
      current <- genOrbit.forAll
      goal    <- genOrbit.forAll
    } yield {
      val later = ChristmasCamera.followed(current, goal, 60.0)
      Result.all(
        List(
          Result.assert(math.abs(later.yaw - goal.yaw) < 1e-6).log("yaw"),
          Result.assert(math.abs(later.pitch - goal.pitch) < 1e-6).log("pitch"),
          Result.assert(math.abs(later.distance - goal.distance) < 1e-6).log("distance"),
          Result.assert(math.abs(later.targetHeight - goal.targetHeight) < 1e-6).log("height"),
        )
      )
    }

  def followNoTime: Property =
    for {
      current <- genOrbit.forAll
      goal    <- genOrbit.forAll
      seconds <- Gen.double(Range.linearFrac(-2.0, 0.0)).forAll
    } yield ChristmasCamera.followed(current, goal, seconds) ==== current

  def driftRule: Property =
    for {
      idle   <- Gen.double(Range.linearFrac(0.0, 20.0)).forAll
      motion <- XmasGens.genMotion.forAll
    } yield {
      val closed = ChristmasCamera.drift(idle, GiftBox.Closed, motion)
      Result.all(
        List(
          ChristmasCamera.drift(idle, GiftBox.Open, motion) ==== 0.0,
          ChristmasCamera.drift(idle, GiftBox.Closed, Motion.Reduced) ==== 0.0,
          Result.assert(closed >= 0.0 && closed <= 1.0).log("from 0 to 1"),
          Result.assert(motion.isReduced || idle > 3.0 || closed === 0.0).log("not before 3 seconds"),
          Result.assert(motion.isReduced || idle < 7.0 || closed === 1.0).log("full after 7 seconds"),
        )
      )
    }

  def driftOnlyYaw: Property =
    for {
      goal    <- genOrbit.forAll
      drift   <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
      seconds <- Gen.double(Range.linearFrac(0.0, 0.05)).forAll
    } yield {
      val drifted = ChristmasCamera.drifted(goal, drift, seconds)
      Result.all(
        List(
          drifted.copy(yaw = goal.yaw) ==== goal,
          Result.assert(drifted.yaw >= goal.yaw).log("it turns one way"),
          ChristmasCamera.drifted(goal, 0.0, seconds) ==== goal,
        )
      )
    }

  def homeShortest: Property =
    genOrbit.forAll.map { goal =>
      val home = ChristmasCamera.home(goal)
      Result.all(
        List(
          Result.assert(sameDirection(home.yaw, ChristmasCamera.Home.yaw)).log("the first view"),
          Result.assert(math.abs(home.yaw - goal.yaw) <= math.Pi + 1e-9).log("the shortest turn"),
          home.copy(yaw = ChristmasCamera.Home.yaw) ==== ChristmasCamera.Home,
        )
      )
    }

  def fieldOfView: Property =
    Gen.double(Range.linearFrac(0.2, 4.0)).forAll.map { aspect =>
      val fov = ChristmasCamera.fieldOfView(aspect)
      Result.all(
        List(
          Result.assert(fov >= 60.0 && fov <= 84.0).log("limits"),
          Result.assert(aspect < 1.5 || fov === 60.0).log("a wide page"),
          Result.assert(aspect >= 1.5 || fov > 60.0).log("a narrow page"),
        )
      )
    }
}
