package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.model.Vec3

object TreeShapeSpec extends Properties {

  override def tests: List[Test] = List(
    property("the trunk line is inside the tree from the lowest branches to the top", trunkInside),
    property("a point below the branches, above the top or outside the branches is not inside the tree", outside),
    property("the tree hides a gift stack on the far side from the camera", hidesFarStack),
    property("the tree does not hide the gift stack on the side of the camera", showsNearStack),
    property("the tree does not hide an ornament from a camera that it faces", showsOrnament),
  )

  private val genBearing: Gen[Double] = Gen.double(Range.linearFrac(-math.Pi, math.Pi))

  private val genDistance: Gen[Double] =
    Gen.double(Range.linearFrac(ChristmasCamera.MinDistance, ChristmasCamera.MaxDistance))

  /** The place of the camera of the room view at a bearing and a distance. */
  private def cameraAt(bearing: Double, distance: Double): Vec3 =
    ChristmasCamera.view(ChristmasCamera.Home.copy(yaw = bearing, distance = distance)).position

  def trunkInside: Property =
    for {
      u <- Gen.double(Range.linearFrac(0.0, 0.97)).forAll
    } yield Result.assert(TreeShape.inside(Vec3(0.0, TreeShape.heightAt(u), 0.0)))

  def outside: Property =
    for {
      bearing <- genBearing.forAll
      u       <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
      more    <- Gen.double(Range.linearFrac(0.0, 3.0)).forAll
    } yield Result.all(
      List(
        Result.assert(!TreeShape.inside(TreeShape.around(bearing, 0.0, TreeShape.Base - 0.01 - more))).log("below"),
        Result.assert(!TreeShape.inside(TreeShape.around(bearing, 0.0, TreeShape.Top + 0.01 + more))).log("above"),
        Result
          .assert(!TreeShape.inside(TreeShape.around(bearing, TreeShape.radiusAt(u) + more, TreeShape.heightAt(u))))
          .log("outside the branches"),
      )
    )

  def hidesFarStack: Property =
    for {
      side     <- Gen.int(Range.linear(0, 4)).forAll
      distance <- genDistance.forAll
    } yield {
      val stack = GiftPlace.stack(side).copy(y = 0.35)
      Result.assert(TreeShape.hides(cameraAt(GiftPlace.bearingOf(side) + math.Pi, distance), stack))
    }

  def showsNearStack: Property =
    for {
      side     <- Gen.int(Range.linear(0, 4)).forAll
      distance <- genDistance.forAll
      turn     <- Gen.double(Range.linearFrac(-0.6, 0.6)).forAll
    } yield {
      val stack = GiftPlace.stack(side).copy(y = 0.35)
      Result.assert(!TreeShape.hides(cameraAt(GiftPlace.bearingOf(side) + turn, distance), stack))
    }

  def showsOrnament: Property =
    for {
      ornament <- Gen.elementUnsafe(OrnamentPlan.all).forAll
      distance <- genDistance.forAll
      side     <- Gen.double(Range.linearFrac(-0.5, 0.5)).forAll
    } yield Result.assert(!TreeShape.hides(cameraAt(ornament.bearing + side, distance), ornament.middle))
}
