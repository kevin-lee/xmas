package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*

object GiftPlaceSpec extends Properties {

  override def tests: List[Test] = List(
    example("the big gift box is outside the branches and on the rug", underTheTree),
    example("the first view of the camera looks at the front of the box, and the tree does not hide it", firstView),
    example("the small gifts leave the side of the big box free", free),
  )

  def underTheTree: Result = {
    val corner = math.hypot(GiftPlace.Distance + GiftPlace.Depth / 2.0, GiftPlace.Width / 2.0)
    Result.all(
      List(
        Result.assert(GiftPlace.Distance - GiftPlace.Depth / 2.0 > TreeShape.radiusAt(0.0)).log("the branches"),
        Result.assert(corner < 2.35).log("the rug"),
      )
    )
  }

  def firstView: Result = Result.all(
    List(
      ChristmasCamera.Home.yaw ==== GiftPlace.Bearing,
      Result.assert(!TreeShape.hides(ChristmasCamera.view(ChristmasCamera.Home).position, GiftPlace.Box)),
    )
  )

  def free: Result =
    Result.all((1 to 4).toList.map(side => Result.assert(GiftPlace.stack(side).distanceTo(GiftPlace.Box) > 1.2)))
}
