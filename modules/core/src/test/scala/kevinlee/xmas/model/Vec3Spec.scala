package kevinlee.xmas.model

import hedgehog.*
import hedgehog.runner.*

object Vec3Spec extends Properties {

  override def tests: List[Test] = List(
    example("a point between 2 points is at the given part of the way", between),
    example("a direction has the length 1, and a point with no length has no direction", directions),
  )

  def between: Result = {
    val from = Vec3(1.0, 2.0, 3.0)
    val to   = Vec3(5.0, -2.0, 11.0)
    Result.all(
      List(
        from.lerp(to, 0.0) ==== from,
        from.lerp(to, 0.25) ==== Vec3(2.0, 1.0, 5.0),
        from.lerp(to, 1.0) ==== to,
      )
    )
  }

  def directions: Result = Result.all(
    List(
      Vec3(0.0, 0.0, -4.0).normalized ==== Vec3(0.0, 0.0, -1.0),
      Vec3.zero.normalized ==== Vec3.zero,
    )
  )
}
