package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object ChristmasSwaySpec extends Properties {

  override def tests: List[Test] = List(
    property("the sway is small: at most 14 mm to the side and 11 mm up or down", small),
    property("the sway moves the camera", moves),
    property("the sway has no jump: a short time later the camera is almost at the same place", smooth),
  )

  private val genSeconds: Gen[Double] = Gen.double(Range.linearFrac(0.0, 600.0))

  def small: Property =
    for {
      seconds <- genSeconds.forAll
    } yield {
      val sway = ChristmasSway.at(seconds)
      Result
        .assert(
          math.abs(sway.x) <= ChristmasSway.Side && math.abs(sway.y) <= ChristmasSway.Up &&
            math.abs(sway.roll) <= ChristmasSway.Roll && math.abs(sway.pitch) <= ChristmasSway.Turn &&
            math.abs(sway.yaw) <= ChristmasSway.Turn
        )
        .log(s"$seconds s: $sway")
    }

  def moves: Property =
    for {
      seconds <- genSeconds.forAll
    } yield {
      val a = ChristmasSway.at(seconds)
      val b = ChristmasSway.at(seconds + 2.0)
      Result.assert(a =!= b).log(s"$a and $b")
    }

  def smooth: Property =
    for {
      seconds <- genSeconds.forAll
    } yield {
      val a = ChristmasSway.at(seconds)
      val b = ChristmasSway.at(seconds + 1.0 / 60.0)
      Result.assert(math.abs(a.x - b.x) < 0.001 && math.abs(a.y - b.y) < 0.001).log(s"$a and $b")
    }
}
