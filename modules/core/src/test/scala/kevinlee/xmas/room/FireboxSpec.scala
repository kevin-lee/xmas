package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.model.Vec3

object FireboxSpec extends Properties {

  override def tests: List[Test] = List(
    example("the firebox has no ceiling: its walls go up into the chimney, behind the lintel", openTop),
    property("the soot is more at each height, from clean bricks to black", sootGoesUp),
    example("the bricks behind the fire are clean, and the bricks at the lintel are black", sootAtTheFire),
    property("an eye sees less of the back wall when it is higher or farther away", seenLess),
  )

  private val genHeight: Gen[Double] = Gen.double(Range.linearFrac(0.0, ChristmasRoom.Height))

  /** The middle of the fire. */
  private val fire: Vec3 = Vec3(ChristmasRoom.HalfWidth - 0.27, 0.42, 0.0)

  def openTop: Result =
    Result.all(
      List(
        Firebox.Face ==== ChristmasRoom.HalfWidth - 0.5,
        Firebox.Floor ==== 0.13,
        Firebox.Lintel ==== 0.95,
        // The lintel is thin, so there is space behind it for the flue.
        Result.assert(Firebox.Face + Firebox.LintelDepth < Firebox.Back - 0.3).log(Firebox.LintelDepth.toString),
        // The walls go at least half a metre up from the opening.
        Result.assert(Firebox.Top >= Firebox.Lintel + 0.5).log(Firebox.Top.toString),
        Result.assert(Firebox.Top < ChristmasRoom.Height).log(Firebox.Top.toString),
        // The fire is in the firebox.
        Result
          .assert(fire.x > Firebox.Face && fire.x < Firebox.Back)
          .log(fire.toString),
      )
    )

  def sootGoesUp: Property =
    for {
      first  <- genHeight.forAll
      second <- genHeight.forAll
    } yield {
      val low  = math.min(first, second)
      val high = math.max(first, second)
      Result.all(
        List(
          Result.assert(Firebox.soot(low) >= 0.0 && Firebox.soot(high) <= 1.0).log(s"$low, $high"),
          Result
            .assert(Firebox.soot(low) <= Firebox.soot(high))
            .log(s"${Firebox.soot(low)} at $low, ${Firebox.soot(high)} at $high"),
        )
      )
    }

  def sootAtTheFire: Result =
    Result.all(
      List(
        Firebox.soot(Firebox.Floor) ==== 0.0,
        Result.assert(Firebox.soot(fire.y) <= 0.05).log(Firebox.soot(fire.y).toString),
        // Half of the way up the opening, the bricks still show.
        Result
          .assert(Firebox.soot((Firebox.Floor + Firebox.Lintel) / 2.0) < 0.5)
          .log(Firebox.soot((Firebox.Floor + Firebox.Lintel) / 2.0).toString),
        Result.assert(Firebox.soot(Firebox.Lintel) >= 0.9).log(Firebox.soot(Firebox.Lintel).toString),
        Firebox.soot(Firebox.Top) ==== 1.0,
      )
    )

  def seenLess: Property =
    for {
      height <- Gen.double(Range.linearFrac(0.1, 0.9)).forAll
      away   <- Gen.double(Range.linearFrac(0.5, 6.0)).forAll
      more   <- Gen.double(Range.linearFrac(0.01, 1.0)).forAll
      z      <- Gen.double(Range.linearFrac(-2.0, 2.0)).forAll
    } yield {
      val eye     = Vec3(Firebox.Face - away, height, z)
      val seen    = Firebox.seenUpTo(eye)
      val higher  = Firebox.seenUpTo(eye.copy(y = height + more))
      val farther = Firebox.seenUpTo(eye.copy(x = eye.x - more))
      Result.all(
        List(
          // An eye under the lintel sees a part of the wall over the opening.
          Result.assert(seen > Firebox.Lintel).log(s"$seen from $eye"),
          Result.assert(higher < seen).log(s"$higher from higher, $seen from $eye"),
          Result.assert(farther < seen).log(s"$farther from farther, $seen from $eye"),
          // To the side is the same as straight in front.
          Result.assert(math.abs(Firebox.seenUpTo(eye.copy(z = 0.0)) - seen) < 1e-9).log(s"$seen from $eye"),
        )
      )
    }

}
