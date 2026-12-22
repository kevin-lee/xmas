package kevinlee.xmas.message

import hedgehog.*
import hedgehog.runner.*

object LetterFlightSpec extends Properties {

  override def tests: List[Test] = List(
    property("each letter starts in the box, floats, and ends in the message", startAndEnd),
    property("a letter never jumps and never goes back on its way out", noJump),
    example("the lid moves before the first letter leaves", lidFirst),
    property("the clock stays in the time of the way", clockLimits),
    property("a click in the middle of the way goes back from the same place", turnsRound),
    property("with reduced motion the message is there at once, and it is gone at once", still),
    property("a floating letter is near the picture", nearPicture),
    example("a click on the box opens it and closes it", toggles),
  )

  private val genChance: Gen[Double] = Gen.double(Range.linearFrac(0.0, 1.0))
  private val genClock: Gen[Double]  = Gen.double(Range.linearFrac(0.0, LetterFlight.Duration))
  private val genBox: Gen[GiftBox]   = Gen.element1(GiftBox.Closed, GiftBox.Open)

  private val genLetter: Gen[(Int, Int)] =
    for {
      count <- Gen.int(Range.linear(1, 150))
      index <- Gen.int(Range.linear(0, count - 1))
    } yield (index, count)

  def startAndEnd: Property =
    for {
      letter <- genLetter.forAll
      chance <- genChance.forAll
      (index, count) = letter
    } yield Result.all(
      List(
        LetterFlight.stage(index, count, chance, 0.0) ==== LetterStage(0.0, 0.0),
        LetterFlight.stage(index, count, chance, LetterFlight.SettleStart) ==== LetterStage(1.0, 0.0),
        LetterFlight.stage(index, count, chance, LetterFlight.Duration + 1e-9) ==== LetterStage(1.0, 1.0),
      )
    )

  def noJump: Property =
    for {
      letter <- genLetter.forAll
      chance <- genChance.forAll
      clock  <- genClock.forAll
      (index, count) = letter
      now            = LetterFlight.stage(index, count, chance, clock)
      next           = LetterFlight.stage(index, count, chance, clock + 1.0 / 60.0)
    } yield Result.all(
      List(next.out - now.out, next.settle - now.settle).map(step => Result.assert(step >= 0.0 && step < 0.06))
    )

  def lidFirst: Result = Result.all(
    List(
      LetterFlight.lid(0.0) ==== 0.0,
      LetterFlight.lid(LetterFlight.LidSeconds) ==== 1.0,
      Result.assert(LetterFlight.lid(LetterFlight.OutStart) > 0.7),
    )
  )

  def clockLimits: Property =
    for {
      clock   <- genClock.forAll
      box     <- genBox.forAll
      seconds <- Gen.double(Range.linearFrac(-1.0, 20.0)).forAll
      next = LetterFlight.stepped(clock, box, seconds, still = false)
    } yield Result.assert(next >= 0.0 && next <= LetterFlight.Duration).log(next.toString)

  def turnsRound: Property =
    for {
      clock <- genClock.forAll
      next  = LetterFlight.stepped(clock, GiftBox.Closed, 0.0, still = false)
      later = LetterFlight.stepped(clock, GiftBox.Closed, 0.1, still = false)
    } yield Result.all(List(next ==== clock, Result.assert(later <= clock)))

  def still: Property =
    for {
      clock <- genClock.forAll
    } yield Result.all(
      List(
        LetterFlight.stepped(clock, GiftBox.Open, 0.0, still = true) ==== LetterFlight.Duration,
        LetterFlight.stepped(clock, GiftBox.Closed, 0.0, still = true) ==== 0.0,
      )
    )

  def nearPicture: Property =
    for {
      letter <- genLetter.forAll
      a      <- genChance.forAll
      b      <- genChance.forAll
      clock  <- genClock.forAll
      (index, count) = letter
      place          = LetterFlight.swirl(index, count, a, b, clock)
    } yield Result
      .assert(List(place.x, place.y, place.near).forall(value => math.abs(value) <= 1.0))
      .log(place.toString)

  def toggles: Result =
    Result.all(List(GiftBox.Closed.toggled ==== GiftBox.Open, GiftBox.Open.toggled ==== GiftBox.Closed))
}
