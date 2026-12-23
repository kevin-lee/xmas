package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*

object Mulberry32Spec extends Properties {

  override def tests: List[Test] = List(
    example("the first numbers for some seeds are the numbers of rng in the JavaScript design", sameAsDesign),
    property("all numbers are from 0 (included) to 1 (not included)", inRange),
    property("take gives the numbers of next, one after the other", takeIsNext),
    property("the same seed gives the same numbers", sameSeed),
  )

  /** The numbers of `rng(seed)` of `room.js`, from `node`. */
  private val designNumbers: List[(Int, List[Double])] = List(
    71   -> List(0.7626883224584162, 0.1596074199769646, 0.6049508412834257, 0.6784193101339042, 0.4892836078070104),
    1984 -> List(0.22984682628884912, 0.7609899593517184, 0.25886171171441674, 0.13421445712447166, 0.6134042560588568),
    -5   -> List(0.48384718922898173, 0.05296749505214393, 0.9390332337934524, 0.7963776015676558, 0.9763057488016784),
    0 -> List(0.26642920868471265, 0.0003297457005828619, 0.2232720274478197, 0.1462021479383111, 0.46732782293111086),
    Int.MaxValue -> List(0.4290980885270983, 0.12713524978607893, 0.3852774982806295, 0.39639189024455845,
      0.11962746665813029),
  )

  def sameAsDesign: Result =
    Result.all(
      designNumbers.map {
        case (seed, expected) =>
          val (_, numbers) = Mulberry32(seed).take(expected.length)
          (numbers ==== expected).log("seed " + seed.toString)
      }
    )

  private val genSeed: Gen[Int] = Gen.int(Range.linear(Int.MinValue, Int.MaxValue))

  def inRange: Property =
    for {
      seed  <- genSeed.forAll
      count <- Gen.int(Range.linear(1, 200)).forAll
    } yield {
      val (_, numbers) = Mulberry32(seed).take(count)
      Result.all(
        List(
          numbers.length ==== count,
          Result.assert(numbers.forall(n => n >= 0.0 && n < 1.0)).log(numbers.toString),
        )
      )
    }

  def takeIsNext: Property =
    for {
      seed  <- genSeed.forAll
      count <- Gen.int(Range.linear(0, 20)).forAll
    } yield {
      val (last, numbers)    = Mulberry32(seed).take(count)
      val (byNext, reversed) = (0 until count).foldLeft((Mulberry32(seed), List.empty[Double])) {
        case ((rng, acc), _) =>
          val (following, number) = rng.next
          (following, number :: acc)
      }
      Result.all(List(numbers ==== reversed.reverse, last ==== byNext))
    }

  def sameSeed: Property =
    for {
      seed <- genSeed.forAll
    } yield Mulberry32(seed).take(10) ==== Mulberry32(seed).take(10)
}
