package kevinlee.xmas.message

import hedgehog.*
import hedgehog.runner.*

object LetterPictureSpec extends Properties {

  override def tests: List[Test] = List(
    example("a normal letter has a square picture", square),
    property("a wide piece has a picture with space for its edge on both sides", wide),
  )

  def square: Result = List(0.0, 0.5, 1.0).map(LetterPicture.width) ==== List.fill(3)(LetterPicture.Height)

  def wide: Property =
    for {
      ems <- Gen.double(Range.linearFrac(0.0, 25.0)).forAll
      width = LetterPicture.width(ems)
    } yield Result.all(
      List(
        Result.assert(width.toDouble >= ems * LetterPicture.Font.toDouble + 120.0).log(s"$ems: $width"),
        // Each device with WebGL 2 can show a picture of 4096 pixels.
        Result.assert(width >= LetterPicture.Height && width <= 4096).log(s"$ems: $width"),
      )
    )
}
