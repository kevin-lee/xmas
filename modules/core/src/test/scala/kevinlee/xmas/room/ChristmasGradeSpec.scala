package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*

object ChristmasGradeSpec extends Properties {

  override def tests: List[Test] = List(
    example("the grade of the room is Warm hearth, with the values of the mock-up", hearthValues),
    example("the lens has the values of the mock-up", lensValues),
    property("a graded colour stays between black and white", staysInRange),
    example("the grade makes shadows colder and highlights warmer", coldShadowsWarmHighlights),
    example("the grade gives more contrast: dark grey goes darker and light grey goes lighter", moreContrast),
    example("black is not fully black after the grade, as on film", liftedBlack),
  )

  private val genUnit: Gen[Double] = Gen.double(Range.linearFrac(0.0, 1.0))

  private val genColour: Gen[Tint] =
    for {
      red   <- genUnit
      green <- genUnit
      blue  <- genUnit
    } yield Tint(red, green, blue)

  def hearthValues: Result = {
    val grade = ChristmasGrade.Hearth
    Result.all(
      List(
        grade.shadow ==== Tint(-0.012, 0.004, 0.03),
        grade.highlight ==== Tint(1.06, 1.0, 0.9),
        (grade.contrast, grade.saturation, grade.lift) ==== ((0.42, 1.06, 0.012)),
      )
    )
  }

  def lensValues: Result = ChristmasLens.Film ==== ChristmasLens(vignette = 0.5, grain = 0.032, fringe = 0.008)

  def staysInRange: Property =
    for {
      colour <- genColour.forAll
    } yield {
      val graded = ChristmasGrade.graded(ChristmasGrade.Hearth, colour)
      Result
        .assert(List(graded.red, graded.green, graded.blue).forall(part => part >= 0.0 && part <= 1.0))
        .log(s"$colour -> $graded")
    }

  def coldShadowsWarmHighlights: Result = {
    val dark  = ChristmasGrade.graded(ChristmasGrade.Hearth, Tint(0.08, 0.08, 0.08))
    val light = ChristmasGrade.graded(ChristmasGrade.Hearth, Tint(0.9, 0.9, 0.9))
    Result.all(
      List(
        Result.assert(dark.blue > dark.red).log(s"a shadow is colder: $dark"),
        Result.assert(light.red > light.blue).log(s"a highlight is warmer: $light"),
      )
    )
  }

  def moreContrast: Result = {
    val dark  = ChristmasGrade.graded(ChristmasGrade.Hearth, Tint(0.25, 0.25, 0.25))
    val light = ChristmasGrade.graded(ChristmasGrade.Hearth, Tint(0.75, 0.75, 0.75))
    Result.all(
      List(
        Result.assert(dark.green < 0.25).log(s"dark grey is darker: $dark"),
        Result.assert(light.green > 0.75).log(s"light grey is lighter: $light"),
      )
    )
  }

  def liftedBlack: Result = {
    val black = ChristmasGrade.graded(ChristmasGrade.Hearth, Tint(0.0, 0.0, 0.0))
    Result.all(
      List(
        Result.assert(black.green > 0.0 && black.green < 0.03).log(s"black: $black"),
        // The shadow tint takes red away, but a part of a colour is never less than 0 before the lift.
        Result.assert(black.red > 0.0 && black.red <= ChristmasGrade.Hearth.lift).log(s"red: $black"),
        Result.assert(black.blue > black.red).log(s"black is a little blue: $black"),
      )
    )
  }
}
