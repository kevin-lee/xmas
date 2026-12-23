package kevinlee.xmas.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.i18n.Language
import kevinlee.xmas.model.{LetterDirection, TextDirection}
import kevinlee.xmas.model.TextDirection.{LeftToRight, RightToLeft}

object ReadingOrderSpec extends Properties {

  override def tests: List[Test] = List(
    example("the direction of a text is the direction of its first letter", direction),
    example("the 5 languages from right to left have this direction, and the others do not", languages),
    example("a text in 1 direction is 1 run", oneRun),
    example("a comma is at the end of the line in the direction of the line", commas),
    example("a name from the other direction keeps its own direction", names),
    example("a number goes from left to right in Hebrew and Arabic", numbers),
    example("brackets stay round the name that they belong to", brackets),
    property("the runs are the whole text, and each has its own place", keepsAll),
    property("a line with no letters from right to left is 1 run", latin),
  )

  /** What the eye sees from left to right. A run from right to left is in its own order here. */
  private def seen(text: String, base: TextDirection): List[String] =
    ReadingOrder.runs(text, base).sortBy(_.fromLeft).map(_.text)

  def direction: Result =
    List("English", "עברית", "العربية", "“پنجابی”", "123 עברית", "हिन्दी", "123", "").map(TextDirection.of) ====
      List(LeftToRight, RightToLeft, RightToLeft, RightToLeft, RightToLeft, LeftToRight, LeftToRight, LeftToRight)

  def languages: Result = Result.all(
    List(
      List("en", "ko", "hi", "pa-Guru", "ta").flatMap(Language.parse).map(_.direction) ==== List.fill(5)(LeftToRight),
      List("ar", "fa", "he", "ur", "pa-Arab").flatMap(Language.parse).map(_.direction) ==== List.fill(5)(RightToLeft),
    )
  )

  def oneRun: Result = Result.all(
    List(
      ReadingOrder.runs("Dear Emma,", LeftToRight) ==== List(TextRun("Dear Emma,", LeftToRight, 0)),
      ReadingOrder.runs("إلى محمد،", RightToLeft) ==== List(TextRun("إلى محمد،", RightToLeft, 0)),
      ReadingOrder.runs("", LeftToRight) ==== Nil,
    )
  )

  def commas: Result = Result.all(
    List(
      seen("إلى Emma،", RightToLeft) ==== List("،", "Emma", "إلى "),
      seen("Dear محمد,", LeftToRight) ==== List("Dear ", "محمد", ","),
      // A run has its direction, so that the canvas turns a bracket or a comma in the right way.
      ReadingOrder.runs("שלום Emma,", RightToLeft).map(_.direction) ==== List(RightToLeft, LeftToRight, RightToLeft),
    )
  )

  def names: Result = Result.all(
    List(
      seen("Emma Rose عزیز،", RightToLeft) ==== List(" عزیز،", "Emma Rose"),
      seen("Dear دانا Emma,", LeftToRight) ==== List("Dear ", "دانا", " Emma,"),
      seen("Dear دانا محمد,", LeftToRight) ==== List("Dear ", "دانا محمد", ","),
    )
  )

  def numbers: Result = Result.all(
    List(
      seen("דנה 12,5 שלום", RightToLeft) ==== List(" שלום", "12,5", "דנה "),
      seen("Dear דנה 2,", LeftToRight) ==== List("Dear ", "2", "דנה ", ","),
    )
  )

  def brackets: Result = Result.all(
    List(
      seen("إلى Emma (Kim)،", RightToLeft) ==== List("،", "Emma (Kim)", "إلى "),
      seen("Dear Emma (دانا),", LeftToRight) ==== List("Dear Emma (", "دانا", "),"),
      // The first pair gets its direction first, and the pair after it then follows it.
      seen("(aב)[ג]", LeftToRight) ==== List("(a", "ב", ")[", "ג", "]"),
    )
  )

  def keepsAll: Property =
    for {
      name <- XmasGens.genName.forAll
      base <- Gen.element1(LeftToRight, RightToLeft).forAll
      runs = ReadingOrder.runs(name.value, base)
    } yield Result.all(
      List(
        runs.map(_.text).mkString ==== name.value,
        runs.map(_.fromLeft).sorted ==== runs.indices.toList,
      )
    )

  def latin: Property =
    for {
      name <- XmasGens.genName.forAll
      hasOther = name.value.exists(letter => LetterDirection.of(letter.toInt) === LetterDirection.Arabic)
    } yield Result.assert(hasOther || ReadingOrder.runs(name.value, LeftToRight).sizeIs == 1).log(name.value)
}
