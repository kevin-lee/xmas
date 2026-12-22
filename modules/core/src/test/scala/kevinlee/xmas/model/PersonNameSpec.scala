package kevinlee.xmas.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens

object PersonNameSpec extends Properties {

  override def tests: List[Test] = List(
    example("a name is on one line, with single spaces", oneLine),
    example("a name has no hidden marks that change the direction of the text", noDirectionMarks),
    example("an empty input gives no name", noName),
    example("a long name keeps its first 40 characters, and an emoji is one character", longName),
    property("a name stays the same when it is read again", stable),
    example("emoji, flags and letters with marks are one character each", graphemes),
    property("the characters of a text are the whole text", graphemesKeepAll),
  )

  private def text(raw: String): Option[String] = PersonName.fromInput(raw).map(_.value)

  def oneLine: Result = text("  Emma \n  Rose\t ") ==== "Emma Rose".some

  def noDirectionMarks: Result = text("a\u202Eb\u0000c") ==== "ab c".some

  def noName: Result = Result.all(List("", "   ", "\n\t", "\u202E").map(raw => text(raw) ==== none[String]))

  def longName: Result = Result.all(
    List("가", "👩‍👩‍👧", "🇰🇷", "x").map(one => text(one * 60) ==== (one * PersonName.MaxLength).some)
  )

  def stable: Property =
    for {
      name <- XmasGens.genName.forAll
    } yield PersonName.fromInput(name.value) ==== name.some

  def graphemes: Result =
    Graphemes.split("a👩‍👩‍👧👍🏽🇰🇷🇯🇵नि가❤️") ==== List("a", "👩‍👩‍👧", "👍🏽", "🇰🇷", "🇯🇵", "नि", "가", "❤️")

  def graphemesKeepAll: Property =
    for {
      name <- XmasGens.genName.forAll
    } yield Result.all(
      List(
        Graphemes.split(name.value).mkString ==== name.value,
        Result.assert(Graphemes.split(name.value).forall(_.nonEmpty)),
      )
    )
}
