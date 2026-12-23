package kevinlee.xmas.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.i18n.{Language, Languages}
import kevinlee.xmas.model.{Graphemes, TextDirection}

import java.text.Bidi

/** Java has the rules of Unicode for texts with 2 directions (UAX 9), and the browser build does not. So this test compares
  * [[ReadingOrder]] with Java, and it runs only on the JVM.
  */
object ReadingOrderJavaSpec extends Properties {

  override def tests: List[Test] = List(
    property("a line has the same order as in Java", sameAsJava).config(_.copy(testLimit = 2000)),
    property("a mix of letters, numbers and marks has the same order as in Java", mixes)
      .config(_.copy(testLimit = 5000)),
    example("each greeting has the same order as in Java, with each kind of name", greetings),
  )

  private def java(text: String, base: TextDirection): Bidi = {
    val flag = base match {
      case TextDirection.LeftToRight => Bidi.DIRECTION_LEFT_TO_RIGHT
      case TextDirection.RightToLeft => Bidi.DIRECTION_RIGHT_TO_LEFT
    }
    new Bidi(text, flag)
  }

  private def same(text: String, base: TextDirection): Result = {
    val found = ReadingOrder.levels(text, base)
    val bidi  = java(text, base)
    val parts = Graphemes.split(text)
    val known = parts.zip(parts.scanLeft(0)(_ + _.length)).map { case (part, start) => (part, bidi.getLevelAt(start)) }
    val same  =
      // When all goes from left to right, Java has the level 0 for all, also for Arabic digits, which have the level 2.
      if (bidi.isLeftToRight) found.filter { case (_, level) => level % 2 =!= 0 } ==== Nil
      else found ==== known
    same.log(s"$base: $text")
  }

  private val genBase: Gen[TextDirection] = Gen.element1(TextDirection.LeftToRight, TextDirection.RightToLeft)

  def sameAsJava: Property =
    for {
      name <- XmasGens.genName.forAll
      base <- genBase.forAll
    } yield same(name.value, base)

  def mixes: Property =
    for {
      parts <- Gen
                 .element1(
                   "a",
                   "B",
                   "ש",
                   "ח",
                   "م",
                   "ی",
                   "न",
                   "1",
                   "23",
                   "٣",
                   "۴",
                   " ",
                   ",",
                   ".",
                   "،",
                   "۔",
                   "-",
                   "+",
                   "%",
                   "$",
                   "#",
                   "/",
                   ":",
                   "(",
                   ")",
                   "[",
                   "]",
                   "!",
                   "&",
                   "'",
                   "🎄",
                   "가"
                 )
                 .list(Range.linear(1, 14))
                 .forAll
      base  <- genBase.forAll
      // Java gives the spaces at the end of a line their own level, and a line of a message has none.
      text = parts.mkString.trim
    } yield if (text.isEmpty) Result.success else same(text, base)

  def greetings: Result = Result.all(
    for {
      language <- Languages.all
      greeting <- language.message.greetings.toList
      name     <- List("Emma", "محمد", "דנה", "नेहा", "Emma (دانا)", "Ali 2", "100%", "O'Brien")
    } yield same(greeting.text.fill(name), language.direction)
  )
}
