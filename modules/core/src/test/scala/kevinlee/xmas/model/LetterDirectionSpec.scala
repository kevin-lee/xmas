package kevinlee.xmas.model

import hedgehog.*
import hedgehog.runner.*

object LetterDirectionSpec extends Properties {

  override def tests: List[Test] = List(
    example("a vowel sign that has its own width goes from left to right, as its letter does", spacingMarks),
    example("a sign with no letter has no direction", neutrals),
  )

  // The vowel signs AA of Devanagari, Bengali and Tamil. Unicode has them as marks and not as letters.
  def spacingMarks: Result =
    List(0x093e, 0x09be, 0x0bbe).map(LetterDirection.of) ==== List.fill(3)(LetterDirection.LeftToRight)

  def neutrals: Result =
    List(' ', '!', '(').map(sign => LetterDirection.of(sign.toInt)) ==== List.fill(3)(LetterDirection.Neutral)
}
