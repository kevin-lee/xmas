package kevinlee.xmas.model

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens

import java.nio.charset.StandardCharsets
import java.util.Base64

object LinkCodeSpec extends Properties {

  override def tests: List[Test] = List(
    property("a code gives back its text", roundTrip),
    property("a code has only characters that an address does not escape", plainAddress),
    property("a Base64 decoder does not find the text", notBase64),
    property("a code that lost its end has no text", cutCode),
    property("a code with another character in it has no text", changedCode),
    example("something that is not a code has no text", notCodes),
  )

  /** Any text, and also the names that people type. */
  private val genText: Gen[String] =
    Gen.choice1(Gen.string(Gen.unicode, Range.linear(0, 60)), XmasGens.genCard.map(_.from.value))

  def roundTrip: Property =
    for {
      text <- genText.forAll
    } yield LinkCode.decode(LinkCode.encode(text)) ==== text.some

  def plainAddress: Property =
    for {
      text <- genText.forAll
      code = LinkCode.encode(text)
    } yield Result.assert(code.matches("[A-Za-z0-9_-]+")).log(code)

  def notBase64: Property =
    for {
      name <- Gen.string(Gen.alpha, Range.linear(4, 40)).forAll
    } yield {
      val seen = new String(Base64.getUrlDecoder.decode(LinkCode.encode(name)), StandardCharsets.ISO_8859_1)
      Result.assert(!seen.contains(name)).log(seen)
    }

  def cutCode: Property =
    for {
      text <- genText.forAll
      code = LinkCode.encode(text)
      lost <- Gen.int(Range.linear(1, code.length)).forAll
    } yield LinkCode.decode(code.dropRight(lost)) ==== none[String]

  def changedCode: Property =
    for {
      text <- genText.forAll
      code = LinkCode.encode(text)
      // Not the last character, because a part of its bits can have no meaning.
      place <- Gen.int(Range.linear(0, code.length - 2)).forAll
      other <- Gen.alphaNum.forAll
    } yield {
      val expected = if (code.charAt(place) === other) text.some else none[String]
      LinkCode.decode(code.updated(place, other)) ==== expected
    }

  def notCodes: Result =
    Result.all(List("", "A", "%%%", "한글", "abc", "WyJLZXZpbiJd").map(LinkCode.decode(_) ==== none[String]))
}
