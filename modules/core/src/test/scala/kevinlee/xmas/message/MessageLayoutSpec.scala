package kevinlee.xmas.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.i18n.BreakableText
import kevinlee.xmas.model.Graphemes

object MessageLayoutSpec extends Properties {

  override def tests: List[Test] = List(
    property("the message starts with the greeting that the sender chose and ends with the sender", greeting),
    property("the layout keeps every letter in the order of reading", keepsLetters),
    property("each letter is inside the area", insideArea),
    example("a word stays whole when the letters can still have a readable size", wholeWords),
    example("a word that is far too long breaks", breaksLongWord),
    property("a narrow area wraps the lines, so the letters are larger than without a wrap", wraps),
    property("each letter is nearer to the visitor than the letter before it, and all are almost in 1 plane", stacks),
    example("a line with no spaces breaks only between its parts, and the reader sees no mark", parts),
    example("a line with parts and spaces keeps its spaces", partsAndSpaces),
    example("a message with no lines has no letters", noLines),
  )

  private val measure: String => Double = text => Graphemes.split(text).length.toDouble * 0.5

  private val genArea: Gen[MessageArea] =
    for {
      width  <- Gen.double(Range.linearFrac(0.8, 3.0))
      height <- Gen.double(Range.linearFrac(0.8, 2.0))
    } yield MessageArea(width, height, 0.23)

  private def rows(text: String): List[String] = rowsOf(MessageLine.of(text, LineAlign.Middle, 1.0, 0.0))

  private def rowsOf(line: MessageLine): List[String] =
    MessageLayout
      .of(List(line), measure, MessageArea(780.0, 270.0, 230.0))
      .letters
      .groupBy(_.y)
      .toList
      .sortBy { case (y, _) => -y }
      .map { case (_, letters) => letters.map(_.letter).mkString }

  def greeting: Property =
    for {
      card <- XmasGens.genCard.forAll
      lines = MessageLine.of(card).map(_.text)
    } yield {
      val first = card.to.fold(card.language.message.christmas.plain)(to => to.greeting.text.fill(to.name.value))
      val last  = card.language.message.signature.fill(card.from.value)
      Result.all(List(lines.headOption ==== first.some, lines.lastOption ==== last.some))
    }

  def keepsLetters: Property =
    for {
      card <- XmasGens.genCard.forAll
      area <- genArea.forAll
      lines = MessageLine.of(card)
    } yield MessageLayout.of(lines, measure, area).letters.map(_.letter) ====
      lines.flatMap(line => Graphemes.split(line.text)).filter(_.trim.nonEmpty)

  def insideArea: Property =
    for {
      card <- XmasGens.genCard.forAll
      area <- genArea.forAll
    } yield Result.all(MessageLayout.of(MessageLine.of(card), measure, area).letters.map { letter =>
      val half = measure(letter.letter) * letter.size / 2.0
      Result
        .assert(math.abs(letter.x) + half <= area.width / 2.0 + 1e-6 && math.abs(letter.y) <= area.height / 2.0)
        .log(letter.toString)
    })

  def wholeWords: Result =
    rows("Alexandria Konstantinopolous-Smith") ==== List("Alexandria", "Konstantinopolous-Smith")

  def breaksLongWord: Result = Result.assert(rows("W" * 40).length > 1)

  def wraps: Property =
    for {
      card <- XmasGens.genCard.forAll
      lines = MessageLine.of(card)
      wide  = lines.map(line => measure(line.text) * line.scale).maxOption.getOrElse(1.0)
      out   = MessageLayout.of(lines, measure, MessageArea(1.1, 1.8, 0.23))
    } yield Result.assert(out.font >= math.min(0.23, math.min(1.1 / wide, 1.8 / 7.8)) * 0.99).log(out.font.toString)

  def stacks: Property =
    for {
      card <- XmasGens.genCard.forAll
      area <- genArea.forAll
    } yield {
      val places = MessageLayout.of(MessageLine.of(card), measure, area).letters.map(_.near)
      Result.all(
        // The depth picture of the room can tell 0.1 mm at the place of the message.
        places.zip(places.drop(1)).map { case (one, next) => Result.assert(next - one >= 1e-4).log(s"$one, $next") } ++
          List(Result.assert(places.forall(near => near >= 0.0 && near <= 0.1)).log("almost in 1 plane"))
      )
    }

  def parts: Result = {
    def rowsOfParts(text: String): List[String] =
      rowsOf(MessageLine(BreakableText(text).parts, LineAlign.Middle, 1.0, 0.0))
    Result.all(
      List(
        // It fits in 1 row, so nothing breaks.
        rowsOfParts("メリー|クリスマス") ==== List("メリークリスマス"),
        rowsOfParts("笑顔あふれる|素敵な一年に|なりますように。") ==== List("笑顔あふれる素敵な一年に", "なりますように。"),
        BreakableText("a|b c|d").plain ==== "ab cd",
        BreakableText("a").parts ==== List("a"),
      )
    )
  }

  def partsAndSpaces: Result = {
    val line   = MessageLine(List("aa bb", "cc"), LineAlign.Middle, 1.0, 0.0)
    val placed = MessageLayout.of(List(line), measure, MessageArea(780.0, 270.0, 230.0)).letters.map(_.x)
    val steps  = placed.zip(placed.drop(1)).map { case (one, next) => next - one }
    // The space is 1 letter wide, and there is no space before "cc".
    Result.all(
      List(line.text ==== "aa bbcc", Result.assert(steps.lift(1).exists(_ > steps.lift(3).getOrElse(0.0) * 1.5)))
    )
  }

  def noLines: Result = MessageLayout.of(Nil, measure, MessageArea(1.0, 1.0, 0.2)).letters ==== Nil
}
