package kevinlee.xmas.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.model.{Graphemes, Greeting, Receiver}

object MessageLayoutSpec extends Properties {

  override def tests: List[Test] = List(
    property("the message starts with the greeting that the sender chose and ends with the sender", greeting),
    property("the layout keeps every letter in the order of reading", keepsLetters),
    property("each letter is inside the area", insideArea),
    example("a word stays whole when the letters can still have a readable size", wholeWords),
    example("a word that is far too long breaks", breaksLongWord),
    property("a narrow area wraps the lines, so the letters are larger than without a wrap", wraps),
    property("each letter is nearer to the visitor than the letter before it, and all are almost in 1 plane", stacks),
    example("a message with no lines has no letters", noLines),
  )

  private val measure: String => Double = text => Graphemes.split(text).length.toDouble * 0.5

  private val genArea: Gen[MessageArea] =
    for {
      width  <- Gen.double(Range.linearFrac(0.8, 3.0))
      height <- Gen.double(Range.linearFrac(0.8, 2.0))
    } yield MessageArea(width, height, 0.23)

  private def rows(text: String): List[String] =
    MessageLayout
      .of(List(MessageLine(text, LineAlign.Middle, 1.0, 0.0)), measure, MessageArea(780.0, 270.0, 230.0))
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
      val first = card.to match {
        case Some(Receiver(name, Greeting.Dear)) => "Dear " + name.value + ","
        case Some(Receiver(name, Greeting.NameOnly)) => name.value + ","
        case None => "Merry Christmas"
      }
      Result.all(List(lines.headOption ==== first.some, lines.lastOption ==== card.from.value.some))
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

  def noLines: Result = MessageLayout.of(Nil, measure, MessageArea(1.0, 1.0, 0.2)).letters ==== Nil
}
