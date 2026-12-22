package kevinlee.xmas

import hedgehog.*
import kevinlee.xmas.model.*

object XmasGens {

  /** Parts of names in many scripts, with accents, emoji of several code points, and characters that JSON or an address escapes. */
  private val Parts: List[String] = List(
    "Kevin",
    "Emma",
    "케빈",
    "지우",
    "Zoë",
    "José",
    "Ñandú",
    "Иван",
    "Ελένη",
    "محمد",
    "さくら",
    "王小明",
    "नेहा",
    "O'Brien",
    "\"Bob\"",
    "<b>",
    "\\",
    "#/m/",
    "?a=1&b",
    "100%",
    "🎄",
    "👩‍👩‍👧",
    "👍🏽",
    "🇰🇷",
  )

  val genName: Gen[PersonName] =
    Gen
      .elementUnsafe(Parts)
      .list(Range.linear(1, 6))
      .map(parts => PersonName.fromInput(parts.mkString(" ")).getOrElse(PersonName.unsafeFrom("Emma")))

  val genGreeting: Gen[Greeting] = Gen.elementUnsafe(Greeting.all)

  val genCard: Gen[GiftCard] =
    for {
      from     <- genName
      to       <- genName
      greeting <- genGreeting
    } yield GiftCard(from, to, greeting)

  val genMotion: Gen[Motion] = Gen.element1(Motion.Full, Motion.Reduced)
}
