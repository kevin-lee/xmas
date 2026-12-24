package kevinlee.xmas.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.i18n.{Language, Languages, Template}
import kevinlee.xmas.model.{PersonName, TextDirection}

object GiftTagSpec extends Properties {

  override def tests: List[Test] = List(
    property("the tag has the name of the receiver", named),
    example("the tag of a gift with no name says that it is for the visitor", forAnyone),
    example("the tag is in the language of the message", korean),
    example("a language with no word above the name has only the name on the tag", nothingAbove),
    example("the tag of a language from right to left has this direction, also for a Latin name", rightToLeft),
  )

  private val english: Language = Languages.English.language

  def named: Property =
    for {
      name <- XmasGens.genName.forAll
    } yield GiftTag.of(name.some, english) ==== GiftTag("To".some, name.value, TextDirection.LeftToRight, TextRole.To)

  def forAnyone: Result =
    GiftTag
      .of(none[PersonName], english) ==== GiftTag(none[String], "For you", TextDirection.LeftToRight, TextRole.Plain)

  def korean: Result = Language.parse("ko").fold(Result.failure) { language =>
    Result.all(
      List(
        GiftTag
          .of(PersonName.unsafeFrom("지우").some, language) ==== GiftTag(
          "받는 분".some,
          "지우",
          TextDirection.LeftToRight,
          TextRole.To
        ),
        GiftTag.of(none[PersonName], language) ==== GiftTag(
          none[String],
          "당신을 위한 선물",
          TextDirection.LeftToRight,
          TextRole.Plain
        ),
      )
    )
  }

  def rightToLeft: Result = Language.parse("ar").fold(Result.failure) { language =>
    GiftTag.of(PersonName.unsafeFrom("Emma").some, language) ====
      GiftTag("إلى".some, "Emma", TextDirection.RightToLeft, TextRole.To)
  }

  def nothingAbove: Result = {
    val texts    = english.giftTag.copy(above = "", name = Template("{name}へ"))
    val japanese = english.copy(giftTag = texts)
    GiftTag.of(PersonName.unsafeFrom("さくら").some, japanese) ==== GiftTag(
      none[String],
      "さくらへ",
      TextDirection.LeftToRight,
      TextRole.To,
    )
  }
}
