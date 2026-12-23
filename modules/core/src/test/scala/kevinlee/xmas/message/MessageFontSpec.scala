package kevinlee.xmas.message

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.i18n.{Language, Languages}
import kevinlee.xmas.model.PersonName

object MessageFontSpec extends Properties {

  override def tests: List[Test] = List(
    example("the marker font stays for the letters that it has, and for scripts with their own font", marker),
    example("one letter that the marker font does not have changes the font", playful),
    example("a message in English or Korean keeps the marker font", keeps),
    example("a name can change the font of the whole message", names),
    example("the languages with other Latin letters, Cyrillic or Greek have the other font", languages),
    example("both fonts are first in their stack, and the font for Korean is in both", stacks),
  )

  private def fonts(texts: String*): List[MessageFont] = texts.toList.map(MessageFont.of)

  def marker: Result =
    fonts("Merry Christmas", "Zoë Ñandú ß ÿ", "Œuvre ı", "“Emma” – …", "케빈 🎄", "შობა", "Ծնունդ", "") ====
      List.fill(8)(MessageFont.Marker)

  def playful: Result = fonts("Łukasz", "Győző", "Иван", "Ελένη", "Nguyễn", "Yoʻldosh", "Emma Š") ====
    List.fill(7)(MessageFont.Playful)

  def keeps: Result =
    List("en", "ko").map(code =>
      Language.parse(code).map(MessageFont.of(_, List(PersonName.unsafeFrom("Zoë 지우"))))
    ) ====
      List.fill(2)(MessageFont.Marker.some)

  def names: Result = Result.all(
    List(
      MessageFont
        .of(Languages.English.language, List("Kevin", "Łukasz").map(PersonName.unsafeFrom)) ==== MessageFont.Playful,
      MessageFont.of(Languages.English.language, Nil) ==== MessageFont.Marker,
    )
  )

  def languages: Result =
    List("de", "fr", "es", "ka", "hy", "pl", "vi", "tr", "ru", "el", "kk").map(code =>
      code -> Language.parse(code).map(MessageFont.of(_, Nil))
    ) ==== (
      List("de", "fr", "es", "ka", "hy").map(_ -> MessageFont.Marker.some) ++
        List("pl", "vi", "tr", "ru", "el", "kk").map(_ -> MessageFont.Playful.some)
    )

  def stacks: Result = Result.all(
    List(
      MessageFont.Marker.families.take(2) ==== List("Gochi Hand", "Gaegu"),
      MessageFont.Playful.families.take(2) ==== List("Playpen Sans", "Gaegu"),
      Result.assert(MessageFont.Marker.stack.startsWith("'Gochi Hand', 'Gaegu', ")),
      Result.assert(MessageFont.Playful.stack.endsWith(", cursive")),
    )
  )
}
