package kevinlee.xmas.model

import hedgehog.*
import hedgehog.runner.*

object GraphemesSpec extends Properties {

  override def tests: List[Test] = List(
    example("a letter below another letter stays with it in Khmer and Burmese", stacked),
    example("the vowels and the tones of Thai and Lao stay with their letter", signs),
    example("the characters of Japanese and Chinese are each alone", alone),
    example("an emoji of several parts and a flag are 1 character", emoji),
    example("a digit and the key around it are 1 character", keycap),
  )

  def stacked: Result = Result.all(
    List(
      Graphemes.split("បុណ្យ") ==== List("បុ", "ណ្យ"),
      Graphemes.split("ខ្មែរ") ==== List("ខ្មែ", "រ"),
      Graphemes.split("ခရစ္စမတ်") ==== List("ခ", "ရ", "စ္စ", "မ", "တ်"),
    )
  )

  def signs: Result = Result.all(
    List(
      Graphemes.split("สุขสันต์") ==== List("สุ", "ข", "สั", "น", "ต์"),
      Graphemes.split("น้ำ") ==== List("น้ำ"),
      Graphemes.split("ນ້ຳ") ==== List("ນ້ຳ"),
    )
  )

  def alone: Result = Graphemes.split("聖誕快樂！メリー") ==== List("聖", "誕", "快", "樂", "！", "メ", "リ", "ー")

  def emoji: Result = Graphemes.split("👩‍👩‍👧🇰🇷👍🏽") ==== List("👩‍👩‍👧", "🇰🇷", "👍🏽")

  // The key is the enclosing mark U+20E3.
  def keycap: Result = Graphemes.split("1\uFE0F\u20E32\u20E3") ==== List("1\uFE0F\u20E3", "2\u20E3")
}
