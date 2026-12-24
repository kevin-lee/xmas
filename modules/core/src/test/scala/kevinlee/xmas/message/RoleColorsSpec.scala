package kevinlee.xmas.message

import hedgehog.*
import hedgehog.runner.*

object RoleColorsSpec extends Properties {

  override def tests: List[Test] = List(
    example("To is green and From is blue in the message", messageColors),
    example("the other lines of the message stay gold", gold),
    example("the name of the receiver on the tag is green, and a text with no name stays dark red", tagColors),
    example("the letters of the message are light, and the name on the tag is dark", readable),
  )

  /** Red, green and blue, from 0 to 255. */
  private def partsOf(color: String): List[Int] =
    color.drop(1).grouped(2).map(Integer.parseInt(_, 16)).toList

  private def strongest(color: String): Int = {
    val parts = partsOf(color)
    parts.indexOf(parts.max)
  }

  private val Green: Int = 1
  private val Blue: Int  = 2

  def messageColors: Result = {
    val to   = RoleColors.message(TextRole.To)
    val from = RoleColors.message(TextRole.From)
    Result.all(
      List(
        List(to.top, to.bottom).map(strongest) ==== List(Green, Green),
        List(from.top, from.bottom).map(strongest) ==== List(Blue, Blue),
        // The warm light of the gold letters would make the blue grey.
        Result.assert(List(to, from).forall(ink => ink.glow.red <= ink.glow.green && ink.glow.red <= ink.glow.blue)),
      )
    )
  }

  def gold: Result = {
    val plain = RoleColors.message(TextRole.Plain)
    Result.all(List(plain.top ==== "#fffbe8", plain.bottom ==== "#ffc658"))
  }

  def tagColors: Result = Result.all(
    List(
      strongest(RoleColors.tag(TextRole.To)) ==== Green,
      strongest(RoleColors.tag(TextRole.From)) ==== Blue,
      RoleColors.tag(TextRole.Plain) ==== "#8e1018",
    )
  )

  def readable: Result = {
    def brightness(color: String): Double =
      partsOf(color).zip(List(0.2126, 0.7152, 0.0722)).map { case (part, weight) => part.toDouble / 255.0 * weight }.sum
    Result.all(
      List(TextRole.To, TextRole.From).flatMap { role =>
        val ink = RoleColors.message(role)
        List(ink.top, ink.bottom).map(color => Result.assert(brightness(color) > 0.6).log(s"$role $color")) ++
          List(Result.assert(brightness(RoleColors.tag(role)) < 0.4).log(s"$role on the tag"))
      }
    )
  }
}
