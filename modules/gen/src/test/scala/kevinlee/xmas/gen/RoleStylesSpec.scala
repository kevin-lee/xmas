package kevinlee.xmas.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.message.{RoleColors, TextRole}

import java.nio.file.{Files, Paths}
import java.util.regex.Pattern

/** The pages get the colors of To and From from the style sheet, and the gift tag gets them from Scala. */
object RoleStylesSpec extends Properties {

  override def tests: List[Test] = List(
    example("To and From have the same colors in the style sheet as on the gift tag", sameColors),
    example("the lines and the titles with a name, and the selected greeting, have these colors", usedColors),
  )

  /** The tests run in the root folder of the repository. */
  private val css: String = Files.readString(Paths.get("static", "styles", "main.css"))

  private def variable(name: String): Option[String] =
    (raw"--" + name + raw":\s*(#[0-9a-f]{6});").r.findFirstMatchIn(css).map(_.group(1))

  private def colorOf(selector: String): Option[String] =
    ("(?m)^" + Pattern.quote(selector) + raw"\s*\{[^}]*?(?<![-\w])color:\s*([^;]+);")
      .r
      .findFirstMatchIn(css)
      .map(_.group(1))

  def sameColors: Result = Result.all(
    List(
      variable("to") ==== RoleColors.tag(TextRole.To).some,
      variable("from") ==== RoleColors.tag(TextRole.From).some,
    )
  )

  def usedColors: Result = Result.all(
    List(
      colorOf(".card .message-to") ==== "var(--to)".some,
      colorOf(".card .message-from") ==== "var(--from)".some,
      colorOf(".greet input[checked] + span") ==== "var(--to)".some,
    )
  )
}
