package kevinlee.xmas.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.message.{RoleColors, TextRole}

import java.nio.file.{Files, Paths}

/** The letter that replaces the 3D room gets its colors from the style sheet, and the gift tag gets them from Scala. */
object RoleStylesSpec extends Properties {

  override def tests: List[Test] = List(
    example("To and From have the same colors in the style sheet as on the gift tag", sameColors)
  )

  /** The tests run in the root folder of the repository. */
  private val css: String = Files.readString(Paths.get("static", "styles", "main.css"))

  private def colorOf(className: String): Option[String] =
    (raw"\.flat \.letter \." + className + raw"\s*\{\s*color:\s*(#[0-9a-f]{6});\s*\}")
      .r
      .findFirstMatchIn(css)
      .map(_.group(1))

  def sameColors: Result = Result.all(
    List(
      colorOf("message-to") ==== RoleColors.tag(TextRole.To).some,
      colorOf("message-from") ==== RoleColors.tag(TextRole.From).some,
    )
  )
}
