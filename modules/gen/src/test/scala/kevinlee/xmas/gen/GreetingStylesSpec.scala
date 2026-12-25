package kevinlee.xmas.gen

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

import java.nio.file.{Files, Paths}
import java.util.regex.Pattern

/** The greetings in the form often differ only at the end, for example `지우에게,` and `지우께,`. So the style sheet must
  * never hide a part of them, also with a long name.
  */
object GreetingStylesSpec extends Properties {

  override def tests: List[Test] = List(
    example("nothing hides the end of a greeting", nothingHidden),
    example("a greeting that is wider than the card goes on in the next line", wraps),
    example("a greeting has half of a row, or its own row when its text needs more", ownRow),
  )

  /** The tests run in the root folder of the repository. */
  private val css: String = Files.readString(Paths.get("static", "styles", "main.css"))

  /** The properties of the first rule with exactly this selector. It is empty when there is no such rule. */
  private def rule(selector: String): Map[String, String] =
    ("(?m)^" + Pattern.quote(selector) + raw"\s*\{([^}]*)\}")
      .r
      .findFirstMatchIn(css)
      .toList
      .flatMap(_.group(1).split(';').toList)
      .map(_.split(":", 2).toList.map(_.trim))
      .collect { case List(name, value) => name -> value }
      .toMap

  def nothingHidden: Result = {
    val text = rule(".greet span")
    Result.all(
      List(
        // With a wrong selector, the other checks would pass.
        Result.assert(text.contains("font")).log(text.show),
        text.get("overflow") ==== none[String],
        text.get("text-overflow") ==== none[String],
        text.get("white-space") ==== none[String],
      )
    )
  }

  /** A name can be 1 long word, so the line can break inside of a word too. */
  def wraps: Result = rule(".greet span").get("overflow-wrap") ==== "anywhere".some

  def ownRow: Result = {
    val row    = rule(".greet")
    val option = rule(".greet label")
    Result.all(
      List(
        row.get("display") ==== "flex".some,
        row.get("flex-wrap") ==== "wrap".some,
        option.get("flex") ==== "0 1 calc(50% - 4px)".some,
        option.get("min-width") ==== "fit-content".some,
        // The 2 halves and the gap between them fill the row.
        row.get("gap") ==== "8px".some,
      )
    )
  }
}
