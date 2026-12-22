package kevinlee.xmas.gen

import cats.syntax.all.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Writes `index.html`, the entry page of Vite, in the root folder of the repository.
  *
  * Run it with `sbt gen/run`. The npm scripts `predev` and `prebuild` run it.
  */
object GenerateSite {

  def indexHtmlUnder(root: Path): Path = root.resolve("index.html")

  private def write(path: Path, content: String): Either[GenError, Unit] =
    Either
      .catchNonFatal {
        val _ = Files.write(path, content.getBytes(StandardCharsets.UTF_8))
      }
      .leftMap(error => GenError.WriteFailed(path, error.toString))

  /** Writes the page for the value of [[Analytics.SettingName]], or nothing when the value is not valid. */
  def generate(setting: Option[String], root: Path): Either[GenError, Option[Analytics]] =
    for {
      analytics <- Analytics.fromSetting(setting)
      _         <- write(indexHtmlUnder(root), IndexHtml.render(analytics))
    } yield analytics

  /** What the person who runs it reads. */
  def report(analytics: Option[Analytics]): String =
    analytics.fold(s"Generated index.html with no Google Analytics, because ${Analytics.SettingName} is not set.")(
      found => s"Generated index.html with Google Analytics for ${found.ids.toList.map(_.value).mkString(", ")}."
    )

  def main(args: Array[String]): Unit =
    generate(sys.env.get(Analytics.SettingName), Paths.get("")) match {
      case Left(error) =>
        Console.err.println(GenError.message(error))
        sys.exit(1)
      case Right(analytics) =>
        println(report(analytics))
    }
}
