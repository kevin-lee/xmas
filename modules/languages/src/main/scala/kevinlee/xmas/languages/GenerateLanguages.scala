package kevinlee.xmas.languages

import cats.syntax.all.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Reads the language files and writes the Scala code of the languages. The build of `core` runs it before the
  * compiler, with 2 arguments: the folder of the language files and the file to write.
  */
object GenerateLanguages {

  private def filesIn(folder: Path): List[(String, String)] =
    Using.resource(Files.list(folder))(
      _.iterator
        .asScala
        .toList
        .filter(_.getFileName.toString.endsWith(".json"))
        .sortBy(_.getFileName.toString)
        .map(path => path.getFileName.toString -> Files.readString(path, StandardCharsets.UTF_8))
    )

  def generate(folder: Path, target: Path): Either[String, Unit] =
    LanguageFile
      .readAll(filesIn(folder))
      .toEither
      .bimap(
        _.toList.map(LanguageError.message).mkString("The language files are not valid:\n  ", "\n  ", ""),
        { languages =>
          val _ = Files.createDirectories(target.getParent)
          val _ = Files.writeString(target, LanguagesSource.of(languages), StandardCharsets.UTF_8)
        },
      )

  /** An error stops the build. It runs inside sbt, so it must not end the process. */
  def main(args: Array[String]): Unit = args.toList match {
    case List(folder, target) => generate(Paths.get(folder), Paths.get(target)).fold(sys.error, identity)
    case _ => sys.error("GenerateLanguages needs the folder of the language files and the file to write.")
  }
}
