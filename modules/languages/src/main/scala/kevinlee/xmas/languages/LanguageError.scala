package kevinlee.xmas.languages

import cats.derived.*
import cats.{Eq, Show}

/** A problem in a language file. `place` is the path of the text in the file, for example `site.form.title`. */
final case class LanguageError(file: String, place: String, problem: String) derives Eq, Show

object LanguageError {

  /** What the person who edits the file reads. */
  def message(error: LanguageError): String =
    if (error.place.isEmpty) s"${error.file}: ${error.problem}"
    else s"${error.file}: ${error.place} ${error.problem}"
}
