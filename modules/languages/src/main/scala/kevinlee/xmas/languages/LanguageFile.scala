package kevinlee.xmas.languages

import cats.data.{NonEmptyList, ValidatedNel}
import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import io.circe.parser.parse
import io.circe.{Json, JsonObject}

import java.text.Collator
import java.util.Locale

/** A text of a language file with its name. */
final case class NamedText(name: String, text: String) derives Eq, Show

/** The texts of one part of the site, for example of the form. */
final case class Section(name: String, texts: List[NamedText]) derives Eq, Show

/** What a language file has, after the check. With no `site`, the language is only for messages. */
final case class LanguageFile(
  code: String,
  englishName: String,
  nativeName: String,
  greetings: List[NamedText],
  message: List[NamedText],
  giftTag: List[NamedText],
  site: Option[List[Section]],
) derives Eq,
      Show

/** Reads and checks the language files. The English file is the model: each other file must have the same texts with the
  * same placeholders, and only the greetings can be different. The compiler checks the English file, because the
  * generated code gives each text by its name to the types of `core`.
  */
object LanguageFile {

  type Checked[A] = ValidatedNel[LanguageError, A]

  val EnglishCode: String = "en"

  private val Extension: String = ".json"

  /** The version of the format. */
  private val Format: Int = 1

  private val TopFields: Set[String] = Set(
    "format",
    "code",
    "englishName",
    "nativeName",
    "message",
    "giftTag",
    "site",
    "backTranslation",
    "confidence",
    "notes",
  )

  /** The only text that can be empty. */
  private val CanBeEmpty: Set[String] = Set("giftTag.above")

  /** The texts of the message that can have a `|` at each place where a line can break. */
  private[languages] val Breakable: Set[String] = Set("christmas", "newYear", "wish", "closing")

  private val CanBreak: Set[String] = Breakable.map("message." + _)

  private val Placeholder = "\\{[^{}]*\\}".r
  private val CodeForm    = "[a-z]{2,3}(-[A-Z][a-z]{3})?(-([A-Z]{2}|[0-9]{3}))?".r
  private val IdForm      = "[a-z0-9]+(-[a-z0-9]+)*".r
  private val NameForm    = "[a-z][A-Za-z0-9]*".r

  private def failed[A](file: String, place: String, problem: String): Checked[A] =
    LanguageError(file, place, problem).invalidNel[A]

  private def ensure(file: String, place: String, holds: Boolean, problem: => String): Checked[Unit] =
    if (holds) ().validNel[LanguageError] else failed(file, place, problem)

  private def placeholders(text: String): List[String] = Placeholder.findAllIn(text).toList.sorted

  /** The text at a place, when it is a text that the site can show. */
  private def textOf(file: String, place: String, value: Option[Json]): Checked[String] =
    value.fold(failed[String](file, place, "is missing")) { json =>
      json.asString.fold(failed[String](file, place, "is not a text")) { text =>
        List(
          ensure(file, place, text.nonEmpty || CanBeEmpty.contains(place), "is empty"),
          ensure(file, place, text.trim === text, "has a space at its start or its end"),
          ensure(file, place, !text.exists(Character.isISOControl), "has a line break or a hidden character"),
          ensure(file, place, !text.contains('|') || CanBreak.contains(place), "cannot have a |"),
          ensure(
            file,
            place,
            text.split("\\|", -1).forall(part => part.nonEmpty && part.trim === part) || !text.contains('|'),
            "has a | at its start or its end, or next to a space or to another |",
          ),
          ensure(
            file,
            place,
            !Placeholder.replaceAllIn(text, "").exists("{}".contains(_)),
            "has a { or a } that is not part of a placeholder",
          ),
        ).sequence_.as(text)
      }
    }

  private def objectOf(file: String, place: String, value: Option[Json]): Checked[JsonObject] =
    value.fold(failed[JsonObject](file, place, "is missing"))(
      _.asObject.fold(failed[JsonObject](file, place, "is not an object"))(_.validNel)
    )

  private def textsOf(file: String, place: String, fields: JsonObject): Checked[List[NamedText]] =
    fields.toList.traverse {
      case (name, json) =>
        val here = place + "." + name
        ensure(file, here, NameForm.matches(name), "is not a name that the generated code can have") *>
          textOf(file, here, json.some).map(NamedText(name, _))
    }

  private def sameNames(file: String, place: String, found: List[String], expected: List[String]): Checked[Unit] =
    expected.diff(found).traverse_(name => failed[Unit](file, place + "." + name, "is missing")) *>
      found
        .diff(expected)
        .traverse_(name => failed[Unit](file, place + "." + name, s"is not a text of $EnglishCode$Extension"))

  /** Whether the texts have the names and the placeholders of the English texts. */
  private def sameAs(
    file: String,
    place: String,
    texts: List[NamedText],
    english: List[NamedText],
  ): Checked[Unit] =
    sameNames(file, place, texts.map(_.name), english.map(_.name)) *>
      texts.traverse_ { text =>
        english.find(_.name === text.name).traverse_ { model =>
          val expected = placeholders(model.text)
          ensure(
            file,
            place + "." + text.name,
            placeholders(text.text) === expected,
            if (expected.isEmpty) "must have no placeholder"
            else s"must have ${expected.mkString(" and ")} once, and no other placeholder",
          )
        }
      }

  private def greetingOf(file: String, place: String, json: Json): Checked[NamedText] =
    objectOf(file, place, json.some).andThen { fields =>
      (
        textOf(file, place + ".id", fields("id")).andThen(id =>
          ensure(file, place + ".id", IdForm.matches(id), "can have only lower-case letters, digits and -").as(id)
        ),
        textOf(file, place + ".text", fields("text")).andThen(text =>
          ensure(
            file,
            place + ".text",
            placeholders(text) === List("{name}"),
            "must have {name} once, and no other placeholder",
          ).as(text)
        ),
      ).mapN(NamedText.apply)
    }

  /** The id of the greeting that is only the name. Each language has it. */
  private val NameOnly: String = "name"

  private def greetingsOf(file: String, value: Option[Json]): Checked[List[NamedText]] = {
    val place = "message.greetings"
    value
      .flatMap(_.asArray)
      .fold(failed[List[NamedText]](file, place, "is missing or is not a list"))(items =>
        items.toList.zipWithIndex.traverse { case (json, index) => greetingOf(file, s"$place[$index]", json) }
      )
      .andThen { greetings =>
        val ids = greetings.map(_.name)
        (
          ensure(file, place, ids.distinct.sizeIs == ids.length, "has the same id more than once") *>
            ensure(file, place, ids.lastOption.contains(NameOnly), s"must end with the id \"$NameOnly\"")
        ).as(greetings)
      }
  }

  private def siteOf(file: String, fields: JsonObject): Checked[List[Section]] =
    fields.toList.traverse {
      case (name, json) =>
        val place = "site." + name
        ensure(file, place, NameForm.matches(name), "is not a name that the generated code can have") *>
          objectOf(file, place, json.some).andThen(textsOf(file, place, _)).map(Section(name, _))
    }

  private def contentOf(file: String, top: JsonObject): Checked[LanguageFile] = {
    val header  =
      top
        .keys
        .toList
        .filterNot(TopFields.contains)
        .traverse_(name => failed[Unit](file, name, "is not a field of the format")) *>
        ensure(file, "format", top("format").flatMap(_.asNumber).flatMap(_.toInt).contains(Format), s"is not $Format")
    val code    = textOf(file, "code", top("code")).andThen(code =>
      (
        ensure(file, "code", CodeForm.matches(code), "is not a language code, for example ko or zh-Hant-TW") *>
          ensure(file, "code", file === code + Extension, "is not the name of the file")
      ).as(code)
    )
    val message = objectOf(file, "message", top("message")).andThen(fields =>
      (greetingsOf(file, fields("greetings")), textsOf(file, "message", fields.remove("greetings"))).tupled
    )
    val giftTag = objectOf(file, "giftTag", top("giftTag")).andThen(textsOf(file, "giftTag", _))
    val site    = top("site").traverse(json => objectOf(file, "site", json.some).andThen(siteOf(file, _)))
    header *>
      (
        code,
        textOf(file, "englishName", top("englishName")),
        textOf(file, "nativeName", top("nativeName")),
        message,
        giftTag,
        site,
      ).mapN {
        case (code, englishName, nativeName, (greetings, texts), tag, sections) =>
          LanguageFile(code, englishName, nativeName, greetings, texts, tag, sections)
      }
  }

  private[languages] def read(file: String, content: String): Checked[LanguageFile] =
    parse(content).fold(
      error => failed(file, "", "is not valid JSON: " + error.message),
      json => objectOf(file, "", json.some).andThen(contentOf(file, _)),
    )

  private def matches(language: LanguageFile, english: LanguageFile): Checked[Unit] = {
    val file = language.code + Extension
    sameAs(file, "message", language.message, english.message) *>
      sameAs(file, "giftTag", language.giftTag, english.giftTag) *>
      language.site.traverse_ { sections =>
        val models = english.site.getOrElse(Nil)
        sameNames(file, "site", sections.map(_.name), models.map(_.name)) *>
          sections.traverse_(section =>
            models
              .find(_.name === section.name)
              .traverse_(model => sameAs(file, "site." + section.name, section.texts, model.texts))
          )
      }
  }

  /** The alphabetical order of the English names. */
  private[languages] val byEnglishName: Ordering[LanguageFile] = {
    val collator = Collator.getInstance(Locale.ROOT)
    Ordering.fromLessThan[LanguageFile]((a, b) => collator.compare(a.englishName, b.englishName) < 0).orElseBy(_.code)
  }

  /** The languages in the files, English first and then in the order of their English names. A file is its name and its content. */
  def readAll(files: List[(String, String)]): Checked[NonEmptyList[LanguageFile]] =
    files.traverse { case (name, content) => read(name, content) }.andThen { languages =>
      val (found, others) = languages.partition(_.code === EnglishCode)
      found
        .find(_.site.isDefined)
        .fold(
          failed[NonEmptyList[LanguageFile]](EnglishCode + Extension, "site", "is missing")
        )(english =>
          others.traverse_(matches(_, english)).as(NonEmptyList(english, others.sorted(using byEnglishName)))
        )
    }
}
