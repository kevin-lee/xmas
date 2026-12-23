package kevinlee.xmas.i18n

import refined4s.*
import refined4s.modules.cats.derivation.*

import java.util.regex.Matcher

type Template = Template.Type

/** A text with 1 placeholder, for example `Dear {name},`. It has its own type, so nobody can show it without a value. */
object Template extends Newtype[String], CatsEqShow[String] {

  private val Placeholder = "\\{[^{}]*\\}".r

  extension (template: Template) {

    /** The text with `text` in place of the placeholder. */
    def fill(text: String): String = Placeholder.replaceFirstIn(template.value, Matcher.quoteReplacement(text))
  }
}
