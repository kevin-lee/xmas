package kevinlee.xmas.model

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*

/** How the message starts. The sender chooses it. */
enum Greeting derives Eq, Show {

  /** "Dear Emma," */
  case Dear

  /** "Emma," */
  case NameOnly
}

object Greeting {

  val Default: Greeting = Greeting.Dear

  val all: List[Greeting] = Greeting.values.toList

  extension (greeting: Greeting) {

    def code: String = greeting match {
      case Greeting.Dear => "dear"
      case Greeting.NameOnly => "name"
    }

    /** The first line of the message to `name`. */
    def line(name: String): String = greeting match {
      case Greeting.Dear => "Dear " + name + ","
      case Greeting.NameOnly => name + ","
    }
  }

  def parse(code: String): Option[Greeting] = all.find(_.code === code)
}

/** A message in a gift box: who sends it, who gets it, and how it starts. */
final case class GiftCard(from: PersonName, to: PersonName, greeting: Greeting) derives Eq, Show
