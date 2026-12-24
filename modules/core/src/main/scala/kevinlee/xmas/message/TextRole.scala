package kevinlee.xmas.message

import cats.{Eq, Show}
import cats.derived.*

/** What a text of the message or of the gift tag is about. Its color shows it, see [[RoleColors]]. */
enum TextRole derives Eq, Show {

  /** It has the name of the receiver. */
  case To

  /** It has the name of the sender. */
  case From

  case Plain
}
