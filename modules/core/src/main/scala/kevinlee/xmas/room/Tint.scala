package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*

/** A factor for each of the 3 parts of a colour. A value above 1 makes the colour brighter. */
final case class Tint(red: Double, green: Double, blue: Double) derives Eq, Show
