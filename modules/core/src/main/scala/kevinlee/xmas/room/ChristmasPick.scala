package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*

/** A thing in the room that the visitor can point at and click. */
enum ChristmasPick derives Eq, Show {

  /** The big gift box with the name of the receiver. */
  case Gift

  /** The turntable on the record console. */
  case Turntable

  /** A lamp that the visitor turns on and off. */
  case Lamp(lamp: RoomLamp)
}
