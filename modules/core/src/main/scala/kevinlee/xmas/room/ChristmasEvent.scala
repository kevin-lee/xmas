package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.message.GiftBox

/** What the scene of the room tells the application. */
enum ChristmasEvent derives Eq, Show {

  /** The visitor clicked the gift box. */
  case GiftPressed

  /** All letters are at the end of their way: in the message when the box is open, or in the closed box. */
  case LettersSettled(box: GiftBox)

  /** The visitor clicked the turntable, which shows or hides the music player. */
  case TurntablePressed

  /** The visitor clicked a lamp, which turns it on or off. */
  case LampPressed(lamp: RoomLamp)
}
