package kevinlee.xmas.util

import cats.effect.IO
import cats.syntax.all.*
import kevinlee.xmas.room.{DeskLamp, RoomLamp, RoomLamps}

/** Keeps the switches of the 2 lamps, so that they stay the same when the visitor comes back. */
object LampService {

  private def key(lamp: RoomLamp): String = "xmas." + lamp.code

  /** The stored switches. A lamp with no stored switch is on. */
  val load: IO[RoomLamps] =
    RoomLamp
      .all
      .traverse(lamp => Browser.read(key(lamp)).map(stored => lamp -> stored.flatMap(DeskLamp.parse)))
      .map(_.foldLeft(RoomLamps.Default) {
        case (lamps, (lamp, stored)) => stored.fold(lamps)(lamps.withLamp(lamp, _))
      })

  def store(lamp: RoomLamp, switch: DeskLamp): IO[Unit] = Browser.write(key(lamp), switch.code)
}
