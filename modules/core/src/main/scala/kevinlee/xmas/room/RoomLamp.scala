package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.Motion

/** A lamp of the Christmas Living Room that the visitor turns on and off with a click on it. */
enum RoomLamp derives Eq, Show {

  /** The floor lamp next to the bookcase. */
  case Floor

  /** The lamp on the small table next to the sofa. */
  case Table
}

object RoomLamp {

  val all: List[RoomLamp] = RoomLamp.values.toList

  extension (lamp: RoomLamp) {

    /** The name of the lamp in an id and in a storage key. */
    def code: String = lamp match {
      case RoomLamp.Floor => "floor-lamp"
      case RoomLamp.Table => "table-lamp"
    }
  }
}

/** The switches of the 2 lamps. A switch is on or off, as the switch of the desk lamp of the Retro
  * Room, so it has the same type.
  */
final case class RoomLamps(floor: DeskLamp, table: DeskLamp) derives Eq, Show

object RoomLamps {

  /** The 2 lamps are on, as in the design. */
  val Default: RoomLamps = RoomLamps(DeskLamp.Default, DeskLamp.Default)

  extension (lamps: RoomLamps) {

    def of(lamp: RoomLamp): DeskLamp = lamp match {
      case RoomLamp.Floor => lamps.floor
      case RoomLamp.Table => lamps.table
    }

    def withLamp(lamp: RoomLamp, switch: DeskLamp): RoomLamps = lamp match {
      case RoomLamp.Floor => lamps.copy(floor = switch)
      case RoomLamp.Table => lamps.copy(table = switch)
    }

    /** A click on a lamp: a lamp that is on turns off, and a lamp that is off turns on. The other
      * lamp does not change.
      */
    def toggled(lamp: RoomLamp): RoomLamps = lamps.withLamp(lamp, lamps.of(lamp).toggled)
  }
}

/** The level of the light of each lamp, from 0 (off) to 1 (on). The level moves to the switch of
  * the lamp in `DeskLamp.FadeSec` seconds.
  */
final case class LampLevels(floor: Double, table: Double) derives Eq, Show

object LampLevels {

  /** The levels of lamps that are at the state of their switches. */
  def of(lamps: RoomLamps): LampLevels = LampLevels(lamps.floor.level, lamps.table.level)

  extension (levels: LampLevels) {

    def of(lamp: RoomLamp): Double = lamp match {
      case RoomLamp.Floor => levels.floor
      case RoomLamp.Table => levels.table
    }

    /** The levels after `dt` seconds of a fade toward the switches. With reduced motion the levels
      * are the levels of the switches at once.
      */
    def stepped(lamps: RoomLamps, dt: Double, motion: Motion): LampLevels =
      LampLevels(
        DeskLamp.step(levels.floor, lamps.floor, dt, motion),
        DeskLamp.step(levels.table, lamps.table, dt, motion),
      )
  }
}

/** The light of the shade of a lamp. */
object LampShade {

  /** The glow of the shade of a lamp that is on, at night. */
  val Lit: Double = 1.5

  /** The glow of a shade.
    *
    *  - `lookLamp` is the factor of the lamps of the look of the room (`ChristmasLook.lamp`).
    *  - `level` is the level of the lamp, from 0 (off) to 1 (on).
    *  - `glow.face` is the factor for a shade that is on: it is brighter under the pointer.
    *  - `glow.halo` is the faint light of a shade that is off, so that the visitor sees that a
    *    click on the lamp does something.
    */
  def emissive(lookLamp: Double, level: Double, glow: Glow): Double = {
    val lit = math.max(0.0, math.min(1.0, level))
    Lit * lookLamp * lit * glow.face + glow.halo * (1.0 - lit)
  }
}
