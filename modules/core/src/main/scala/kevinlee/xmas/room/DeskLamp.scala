package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*
import kevinlee.xmas.model.Motion

/** A lamp of the room is on or off. The visitor turns it on and off with a click on it. */
enum DeskLamp derives Eq, Show {
  case On
  case Off
}

object DeskLamp {

  val Default: DeskLamp = DeskLamp.On

  /** The lamp goes from off to on, or from on to off, in this number of seconds. */
  val FadeSec: Double = 0.3

  def parse(code: String): Option[DeskLamp] = code match {
    case "on" => DeskLamp.On.some
    case "off" => DeskLamp.Off.some
    case _ => none[DeskLamp]
  }

  /** The level of the light after `dt` seconds of a fade toward the state of `lamp`. The level
    * changes by `dt / FadeSec` at most, and it does not go past the level of the state. With reduced
    * motion the level is the level of the state at once.
    */
  def step(level: Double, lamp: DeskLamp, dt: Double, motion: Motion): Double = {
    val target = lamp.level
    if (motion.isReduced) target
    else {
      val change = math.max(0.0, dt) / FadeSec
      if (level < target) math.min(target, level + change) else math.max(target, level - change)
    }
  }

  extension (lamp: DeskLamp) {

    def code: String = lamp match {
      case DeskLamp.On => "on"
      case DeskLamp.Off => "off"
    }

    def toggled: DeskLamp = lamp match {
      case DeskLamp.On => DeskLamp.Off
      case DeskLamp.Off => DeskLamp.On
    }

    /** The level of the light of the lamp: 1 when it is on, and 0 when it is off. */
    def level: Double = lamp match {
      case DeskLamp.On => 1.0
      case DeskLamp.Off => 0.0
    }
  }
}
