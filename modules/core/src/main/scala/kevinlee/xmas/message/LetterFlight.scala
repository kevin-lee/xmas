package kevinlee.xmas.message

import cats.{Eq, Show}
import cats.derived.*

/** The gift box is closed, or the visitor opened it. */
enum GiftBox derives Eq, Show {
  case Closed
  case Open
}

object GiftBox {

  extension (box: GiftBox) {

    def toggled: GiftBox = box match {
      case GiftBox.Closed => GiftBox.Open
      case GiftBox.Open => GiftBox.Closed
    }

    def isOpen: Boolean = box match {
      case GiftBox.Closed => false
      case GiftBox.Open => true
    }
  }
}

/** Where a letter is on its way. `out` goes from 0 (in the box) to 1 (it floats in the room), and
  * `settle` goes from 0 (it floats) to 1 (it is in the message).
  */
final case class LetterStage(out: Double, settle: Double) derives Eq, Show

/** The place of a floating letter in the picture: `x` and `y` from -1 to 1, and `near` from -1 (far) to 1 (near). */
final case class FloatPlace(x: Double, y: Double, near: Double) derives Eq, Show

/** The way of the letters from the box to the message.
  *
  * One clock runs from 0 (the box is closed) to [[LetterFlight.Duration]] (the message is
  * complete). A click on the open box runs the same clock back, so a click in the middle of the way
  * turns the letters round.
  */
object LetterFlight {

  /** The lid is open after this time in seconds. */
  val LidSeconds: Double = 0.9

  /** The first letter leaves the box, the last one leaves this much later, and each needs this time. */
  val OutStart: Double   = 0.65
  val OutSpread: Double  = 1.1
  val OutSeconds: Double = 1.5

  /** The first letter goes to its place, the last one goes this much later, and each needs this time. */
  val SettleStart: Double   = 3.6
  val SettleSpread: Double  = 1.7
  val SettleSeconds: Double = 1.4

  val Duration: Double = SettleStart + SettleSpread + SettleSeconds

  /** The way back is this much faster. */
  val BackSpeed: Double = 2.0

  def smooth(value: Double): Double = {
    val k = math.max(0.0, math.min(1.0, value))
    k * k * (3.0 - 2.0 * k)
  }

  /** How far the lid is open, from 0 to 1. */
  def lid(clock: Double): Double = smooth(clock / LidSeconds)

  /** How complete the message is as a whole, from 0 to 1. */
  def message(clock: Double): Double = smooth((clock - SettleStart) / (Duration - SettleStart))

  /** The stage of letter `index` of `count`. `chance` is a number from 0 to 1 of this letter: the
    * letters leave the box in a mixed order, and they settle in the order of reading.
    */
  def stage(index: Int, count: Int, chance: Double, clock: Double): LetterStage = {
    val order = index.toDouble / math.max(1, count - 1).toDouble
    LetterStage(
      out = smooth((clock - OutStart - chance * OutSpread) / OutSeconds),
      settle = smooth((clock - SettleStart - order * SettleSpread) / SettleSeconds),
    )
  }

  /** The clock `seconds` later. With reduced motion it is at its end at once. */
  def stepped(clock: Double, box: GiftBox, seconds: Double, still: Boolean): Double = {
    val time = math.max(0.0, seconds)
    box match {
      case GiftBox.Open => if (still) Duration else math.min(Duration, clock + time)
      case GiftBox.Closed => if (still) 0.0 else math.max(0.0, clock - time * BackSpeed)
    }
  }

  /** The place of a floating letter: the letters swirl round the middle of the picture. `chanceA`
    * and `chanceB` are 2 numbers from 0 to 1 of this letter.
    */
  def swirl(index: Int, count: Int, chanceA: Double, chanceB: Double, clock: Double): FloatPlace = {
    val order  = index.toDouble / math.max(1, count - 1).toDouble
    val angle  = chanceA * math.Pi * 2.0 + clock * (1.5 - chanceB * 0.5)
    val radius = 0.4 + chanceB * 0.55
    FloatPlace(
      math.cos(angle) * radius,
      (order - 0.5) * -1.3 + 0.16 * math.sin(clock * 1.6 + chanceA * 12.0),
      math.sin(angle) * radius,
    )
  }
}
