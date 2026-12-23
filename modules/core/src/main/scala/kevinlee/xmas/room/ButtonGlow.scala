package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*

/** The light of a glowing button at one moment.
  *
  *  - `face` is the brightness of the plate of the button, where its text is. With 1 the plate has
  *    the colour of its picture.
  *  - `halo` is the strength of the light around the button, from 0 to 1. The halo is behind the
  *    plate, so it does not cover the text.
  */
final case class Glow(face: Double, halo: Double) derives Eq, Show

/** How a button glows: the brightness of its plate and the strength of its halo at the low point
  * and at the high point of the pulse, and the factors for the pointer on the button.
  *
  * The plate has a limit, `faceLimit`. Above it, the tone mapping makes the plate almost white and
  * the bloom puts the light of the plate on the dark text. Then the visitor cannot read the text.
  * So the pulse and the pointer change the halo much and the plate only a little.
  */
final case class ButtonGlow(
  faceLow: Double,
  faceHigh: Double,
  haloLow: Double,
  haloHigh: Double,
  pointerFace: Double,
  pointerHalo: Double,
  faceLimit: Double,
)

/** A blink in 4 parts, in seconds: the light is off, then it rises, then it is full, then it fades.
  * The light rises and fades softly (see `BlinkCycle.soft`). Then the blink starts again.
  */
final case class BlinkCycle(off: Double, rise: Double, full: Double, fade: Double)

object BlinkCycle {

  /** The screen shows the light of the name with a gamma of about 2.2: a light of 0.2 shows almost
    * half as bright as the full light. So `soft` raises the place in the rise to this power. Then
    * the brightness on the screen grows evenly through the whole rise.
    */
  val EyePower: Double = 2.2

  /** A change from 0 to 1 that the eye sees as even: the light gets brighter little by little
    * through the whole rise, and it does not jump in the middle.
    */
  def soft(x: Double): Double = {
    val t = math.min(1.0, math.max(0.0, x))
    math.pow(t, EyePower)
  }

  extension (cycle: BlinkCycle) {

    /** The time of 1 blink in seconds. */
    def seconds: Double = cycle.off + cycle.rise + cycle.full + cycle.fade

    /** The level of the light at a time in seconds, from 0 (off) to 1 (full). */
    def level(time: Double): Double = {
      val t = ((time % cycle.seconds) + cycle.seconds) % cycle.seconds
      if (t < cycle.off) 0.0
      else if (t < cycle.off + cycle.rise) BlinkCycle.soft((t - cycle.off) / cycle.rise)
      else if (t < cycle.off + cycle.rise + cycle.full) 1.0
      else BlinkCycle.soft(1.0 - (t - cycle.off - cycle.rise - cycle.full) / cycle.fade)
    }
  }
}

object ButtonGlow {

  /** The place in the pulse for a time in seconds, from 0 to 1. `speed` is in radians in 1 second. */
  def pulse(seconds: Double, speed: Double): Double =
    0.5 + 0.5 * math.sin(seconds * speed)

  /** "Play" on the big label of a tape. Its picture is orange. */
  val Play: ButtonGlow = ButtonGlow(
    faceLow = 0.95,
    faceHigh = 1.2,
    haloLow = 0.3,
    haloHigh = 0.75,
    pointerFace = 1.08,
    pointerHalo = 1.3,
    faceLimit = 1.3,
  )

  /** "Eject" on the video recorder, while a tape plays. Its picture is amber. */
  val Eject: ButtonGlow = ButtonGlow(
    faceLow = 0.7,
    faceHigh = 1.0,
    haloLow = 0.5,
    haloHigh = 0.85,
    pointerFace = 1.1,
    pointerHalo = 1.2,
    faceLimit = 1.1,
  )

  /** "Pause" on the video recorder, while the video plays. It does not pulse. Its picture is green. */
  val DeckPlaying: ButtonGlow = ButtonGlow(
    faceLow = 0.6,
    faceHigh = 0.6,
    haloLow = 0.3,
    haloHigh = 0.3,
    pointerFace = 1.15,
    pointerHalo = 1.4,
    faceLimit = 0.95,
  )

  /** "Play" on the video recorder, while the video is paused. It pulses, so that the eye goes to it. */
  val DeckPaused: ButtonGlow = ButtonGlow(
    faceLow = 0.55,
    faceHigh = 0.85,
    haloLow = 0.3,
    haloHigh = 0.7,
    pointerFace = 1.1,
    pointerHalo = 1.4,
    faceLimit = 0.95,
  )

  /** The volume knob of the television, while a tape plays. The face is the light of the ring
    * around the knob. The knob has no text, so the ring can be bright.
    */
  val Volume: ButtonGlow = ButtonGlow(
    faceLow = 0.35,
    faceHigh = 0.8,
    haloLow = 0.45,
    haloHigh = 0.9,
    pointerFace = 1.25,
    pointerHalo = 1.15,
    faceLimit = 1.0,
  )

  /** The boombox on the bookshelf in the room view: a click on it shows or hides the music player.
    * The face is the warm light that the boombox itself gives, and the halo is the soft light
    * behind it. The boombox is small in the room view, so its small texts do not limit the face.
    */
  val Boombox: ButtonGlow = ButtonGlow(
    faceLow = 0.55,
    faceHigh = 1.0,
    haloLow = 0.65,
    haloHigh = 1.0,
    pointerFace = 1.3,
    pointerHalo = 1.2,
    faceLimit = 1.3,
  )

  /** The name of a box of project tapes in the room view: a subtle warm light behind the black
    * hand-written name on the front of the box, so that the visitor sees that the box opens. The
    * face is the light close to the letters, and the halo is the wider light around them. The name
    * blinks: see `blink`.
    */
  val BoxName: ButtonGlow = ButtonGlow(
    faceLow = 0.2,
    faceHigh = 0.4,
    haloLow = 0.15,
    haloHigh = 0.32,
    pointerFace = 1.5,
    pointerHalo = 1.5,
    faceLimit = 0.65,
  )

  /** The blink of a box name. It takes 4.5 seconds: the light is off for 1.2 seconds, rises in 1.2
    * seconds, is full for 0.9 seconds and fades in 1.2 seconds.
    */
  val BoxNameBlink: BlinkCycle = BlinkCycle(off = 1.2, rise = 1.2, full = 0.9, fade = 1.2)

  /** The time in seconds between the places of 2 next boxes in the blink, so the 5 boxes do not
    * blink together.
    */
  val BoxNameStep: Double = 0.9

  /** The desk lamp in the room view: a click on it turns it on or off, so that the visitor sees
    * that the lamp does something. The face is a faint warm light on the outside of its shade. The
    * halo is a faint warm light inside the shade of a lamp that is off. A lamp that is on has its
    * own light there. Both stay low, so that the shade does not look like a second bulb. At night
    * the room has little other light, so even a small face makes the green shade look orange.
    */
  val Lamp: ButtonGlow = ButtonGlow(
    faceLow = 0.015,
    faceHigh = 0.045,
    haloLow = 0.12,
    haloHigh = 0.3,
    pointerFace = 3.0,
    pointerHalo = 1.8,
    faceLimit = 0.15,
  )

  val all: List[ButtonGlow] = List(Play, Eject, DeckPlaying, DeckPaused, Volume, Boombox, BoxName, Lamp)

  extension (glow: ButtonGlow) {

    /** The light at a place in the pulse. `pulse` is from 0 (the low point) to 1 (the high point).
      * `pointed` is true while the pointer is on the button.
      */
    def at(pulse: Double, pointed: Boolean): Glow = {
      val t    = math.min(1.0, math.max(0.0, pulse))
      val face = (glow.faceLow + (glow.faceHigh - glow.faceLow) * t) * (if (pointed) glow.pointerFace else 1.0)
      val halo = (glow.haloLow + (glow.haloHigh - glow.haloLow) * t) * (if (pointed) glow.pointerHalo else 1.0)
      Glow(math.min(glow.faceLimit, face), math.min(1.0, halo))
    }

    /** The light of a blink: from no light at the low point of the pulse to the light of the high
      * point. While the pointer is on it, it does not blink, and it has the light of the high point.
      */
    def blink(pulse: Double, pointed: Boolean): Glow = {
      val high  = glow.at(1.0, pointed)
      val level = if (pointed) 1.0 else math.min(1.0, math.max(0.0, pulse))
      Glow(high.face * level, high.halo * level)
    }
  }
}
