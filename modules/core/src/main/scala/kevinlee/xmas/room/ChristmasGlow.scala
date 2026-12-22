package kevinlee.xmas.room

/** How the turntable and the 2 lamps glow. The glow pulses slowly, so that the visitor sees that a
  * click on the thing does something. It is brighter under the pointer (see [[ButtonGlow]]).
  */
object ChristmasGlow {

  /** The turntable on the record console: a click on it shows or hides the music player. The face
    * is the warm light that the turntable itself gives, and the halo is the soft light around it.
    */
  val Turntable: ButtonGlow = ButtonGlow(
    faceLow = 0.35,
    faceHigh = 0.9,
    haloLow = 0.5,
    haloHigh = 0.95,
    pointerFace = 1.35,
    pointerHalo = 1.2,
    faceLimit = 1.3,
  )

  /** The speed of the pulse of the turntable, in radians in 1 second. */
  val TurntableSpeed: Double = 2.6

  /** A lamp: a click on it turns it on or off. The face is the factor of the light of a shade that
    * is on: it does not pulse, and it is brighter under the pointer. The halo is the faint light
    * of a shade that is off.
    */
  val Lamp: ButtonGlow = ButtonGlow(
    faceLow = 1.0,
    faceHigh = 1.0,
    haloLow = 0.1,
    haloHigh = 0.28,
    pointerFace = 1.3,
    pointerHalo = 1.8,
    faceLimit = 1.3,
  )

  /** The speed of the pulse of a lamp that is off, in radians in 1 second. */
  val LampSpeed: Double = 2.2

  val all: List[ButtonGlow] = List(Turntable, Lamp)
}
