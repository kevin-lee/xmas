package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*

/** The colour grade of the picture of the Christmas Living Room, as on film.
  *
  *  - `shadow` is added to the dark parts of the picture. A part can be less than 0.
  *  - `highlight` multiplies the light parts.
  *  - `contrast` is from 0 (no change) to 1 (a full S curve).
  *  - `saturation` is 1 for no change.
  *  - `lift` is the brightness of black, from 0 to 1.
  */
final case class ChristmasGrade(shadow: Tint, highlight: Tint, contrast: Double, saturation: Double, lift: Double)
    derives Eq,
      Show

object ChristmasGrade {

  /** Warm hearth: cold shadows, warm highlights and more contrast. */
  val Hearth: ChristmasGrade =
    ChristmasGrade(Tint(-0.012, 0.004, 0.03), Tint(1.06, 1.0, 0.9), contrast = 0.42, saturation = 1.06, lift = 0.012)

  private def clamp(value: Double): Double = math.max(0.0, math.min(1.0, value))

  private def mix(from: Double, to: Double, amount: Double): Double = from + (to - from) * amount

  private def smoothstep(low: Double, high: Double, value: Double): Double = {
    val t = clamp((value - low) / (high - low))
    t * t * (3.0 - 2.0 * t)
  }

  private def luminance(red: Double, green: Double, blue: Double): Double =
    0.2126 * red + 0.7152 * green + 0.0722 * blue

  /** A colour of the screen after the grade. Each part is from 0 to 1. The last pass of the room does
    * the same steps for each pixel, in the same order.
    */
  def graded(grade: ChristmasGrade, colour: Tint): Tint = {
    val light  = luminance(colour.red, colour.green, colour.blue)
    val dark   = 1.0 - smoothstep(0.0, 0.45, light)
    val bright = smoothstep(0.3, 0.95, light)

    def toned(part: Double, shadow: Double, highlight: Double): Double = {
      val tinted = clamp((part + shadow * dark) * mix(1.0, highlight, bright))
      mix(tinted, tinted * tinted * (3.0 - 2.0 * tinted), grade.contrast)
    }

    val red   = toned(colour.red, grade.shadow.red, grade.highlight.red)
    val green = toned(colour.green, grade.shadow.green, grade.highlight.green)
    val blue  = toned(colour.blue, grade.shadow.blue, grade.highlight.blue)
    val grey  = luminance(red, green, blue)

    def finished(part: Double): Double = clamp(mix(grey, part, grade.saturation) * (1.0 - grade.lift) + grade.lift)

    Tint(finished(red), finished(green), finished(blue))
  }
}

/** The faults of a real lens and of film, which the last pass adds to the picture.
  *
  *  - `vignette` is how much darker the corners are, from 0 to 1.
  *  - `grain` is the strength of the fine noise.
  *  - `fringe` is how far red and blue move apart in the corners, as a part of the picture.
  */
final case class ChristmasLens(vignette: Double, grain: Double, fringe: Double) derives Eq, Show

object ChristmasLens {

  /** The values that Kevin selected in the mock-up of issue 119. */
  val Film: ChristmasLens = ChristmasLens(vignette = 0.5, grain = 0.032, fringe = 0.008)
}
