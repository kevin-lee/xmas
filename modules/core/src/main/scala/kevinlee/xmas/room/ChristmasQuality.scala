package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*

/** How much work the Christmas Living Room gives to the graphics card.
  *
  *  - `moonShadow` and `fireShadow` are the sizes of the shadow maps in pixels. 0 is no shadow.
  *  - `pixelRatio` is the largest ratio of device pixels to CSS pixels.
  *  - `samples` is the number of samples of the picture for smooth edges. 0 is no extra samples.
  *  - `minorLamps` tells if the small lamps of the hall are real lights. The design has 15 point
  *    lights. Without the small lamps the room has 10.
  *  - `heavy` tells if the room has the effects that draw the scene more than one time or that look
  *    at many places for each pixel.
  *  - `flakes` is the part of the snow flakes outside the window that fall, from 0 to 1.
  */
final case class ChristmasQuality(
  moonShadow: Int,
  fireShadow: Int,
  pixelRatio: Double,
  samples: Int,
  minorLamps: MinorLamps,
  heavy: HeavyEffects,
  flakes: Double,
) derives Eq,
      Show

object ChristmasQuality {

  /** The values of the approved design, for a computer. */
  val Desktop: ChristmasQuality = ChristmasQuality(4096, 1024, 2.0, 4, MinorLamps.On, HeavyEffects.On, 1.0)

  /** A phone or a tablet has less memory and a slower graphics card. It gets a third of the snow flakes. */
  val Phone: ChristmasQuality = ChristmasQuality(2048, 0, 1.5, 0, MinorLamps.Off, HeavyEffects.Off, 1.0 / 3.0)

  /** The quality for a device. `coarsePointer` is true for a device whose main pointer is a finger. */
  def of(coarsePointer: Boolean): ChristmasQuality = if (coarsePointer) Phone else Desktop
}

/** The small lamps of the hall and the candles over the mantel. */
enum MinorLamps derives Eq, Show {

  /** The small lamps are real point lights. */
  case On

  /** The small lamps give no light, so that the graphics card has less work. */
  case Off
}

/** The effects that give the graphics card much more work: the contact shadows (ambient occlusion),
  * the mirror picture of the glossy floor, the shadows of the 2 lamps and of the light in the tree,
  * and the moonlight shafts.
  */
enum HeavyEffects derives Eq, Show {

  /** The room has these effects. */
  case On

  /** The room does not have these effects, so that a phone or a tablet keeps its frame rate. */
  case Off
}
