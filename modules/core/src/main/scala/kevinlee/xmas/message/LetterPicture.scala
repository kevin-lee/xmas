package kevinlee.xmas.message

/** The size of the picture of a letter, in pixels. */
object LetterPicture {

  /** The height of each picture, and the width of the picture of a normal letter. */
  val Height: Int = 256

  /** The size of the letter on the picture. */
  val Font: Int = 112

  /** The space on each side for the dark edge, and for the parts of a letter outside of its width. */
  private val Side: Int = 64

  /** The width of the picture of a letter, or of joined letters, that are `ems` wide. */
  def width(ems: Double): Int = math.max(Height, math.ceil(ems * Font.toDouble).toInt + Side * 2)
}
