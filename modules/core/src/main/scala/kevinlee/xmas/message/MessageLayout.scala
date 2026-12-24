package kevinlee.xmas.message

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*
import kevinlee.xmas.model.{Graphemes, TextDirection}

/** The space for a message. `maxFont` is the largest size of a letter with the scale 1. */
final case class MessageArea(width: Double, height: Double, maxFont: Double) derives Eq, Show

/** One letter of a laid out message, or the letters that [[LetterPieces]] keeps together: its middle, from the middle of the area, and its size. `near` is how much nearer
  * to the visitor it is than the first letter. The pictures of 2 letters can overlap, and at the same distance the one
  * in front would change from frame to frame, so each letter is in front of the letter before it.
  */
final case class PlacedLetter(
  letter: String,
  direction: TextDirection,
  role: TextRole,
  x: Double,
  y: Double,
  size: Double,
  near: Double,
) derives Eq,
      Show

/** The letters in the order of reading, and the size of the text as a whole. */
final case class MessageLayout(letters: List[PlacedLetter], font: Double, width: Double, height: Double)
    derives Eq,
      Show

object MessageLayout {

  /** The height of a row, for letters of the size 1. Devanagari has signs far above and below its letters, so the signs of
    * 2 rows would touch with the normal height.
    */
  private val Lead: Double           = 1.12
  private val DevanagariLead: Double = 1.45

  private val Devanagari: Range = 0x0900 to 0x097f

  /** The height of a row in ems. */
  private def heightOf(row: MessageLine): Double = {
    val isHigh =
      Graphemes.codePoints(row.text).exists(code => Devanagari.contains(code) && Character.isLetter(code))
    row.scale * (if (isHigh) DevanagariLead else Lead)
  }

  /** A letter is this much nearer than the letter before it, in the unit of the area. The graphics card can tell this
    * difference, and the visitor cannot see it.
    */
  private val NearStep: Double = 0.0002

  /** The widths of a row that the layout tries, as parts of the longest line. */
  private val Tries: List[Double] = List(1.0, 0.85, 0.7, 0.6, 0.5, 0.42, 0.35, 0.28, 0.22, 0.17, 0.13)

  /** A layout with more rows must make the letters this much larger, and a layout that breaks a
    * word must make them [[BrokenGain]] times larger.
    */
  private val RowGain: Double    = 1.25
  private val BrokenGain: Double = 2.0

  /** A part of a line that stays together. `joined` is true when a space is before it. */
  final private case class Piece(text: String, joined: Boolean)

  final private case class Attempt(
    rows: List[MessageLine],
    broken: Boolean,
    width: Double,
    height: Double,
    font: Double
  )

  private def pieces(word: Piece, limit: Double, measure: String => Double): List[Piece] =
    if (measure(word.text) <= limit) List(word)
    else
      LetterPieces
        .smallest(word.text)
        .foldLeft(List.empty[String]) {
          case (row :: rows, letter) if measure(row + letter) <= limit => (row + letter) :: rows
          case (rows, letter) => letter :: rows
        }
        .reverse
        .zipWithIndex
        .map { case (text, index) => Piece(text, joined = index === 0 && word.joined) }

  /** The words of a line. A word after a space is `joined` with it, and a word at the start of a part has no space. */
  private def words(line: MessageLine): List[Piece] =
    line
      .parts
      .flatMap(_.split(' ').toList.zipWithIndex.map { case (word, index) => Piece(word, joined = index > 0) })

  /** Breaks a line at its spaces and between its parts, and breaks a word that is longer than a row. `limit` is in ems. */
  private def wrap(line: MessageLine, limit: Double, measure: String => Double): List[String] =
    words(line)
      .flatMap(word => pieces(word, limit, measure))
      .foldLeft(List.empty[String]) {
        case (row :: rows, piece) =>
          val longer = row + (if (piece.joined) " " else "") + piece.text
          if (measure(longer) <= limit) longer :: rows else piece.text :: row :: rows
        case (Nil, piece) => List(piece.text)
      }
      .reverse

  private def attempt(
    lines: List[MessageLine],
    limit: Double,
    measure: String => Double,
    area: MessageArea
  ): Attempt = {
    val rows   = lines.flatMap { line =>
      wrap(line, limit / line.scale, measure).zipWithIndex.map {
        case (text, index) => line.copy(parts = List(text), gap = if (index === 0) line.gap else 0.0)
      }
    }
    val broken = lines.exists(line => words(line).exists(word => measure(word.text) > limit / line.scale))
    val width  = rows.map(row => measure(row.text) * row.scale).maxOption.getOrElse(0.0)
    val height = rows.map(row => row.gap + heightOf(row)).sum
    val font   =
      if (width <= 0.0 || height <= 0.0) area.maxFont
      else math.min(area.maxFont, math.min(area.width / width, area.height / height))
    Attempt(rows, broken, width, height, font)
  }

  private def place(
    row: MessageLine,
    middle: Double,
    width: Double,
    font: Double,
    measure: String => Double
  ): List[PlacedLetter] = {
    val runs  = ReadingOrder.runs(row.text, row.direction).map(run => (run, measure(run.text)))
    val long  = runs.map { case (_, wide) => wide }.sum * row.scale
    val start = row.align match {
      case LineAlign.Left => -width / 2.0
      case LineAlign.Middle => -long / 2.0
      case LineAlign.Right => width / 2.0 - long
    }
    runs.flatMap {
      case (run, wide) =>
        val left  = runs.collect { case (other, width) if other.fromLeft < run.fromLeft => width }.sum
        // The width of the text up to a letter has the kerning in it.
        val texts = LetterPieces.split(run.text)
        val ends  = texts.scanLeft("")(_ + _).map(measure)
        texts.zip(ends.zip(ends.drop(1))).collect {
          case (letter, (from, to)) if letter.trim.nonEmpty =>
            val along = (from + to) / 2.0
            val x     = left + (run.direction match {
              case TextDirection.LeftToRight => along
              case TextDirection.RightToLeft => wide - along
            })
            PlacedLetter(
              letter,
              run.direction,
              row.role,
              (start + x * row.scale) * font,
              middle * font,
              row.scale * font,
              near = 0.0,
            )
        }
    }
  }

  /** The place of each letter of `lines` in `area`. `measure` gives the width of a text in ems. The
    * layout tries several widths of a row and takes the one with the largest letters.
    */
  def of(lines: List[MessageLine], measure: String => Double, area: MessageArea): MessageLayout = {
    val natural = lines.map(line => measure(line.text) * line.scale).maxOption.getOrElse(0.0)
    // The small part keeps the longest line in one row when the width is not exact.
    val best    = Tries.map(part => attempt(lines, natural * part + 1e-9, measure, area)).reduceLeft { (kept, next) =>
      val gain = if (next.broken && !kept.broken) BrokenGain else RowGain
      if (next.font > kept.font * gain) next else kept
    }
    val (_, letters) = best.rows.foldLeft((best.height / 2.0, Vector.empty[PlacedLetter])) {
      case ((top, placed), row) =>
        val half   = heightOf(row) / 2.0
        val middle = top - row.gap - half
        (middle - half, placed ++ place(row, middle, best.width, best.font, measure))
    }
    val stacked = letters.zipWithIndex.map { case (letter, index) => letter.copy(near = index.toDouble * NearStep) }
    MessageLayout(stacked.toList, best.font, best.width * best.font, best.height * best.font)
  }
}
