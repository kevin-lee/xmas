package kevinlee.xmas.message

import cats.derived.*
import cats.syntax.all.*
import cats.{Eq, Show}
import kevinlee.xmas.model.{Graphemes, LetterDirection, TextDirection}

/** A part of a line with 1 direction. `fromLeft` is its place in the line: the run with 0 is the first one from the left. */
final case class TextRun(text: String, direction: TextDirection, fromLeft: Int) derives Eq, Show

/** The places of the parts of a line that has letters of 2 directions, for example an Arabic greeting with the name `Emma`.
  *
  * These are the rules of Unicode (UAX 9) that the browser uses for normal text, without the hidden marks that change the
  * direction, because no name and no message has them. The names of the rules (W1 to L2) are the names in UAX 9.
  */
object ReadingOrder {

  import LetterDirection.*

  private val Brackets: Map[String, String] =
    Map("(" -> ")", "[" -> "]", "{" -> "}", "（" -> "）", "［" -> "］", "｛" -> "｝") ++
      Map("「" -> "」", "『" -> "』", "【" -> "】", "〈" -> "〉", "《" -> "》", "〔" -> "〕")

  private def letterOf(direction: TextDirection): LetterDirection = direction match {
    case TextDirection.LeftToRight => LeftToRight
    case TextDirection.RightToLeft => RightToLeft
  }

  /** The direction that a character gives to the marks next to it. A number counts as text from right to left. */
  private def strong(kind: LetterDirection): Option[LetterDirection] = kind match {
    case LeftToRight => LeftToRight.some
    case RightToLeft | Arabic | Digit | ArabicDigit => RightToLeft.some
    case Sign | Unit | Separator | Neutral => none[LetterDirection]
  }

  /** Changes each digit with the last letter before it. */
  private def afterLetter(kinds: Vector[LetterDirection], base: LetterDirection)(
    change: LetterDirection => LetterDirection
  ): Vector[LetterDirection] =
    kinds
      .mapAccumulate(base) {
        case (last, Digit) => (last, change(last))
        case (_, kind @ (LeftToRight | RightToLeft | Arabic)) => (kind, kind)
        case (last, kind) => (last, kind)
      }

  extension (kinds: Vector[LetterDirection]) {
    private def mapAccumulate(
      start: LetterDirection
    )(f: (LetterDirection, LetterDirection) => (LetterDirection, LetterDirection)): Vector[LetterDirection] = {
      val (_, changed) = kinds
        .foldLeft((start, Vector.empty[LetterDirection])) {
          case ((state, done), kind) =>
            val (next, out) = f(state, kind)
            (next, done :+ out)
        }
      changed
    }
  }

  /** A mark such as `%` after a number is a part of it. */
  private def withUnits(kinds: Vector[LetterDirection]): Vector[LetterDirection] =
    kinds.mapAccumulate(Neutral) {
      case (Digit, Unit) => (Digit, Digit)
      case (_, kind) => (kind, kind)
    }

  /** The rules W2 to W7: what is a part of a number, and what is only a mark. */
  private def numbers(kinds: Vector[LetterDirection], base: LetterDirection): Vector[LetterDirection] = {
    val arabic    = afterLetter(kinds, base)(last => if (last === Arabic) ArabicDigit else Digit)
    val separated = arabic.zipWithIndex.map {
      case (kind @ (Sign | Separator), index) =>
        (arabic.lift(index - 1), arabic.lift(index + 1)) match {
          case (Some(Digit), Some(Digit)) => Digit
          case (Some(ArabicDigit), Some(ArabicDigit)) if kind === Separator => ArabicDigit
          case _ => kind
        }
      case (kind, _) => kind
    }
    val units     = withUnits(withUnits(separated).reverse).reverse
    val letters   = units.map {
      case Arabic => RightToLeft
      case Sign | Unit | Separator => Neutral
      case kind => kind
    }
    afterLetter(letters, base)(last => if (last === LeftToRight) LeftToRight else Digit)
  }

  /** The places of the brackets that belong together, in the order of the first one. */
  private def pairs(texts: Vector[String], kinds: Vector[LetterDirection]): List[(Int, Int)] = {
    val (_, found) = texts
      .zip(kinds)
      .zipWithIndex
      .foldLeft((List.empty[(String, Int)], List.empty[(Int, Int)])) {
        case ((open, done), ((text, Neutral), index)) =>
          Brackets.get(text) match {
            case Some(close) => ((close, index) :: open, done)
            case None =>
              open.dropWhile { case (close, _) => close =!= text } match {
                case (_, start) :: rest => (rest, (start, index) :: done)
                case Nil => (open, done)
              }
          }
        case (state, _) => state
      }
    found.sorted
  }

  /** The rule N0: 2 brackets have the same direction. */
  private def withBrackets(
    texts: Vector[String],
    kinds: Vector[LetterDirection],
    base: LetterDirection,
  ): Vector[LetterDirection] =
    pairs(texts, kinds).foldLeft(kinds) {
      case (now, (start, end)) =>
        val inside = now.slice(start + 1, end).flatMap(strong)
        val before = now.take(start).reverseIterator.flatMap(strong).nextOption().getOrElse(base)
        if (inside.isEmpty) now
        else {
          val kind = if (inside.contains(base)) base else if (inside.contains(before)) before else base
          now.updated(start, kind).updated(end, kind)
        }
    }

  /** The rules N1 and N2: a mark between 2 letters of the same direction has this direction, and the others have the
    * direction of the line.
    */
  private def withMarks(kinds: Vector[LetterDirection], base: LetterDirection): Vector[LetterDirection] = {
    def nearest(from: Vector[LetterDirection]): Vector[LetterDirection] =
      from.scanLeft(base)((last, kind) => strong(kind).getOrElse(last)).init
    val before                                                          = nearest(kinds)
    val after                                                           = nearest(kinds.reverse).reverse
    kinds.lazyZip(before).lazyZip(after).toVector.map {
      case (Neutral, one, other) => if (one === other) one else base
      case (kind, _, _) => kind
    }
  }

  /** The characters of a line with their levels: an even level goes from left to right, and an odd one from right to left. */
  private[message] def levels(text: String, direction: TextDirection): List[(String, Int)] = {
    val texts = Graphemes.split(text).toVector
    val base  = letterOf(direction)
    val known = numbers(texts.map(part => LetterDirection.of(part.codePointAt(0))), base)
    val kinds = withMarks(withBrackets(texts, known, base), base)
    texts
      .zip(kinds.map { kind =>
        direction match {
          case TextDirection.LeftToRight =>
            if (kind === LeftToRight) 0 else if (kind === RightToLeft) 1 else 2
          case TextDirection.RightToLeft => if (kind === RightToLeft) 1 else 2
        }
      })
      .toList
  }

  /** The rule L2: turns each part with at least the level `level` round. */
  private def turned(runs: List[(Int, Int)], level: Int): List[(Int, Int)] = runs match {
    case Nil => Nil
    case (first @ (_, now)) :: rest if now < level => first :: turned(rest, level)
    case _ =>
      val (high, rest) = runs.span { case (_, now) => now >= level }
      high.reverse ++ turned(rest, level)
  }

  /** The parts of a line in the order of reading. `direction` is the direction of the line. */
  def runs(text: String, direction: TextDirection): List[TextRun] = {
    val parts  = levels(text, direction)
      .foldLeft(List.empty[(String, Int)]) {
        case ((run, level) :: done, (letter, next)) if level === next => (run + letter, level) :: done
        case (done, letter) => letter :: done
      }
      .reverse
    val places = List(2, 1).foldLeft(parts.zipWithIndex.map { case ((_, level), index) => (index, level) })(turned)
    val byRun  = places.map { case (index, _) => index }.zipWithIndex.toMap
    parts.zipWithIndex.map {
      case ((run, level), index) =>
        TextRun(
          run,
          if (level % 2 === 0) TextDirection.LeftToRight else TextDirection.RightToLeft,
          byRun.getOrElse(index, index),
        )
    }
  }
}
