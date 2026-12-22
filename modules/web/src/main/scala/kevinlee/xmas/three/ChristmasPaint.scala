package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.three.CanvasPaint.{blob, roundRect, speckle, Ctx}

/** The canvas pictures of the room that more than one part uses: wood, floor
  * boards, plaster, field stones, bricks, tartan, knit and wrapping paper. Each function draws one
  * picture with the random numbers and the seeds of the approved design, so the room looks the same.
  */
private[three] object ChristmasPaint {

  private val Tau: Double = 6.283

  private def rgb(red: Double, green: Double, blue: Double): String =
    "rgb(" + math.round(red).toString + "," + math.round(green).toString + "," + math.round(blue).toString + ")"

  /** Wood grain: wavy lines in a dark and a light colour on a base colour. */
  def wood(base: String, dark: String, light: String, seed: Int)(g: Ctx, w: Double, h: Double): Unit = {
    g.fillStyle = base
    g.fillRect(0.0, 0.0, w, h)
    val r = new RoomRandom(seed)
    (0 until 260).foreach { _ =>
      val y         = r.next() * h
      val phase     = r.next() * 6.28
      val amplitude = 1.0 + r.next() * 5.0
      val frequency = 0.004 + r.next() * 0.012
      g.strokeStyle = if (r.next() < 0.55) dark else light
      g.globalAlpha = 0.05 + r.next() * 0.2
      g.lineWidth = 0.5 + r.next() * 2.4
      g.beginPath()
      (0 to (w / 16.0).toInt).foreach { step =>
        val x  = step.toDouble * 16.0
        val yy = y + math.sin(x * frequency + phase) * amplitude
        if (step === 0) g.moveTo(x, yy) else g.lineTo(x, yy)
      }
      g.stroke()
    }
    g.globalAlpha = 1.0
    speckle(g, w, h, 1500, r, 0.06)
  }

  /** Floor boards: 8 boards across the picture, each with its own tone and end joints. */
  def planks(g: Ctx, w: Double, h: Double): Unit = {
    val r     = new RoomRandom(71)
    val count = 8
    val bw    = w / count.toDouble
    (0 until count).foreach { i =>
      val left                   = i.toDouble * bw
      @scala.annotation.tailrec
      def board(y: Double): Unit =
        if (y < h) {
          val len  = 380.0 + r.next() * 520.0
          val tone = 0.82 + r.next() * 0.34
          g.fillStyle = rgb(132.0 * tone, 84.0 * tone, 46.0 * tone)
          g.fillRect(left, y, bw, len)
          (0 until 26).foreach { _ =>
            g.strokeStyle =
              if (r.next() < 0.6) "rgba(52,26,10," + (0.05 + r.next() * 0.16).toString + ")"
              else "rgba(214,160,104," + (0.05 + r.next() * 0.12).toString + ")"
            g.lineWidth = 0.6 + r.next() * 2.0
            val x      = left + r.next() * bw
            val wobble = (r.next() - 0.5) * 9.0
            g.beginPath()
            g.moveTo(x, y)
            g.bezierCurveTo(x + wobble, y + len * 0.3, x - wobble, y + len * 0.7, x + wobble * 0.4, y + len)
            g.stroke()
          }
          g.fillStyle = "rgba(30,14,6,0.7)"
          g.fillRect(left, y + len - 2.0, bw, 3.0)
          board(y + len)
        } else ()
      board(-r.next() * 500.0)
      g.fillStyle = "rgba(30,14,6,0.75)"
      g.fillRect(left - 1.5, 0.0, 3.0, h)
    }
    speckle(g, w, h, 5000, r, 0.05)
  }

  def plaster(g: Ctx, w: Double, h: Double): Unit = {
    val r = new RoomRandom(5)
    g.fillStyle = "#e9dcc4"
    g.fillRect(0.0, 0.0, w, h)
    (0 until 260).foreach { _ =>
      val x      = r.next() * w
      val y      = r.next() * h
      val radius = 20.0 + r.next() * 70.0
      blob(g, x, y, radius, if (r.next() < 0.5) "255,246,226" else "196,176,146", 0.1)
    }
    speckle(g, w, h, 5000, r, 0.035)
  }

  /** One field stone: its left, its top, its width, its height, and 2 random numbers for its tone. */
  final case class Stone(x: Double, y: Double, width: Double, height: Double, tone: Double, warm: Double)

  /** Field stones in rough rows, for a picture of 512 pixels. */
  def stones(seed: Int): List[Stone] = {
    val r                                                                    = new RoomRandom(seed)
    @scala.annotation.tailrec
    def row(x: Double, y: Double, rh: Double, acc: List[Stone]): List[Stone] =
      if (x < 512.0) {
        val sw   = 80.0 + r.next() * 120.0
        val tone = r.next()
        val warm = r.next()
        row(x + sw, y, rh, Stone(x, y, sw, rh, tone, warm) :: acc)
      } else acc
    @scala.annotation.tailrec
    def rows(y: Double, acc: List[Stone]): List[Stone]                       =
      if (y < 512.0) {
        val rh    = 58.0 + r.next() * 44.0
        val start = -r.next() * 90.0
        rows(y + rh, row(start, y, rh, acc))
      } else acc
    rows(0.0, Nil).reverse
  }

  /** The picture of the stones, or the picture of their heights for the bumps of the surface. */
  def stoneWall(all: List[Stone], seed: Int, bump: Boolean)(g: Ctx, w: Double, h: Double): Unit = {
    g.fillStyle = if (bump) "#202020" else "#4a4038"
    g.fillRect(0.0, 0.0, w, h)
    val r = new RoomRandom(seed + 1)
    all.foreach { s =>
      val x      = s.x + 5.0
      val y      = s.y + 5.0
      val sw     = s.width - 10.0
      val sh     = s.height - 10.0
      val radius = 12.0 + s.tone * 12.0
      val tone   = 0.74 + s.tone * 0.4
      val grey   = 150.0 + s.tone * 90.0
      g.fillStyle =
        if (bump) rgb(grey, grey, grey)
        else rgb((150.0 + s.warm * 40.0) * tone, (132.0 + s.warm * 22.0) * tone, (112.0 - s.warm * 8.0) * tone)
      roundRect(g, x, y, sw, sh, radius)
      g.fill()
      if (s.x + s.width > 512.0) {
        roundRect(g, x - 512.0, y, sw, sh, radius)
        g.fill()
      } else ()
      if (!bump)
        (0 until 8).foreach { _ =>
          val bx = s.x + r.next() * s.width
          val by = s.y + r.next() * s.height
          val br = 8.0 + r.next() * 26.0
          blob(g, bx, by, br, if (r.next() < 0.5) "255,240,214" else "60,48,40", 0.14)
        }
      else ()
    }
    if (!bump) speckle(g, w, h, 6000, r, 0.07) else ()
  }

  /** Bricks in rows. `base` is the colour of a brick as red, green and blue from 0 to 255. */
  def bricks(base: (Double, Double, Double), seed: Int)(g: Ctx, w: Double, h: Double): Unit = {
    val r               = new RoomRandom(seed)
    g.fillStyle = "#3a2a22"
    g.fillRect(0.0, 0.0, w, h)
    val bh              = 64.0
    val bw              = 128.0
    val (red, green, b) = base
    (0 until (h / bh).toInt).foreach { row =>
      (-1 to (w / bw).toInt).foreach { col =>
        val x    = col.toDouble * bw + (if (row % 2 === 1) bw / 2.0 else 0.0)
        val tone = 0.75 + r.next() * 0.45
        g.fillStyle = rgb(red * tone, green * tone, b * tone)
        g.fillRect(x + 4.0, row.toDouble * bh + 4.0, bw - 8.0, bh - 8.0)
      }
    }
    speckle(g, w, h, 5000, r, 0.1)
  }

  /** Tartan: bands of 2 colours woven over a base colour, with thin lines. */
  def plaid(
    base: String,
    first: String,
    second: String,
    line: String,
    seed: Int
  )(g: Ctx, w: Double, h: Double): Unit = {
    g.fillStyle = base
    g.fillRect(0.0, 0.0, w, h)
    val bands =
      List((0.0, 44.0, first, 0.55), (84.0, 22.0, second, 0.5), (128.0, 44.0, first, 0.55), (212.0, 22.0, second, 0.5))
    List(false, true).foreach { upright =>
      bands.foreach {
        case (at, size, colour, alpha) =>
          g.fillStyle = colour
          g.globalAlpha = alpha
          if (upright) g.fillRect(at, 0.0, size, h) else g.fillRect(0.0, at, w, size)
      }
      g.globalAlpha = 0.85
      g.fillStyle = line
      List(60.0, 188.0).foreach(at => if (upright) g.fillRect(at, 0.0, 3.0, h) else g.fillRect(0.0, at, w, 3.0))
    }
    g.globalAlpha = 1.0
    val r     = new RoomRandom(seed)
    g.strokeStyle = "rgba(255,255,255,0.05)"
    g.lineWidth = 1.0
    Iterator.iterate(-h)(_ + 4.0).takeWhile(_ < w).foreach { i =>
      g.beginPath()
      g.moveTo(i, 0.0)
      g.lineTo(i + h, h)
      g.stroke()
    }
    speckle(g, w, h, 1200, r, 0.05)
  }

  def knit(g: Ctx, w: Double, h: Double): Unit = {
    g.fillStyle = "#efe6d4"
    g.fillRect(0.0, 0.0, w, h)
    for {
      row <- 0 until (h / 16.0).toInt
      col <- 0 until (w / 16.0).toInt
    } {
      val x = col.toDouble * 16.0
      val y = row.toDouble * 16.0
      g.strokeStyle = "rgba(120,96,70,0.4)"
      g.lineWidth = 2.4
      g.beginPath()
      g.moveTo(x, y)
      g.quadraticCurveTo(x + 8.0, y + 12.0, x + 8.0, y + 16.0)
      g.moveTo(x + 16.0, y)
      g.quadraticCurveTo(x + 8.0, y + 12.0, x + 8.0, y + 16.0)
      g.stroke()
      g.strokeStyle = "rgba(255,255,255,0.6)"
      g.lineWidth = 1.0
      g.beginPath()
      g.moveTo(x + 2.0, y)
      g.quadraticCurveTo(x + 9.0, y + 10.0, x + 9.0, y + 15.0)
      g.stroke()
    }
  }

  /** The patterns of the wrapping papers. */
  enum Paper {
    case Dots
    case Stripes
    case Bars
    case Stars
    case Flakes
    case Trees
    case Kraft

    /** The name of the pattern in the design. The seed of a paper comes from it. */
    def code: String = this match {
      case Paper.Dots => "dots"
      case Paper.Stripes => "stripes"
      case Paper.Bars => "bars"
      case Paper.Stars => "stars"
      case Paper.Flakes => "flakes"
      case Paper.Trees => "trees"
      case Paper.Kraft => "kraft"
    }
  }

  /** A wrapping paper: a pattern in the colour `fg` on the colour `bg`. */
  def paper(kind: Paper, bg: String, fg: String, seed: Int)(g: Ctx, w: Double, h: Double): Unit = {
    val r                                          = new RoomRandom(seed)
    g.fillStyle = bg
    g.fillRect(0.0, 0.0, w, h)
    g.fillStyle = fg
    g.strokeStyle = fg
    def grid(draw: (Double, Double) => Unit): Unit =
      for {
        y <- 0 until 4
        x <- 0 until 4
      } draw(x.toDouble * 64.0 + (if (y % 2 === 1) 32.0 else 0.0) + 16.0, y.toDouble * 64.0 + 32.0)
    kind match {
      case Paper.Dots =>
        for {
          y <- 0 until 8
          x <- 0 until 8
        } {
          g.beginPath()
          g.arc(x.toDouble * 32.0 + (if (y % 2 === 1) 16.0 else 0.0) + 8.0, y.toDouble * 32.0 + 16.0, 5.5, 0.0, Tau)
          g.fill()
        }
      case Paper.Stripes =>
        Iterator.iterate(-h)(_ + 32.0).takeWhile(_ < w).foreach { i =>
          g.beginPath()
          g.moveTo(i, 0.0)
          g.lineTo(i + 12.0, 0.0)
          g.lineTo(i + 12.0 + h, h)
          g.lineTo(i + h, h)
          g.fill()
        }
      case Paper.Bars =>
        Iterator.iterate(0.0)(_ + 32.0).takeWhile(_ < w).foreach(x => g.fillRect(x, 0.0, 12.0, h))
      case Paper.Stars =>
        grid { (cx, cy) =>
          val size = 8.0 + r.next() * 6.0
          g.beginPath()
          (0 until 10).foreach { k =>
            val angle  = k.toDouble * math.Pi / 5.0 - math.Pi / 2.0
            val radius = if (k % 2 === 1) size * 0.42 else size
            g.lineTo(cx + math.cos(angle) * radius, cy + math.sin(angle) * radius)
          }
          g.fill()
        }
      case Paper.Flakes =>
        g.lineWidth = 2.2
        g.lineCap = "round"
        grid { (cx, cy) =>
          val size = 11.0
          (0 until 6).foreach { k =>
            val angle = k.toDouble * math.Pi / 3.0
            g.beginPath()
            g.moveTo(cx, cy)
            g.lineTo(cx + math.cos(angle) * size, cy + math.sin(angle) * size)
            g.stroke()
            val bx    = cx + math.cos(angle) * size * 0.6
            val by    = cy + math.sin(angle) * size * 0.6
            g.beginPath()
            g.moveTo(bx + math.cos(angle + 1.0) * 4.0, by + math.sin(angle + 1.0) * 4.0)
            g.lineTo(bx, by)
            g.lineTo(bx + math.cos(angle - 1.0) * 4.0, by + math.sin(angle - 1.0) * 4.0)
            g.stroke()
          }
        }
      case Paper.Trees =>
        grid { (cx, cy) =>
          g.beginPath()
          g.moveTo(cx, cy - 16.0)
          g.lineTo(cx + 11.0, cy + 10.0)
          g.lineTo(cx - 11.0, cy + 10.0)
          g.fill()
          g.fillRect(cx - 2.0, cy + 10.0, 4.0, 6.0)
        }
      case Paper.Kraft =>
        (0 until 700).foreach { _ =>
          g.globalAlpha = 0.08 + r.next() * 0.12
          val x = r.next() * w
          val y = r.next() * h
          g.fillRect(x, y, 6.0 + r.next() * 20.0, 1.0)
        }
        g.globalAlpha = 1.0
    }
    speckle(g, w, h, 800, r, 0.04)
  }

  /** A soft round light: white in the middle and clear at the edge. */
  def glow(g: Ctx, w: Double, h: Double): Unit = {
    g.clearRect(0.0, 0.0, w, h)
    val half     = w / 2.0
    val gradient = g.createRadialGradient(half, half, 0.0, half, half, half)
    gradient.addColorStop(0.0, "rgba(255,255,255,1)")
    gradient.addColorStop(0.18, "rgba(255,255,255,0.62)")
    gradient.addColorStop(0.45, "rgba(255,255,255,0.16)")
    gradient.addColorStop(1.0, "rgba(255,255,255,0)")
    g.fillStyle = gradient
    g.fillRect(0.0, 0.0, w, h)
  }

  /** One fir sprig: a stem with twigs and needles, drawn from the left (its base) to the right (its tip). */
  def fir(g: Ctx, w: Double, h: Double): Unit = {
    val r      = new RoomRandom(88)
    g.clearRect(0.0, 0.0, w, h)
    g.lineCap = "round"
    val greens = Vector("#17381f", "#1f4a28", "#2a5e30", "#377238", "#4a8742", "#5f9a4e")
    def needles(x0: Double, y0: Double, x1: Double, y1: Double, length: Double, count: Int): Unit = {
      val dx    = x1 - x0
      val dy    = y1 - y0
      val angle = math.atan2(dy, dx)
      (0 until count).foreach { i =>
        val k      = i.toDouble / count.toDouble
        val px     = x0 + dx * k
        val py     = y0 + dy * k
        val side   = if (i % 2 === 1) 1.0 else -1.0
        val na     = angle + side * (0.55 + r.next() * 0.35)
        val l      = length * (0.7 + r.next() * 0.5) * (1.0 - k * 0.35)
        val first  = r.next()
        val second = r.next()
        val index  = (first * second * 6.0).toInt | (if (k > 0.7) 1 else 0)
        g.strokeStyle = greens.lift(index).getOrElse("#5f9a4e")
        g.lineWidth = 2.6 + r.next() * 1.6
        g.beginPath()
        g.moveTo(px, py)
        g.lineTo(px + math.cos(na) * l, py + math.sin(na) * l)
        g.stroke()
      }
    }
    val mid                                                                                       = h / 2.0
    (0 until 15).foreach { i =>
      val k      = i.toDouble / 15.0
      val x      = 14.0 + k * 430.0
      val side   = if (i % 2 === 1) 1.0 else -1.0
      val length = (112.0 - k * 74.0) * (0.85 + r.next() * 0.3)
      val angle  = side * (0.72 + r.next() * 0.25)
      val x1     = x + math.cos(angle) * length
      val y1     = mid + math.sin(angle) * length
      g.strokeStyle = "#3a2a18"
      g.lineWidth = 3.0
      g.beginPath()
      g.moveTo(x, mid)
      g.lineTo(x1, y1)
      g.stroke()
      needles(x, mid, x1, y1, 20.0, math.round(length / 3.2).toInt)
    }
    g.strokeStyle = "#3a2a18"
    g.lineWidth = 5.0
    g.beginPath()
    g.moveTo(4.0, mid)
    g.lineTo(470.0, mid)
    g.stroke()
    needles(4.0, mid, 500.0, mid, 24.0, 150)
  }
}
