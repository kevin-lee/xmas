package kevinlee.xmas.three

import kevinlee.xmas.message.{LetterInk, LetterPicture, MessageFont}
import kevinlee.xmas.model.TextDirection
import kevinlee.xmas.three.CanvasPaint.Ctx

/** Measures the hand-written font, for the layout of the message and of the name on the tag. */
final private[three] class HandFont(g: Ctx) {

  /** The width of a text in ems. The browser gives the kerning too. */
  def measure(font: MessageFont)(text: String): Double = {
    g.font = HandFont.Probe.toString + "px " + font.stack
    g.measureText(text).width / HandFont.Probe.toDouble
  }
}

private[three] object HandFont {
  private val Probe: Int = 100
}

/** The picture of one letter, or of the letters that move together. */
private[three] object LetterPaint {

  /** The picture of a letter of the size 1 is this high in the room. */
  val MeshPerFont: Double = LetterPicture.Height.toDouble / LetterPicture.Font.toDouble

  /** `direction` turns a mark such as a bracket in the right way. */
  def letter(text: String, direction: TextDirection, ink: LetterInk, font: MessageFont)(
    g: Ctx,
    w: Double,
    h: Double
  ): Unit = {
    g.clearRect(0.0, 0.0, w, h)
    g.font = LetterPicture.Font.toString + "px " + font.stack
    g.textAlign = "center"
    CanvasPaint.turnText(g, direction)
    g.textBaseline = "middle"
    g.lineJoin = "round"
    // A dark edge keeps the letter readable in front of the lights of the tree.
    g.shadowColor = "rgba(30,8,2,0.95)"
    g.shadowBlur = 14.0
    g.strokeStyle = "rgba(52,18,4,0.9)"
    g.lineWidth = 8.0
    g.strokeText(text, w / 2.0, h / 2.0)
    g.shadowBlur = 0.0
    val gradient = g.createLinearGradient(0.0, h / 2.0 - 50.0, 0.0, h / 2.0 + 44.0)
    gradient.addColorStop(0.0, ink.top)
    gradient.addColorStop(1.0, ink.bottom)
    g.fillStyle = gradient
    g.fillText(text, w / 2.0, h / 2.0)
  }

  /** A soft dark patch. It is behind the message, so that the lights of the tree do not make it hard to read. */
  def patch(g: Ctx, w: Double, h: Double): Unit = {
    val image = g.createImageData(w, h)
    (0 until h.toInt).foreach { y =>
      (0 until w.toInt).foreach { x =>
        val fade = edge(x.toDouble / w) * edge(y.toDouble / h)
        image.data((y * w.toInt + x) * 4 + 3) = (fade * 255.0).toInt
      }
    }
    g.putImageData(image, 0.0, 0.0)
  }

  /** From 0 at the edge of the picture to 1 in its middle half. */
  private def edge(place: Double): Double =
    kevinlee.xmas.message.LetterFlight.smooth((0.5 - math.abs(place - 0.5)) / 0.36)
}
