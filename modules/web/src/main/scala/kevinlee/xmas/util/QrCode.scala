package kevinlee.xmas.util

import cats.effect.IO
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The QR code of a link, as a picture. */
object QrCode {

  @js.native
  @JSImport("qrcode-generator", JSImport.Default)
  private object Generator extends js.Object {
    def apply(typeNumber: Int, errorCorrection: String): Code = js.native
  }

  @js.native
  private trait Code extends js.Object {
    def addData(data: String): Unit
    def make(): Unit
    def getModuleCount(): Int
    def isDark(row: Int, column: Int): Boolean
  }

  /** The empty edge that a scanner needs, in modules. */
  private val Quiet: Int = 4

  /** The size of a module in pixels, on the page and in the file. */
  val OnPage: Int = 8
  val InFile: Int = 16

  private val Light: String = "#fffdf6"
  private val Dark: String  = "#4a0a10"

  /** The picture as an address with the data in it. `module` is the size of one module in pixels. */
  def picture(text: String, module: Int): IO[String] = IO {
    // 0 takes the smallest code for the text, and M still reads when 15 % of the code is damaged.
    val code   = Generator(0, "M")
    code.addData(text)
    code.make()
    val count  = code.getModuleCount()
    val size   = (count + Quiet * 2) * module
    // scalafix:off DisableSyntax.asInstanceOf
    val canvas = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
    canvas.width = size
    canvas.height = size
    val g      = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
    // scalafix:on DisableSyntax.asInstanceOf
    g.fillStyle = Light
    g.fillRect(0.0, 0.0, size.toDouble, size.toDouble)
    g.fillStyle = Dark
    for {
      row    <- 0 until count
      column <- 0 until count
      if code.isDark(row, column)
    } g.fillRect(
      ((column + Quiet) * module).toDouble,
      ((row + Quiet) * module).toDouble,
      module.toDouble,
      module.toDouble,
    )
    canvas.toDataURL("image/png")
  }
}
