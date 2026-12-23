package kevinlee.xmas.util

import cats.effect.IO
import cats.syntax.all.*
import kevinlee.xmas.message.{HanFont, MessageFont}

import scala.scalajs.js

/** Loads the style sheets of the large fonts, when a message needs them. The style sheets only tell the browser where the
  * parts of the fonts are, and the browser then loads the parts for the characters on the page.
  */
object FontService {

  // Vite makes a file of each of these style sheets. A second `import` of a file does not wait until the first one is
  // done, so there is 1 promise for each file, and everybody waits for it.
  private lazy val klee: js.Promise[js.Any]   = js.`import`[js.Any]("/static/styles/font-klee.css")
  private lazy val wenkai: js.Promise[js.Any] = js.`import`[js.Any]("/static/styles/font-wenkai.css")

  private def sheet(han: HanFont): js.Promise[js.Any] = han match {
    case HanFont.Japanese => klee
    case HanFont.Traditional | HanFont.Simplified => wenkai
  }

  /** With no network, the message shows in a font of the device. */
  def load(font: MessageFont): IO[Unit] =
    font.han.traverse_(han => IO.fromPromise(IO(sheet(han))).void).handleError(_ => ())
}
