package kevinlee.xmas.util

import cats.effect.IO
import kevinlee.xmas.app.{Capabilities, LinkCopy}
import kevinlee.xmas.model.Motion
import org.scalajs.dom

import scala.concurrent.duration.*
import scala.scalajs.js
import scala.util.Try

/** What the application needs from the browser. */
object Browser {

  /** The address of the site with no `#` part and no query. */
  val base: IO[String] = IO(dom.window.location.origin + dom.window.location.pathname)

  private def matches(query: String): Boolean = Try(dom.window.matchMedia(query).matches).getOrElse(false)

  val capabilities: IO[Capabilities] = IO {
    val webgl = Try {
      val canvas =
        dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas] // scalafix:ok DisableSyntax.asInstanceOf
      Option(canvas.getContext("webgl2")).isDefined
    }.getOrElse(false)
    Capabilities(
      webgl = webgl,
      coarsePointer = matches("(pointer: coarse)"),
      motion = Motion.of(matches("(prefers-reduced-motion: reduce)")),
      canShare = !js.isUndefined(js.Dynamic.global.navigator.share),
    )
  }

  /** True on a small page, such as a phone. `player.css` uses the same query: with no choice of the
    * visitor, the music player is then collapsed.
    */
  val smallPage: IO[Boolean] = IO(matches("(max-width: 760px), (max-height: 560px)"))

  def setTitle(title: String): IO[Unit] = IO { dom.document.title = title }

  /** Waits for an element, up to 5 seconds. */
  def awaitElement(id: String): IO[dom.Element] = {
    def loop(tries: Int): IO[dom.Element] =
      IO(Option(dom.document.getElementById(id))).flatMap {
        case Some(element) => IO.pure(element)
        case None if tries <= 0 => IO.raiseError(new NoSuchElementException("Element #" + id + " did not appear"))
        case None => IO.sleep(50.millis) *> loop(tries - 1)
      }
    loop(100)
  }

  /** Gives the keyboard focus to an element when the page has it. */
  def focus(id: String): IO[Unit] =
    awaitElement(id)
      .flatMap {
        case element: dom.HTMLElement => IO(element.focus())
        case _ => IO.unit
      }
      .handleError(_ => ())

  /** Copies a text. When the browser refuses, this selects the text of the input `inputId`, so that
    * the visitor can copy it by hand.
    */
  def copy(text: String, inputId: String): IO[LinkCopy] =
    IO.fromPromise(IO(dom.window.navigator.clipboard.writeText(text)))
      .as(LinkCopy.Copied)
      .handleErrorWith(_ =>
        awaitElement(inputId).flatMap {
          case input: dom.HTMLInputElement => IO(input.select()).as(LinkCopy.Selected)
          case _ => IO.pure(LinkCopy.Selected)
        }
      )

  /** Opens the share sheet of the device. A visitor who closes it changed their mind, so an error is not a problem. */
  def share(title: String, url: String): IO[Unit] =
    IO.fromPromise(
      IO(
        js.Dynamic
          .global
          .navigator
          .share(js.Dynamic.literal(title = title, url = url))
          .asInstanceOf[js.Promise[js.Any]] // scalafix:ok DisableSyntax.asInstanceOf
      )
    ).void
      .handleError(_ => ())

  def download(name: String, address: String): IO[Unit] = IO {
    val link =
      dom.document.createElement("a").asInstanceOf[dom.HTMLAnchorElement] // scalafix:ok DisableSyntax.asInstanceOf
    link.setAttribute("download", name)
    link.href = address
    link.click()
  }

  // --- stored choices --------------------------------------------------------------------------------

  /** A stored choice. Storage can be off in a browser, and then there is none. */
  def read(key: String): IO[Option[String]] =
    IO(Try(Option(dom.window.localStorage.getItem(key))).toOption.flatten)

  def write(key: String, value: String): IO[Unit] = IO(Try(dom.window.localStorage.setItem(key, value))).void
}
