package kevinlee.xmas.util

import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import kevinlee.xmas.app.Capabilities
import kevinlee.xmas.music.VolumeControl
import kevinlee.xmas.site.{Site, TrackedPage}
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
      canShare = !js.isUndefined(js.Dynamic.global.navigator.share),
      volume = VolumeControl.of(dom.window.navigator.userAgent, touchPoints),
    )
  }

  /** The number of fingers that the screen can follow. It is 0 with no touch screen. */
  private def touchPoints: Int =
    (js.Dynamic.global.navigator.maxTouchPoints: Any) match {
      case count: Int => count
      case _ => 0
    }

  /** True on a small page, such as a phone. `player.css` uses the same query: with no choice of the
    * visitor, the music player is then collapsed.
    */
  val smallPage: IO[Boolean] = IO(matches("(max-width: 760px), (max-height: 560px)"))

  /** Fades the loading screen out. `index.html` has it outside the element of the application, so its animation runs
    * from the first moment of the page and does not start again when the application draws its first page.
    */
  val endLoading: IO[Unit] = IO {
    Option(dom.document.getElementById(Site.LoadingId)).foreach(_.classList.add("gone"))
  }

  def setTitle(title: String): IO[Unit] = IO { dom.document.title = title }

  /** Sends a page view to Google Analytics. `index.html` defines `gtag` only when the site is built with Measurement
    * IDs, so with no `gtag` this does nothing.
    *
    * It ends when the Google tag of each ID is ready. When something blocks a Google tag, it never ends.
    */
  def trackPageView(base: String, page: TrackedPage): IO[Unit] =
    IO.async_(done => sendPageView(base, page)(() => done(().asRight)))

  /** The work of [[trackPageView]], with no `IO`, so that a test can run it. It calls `done` at the end. */
  private[util] def sendPageView(base: String, page: TrackedPage)(done: () => Unit): Unit = {
    val gtag = js.Dynamic.global.globalThis.gtag
    if (js.typeOf(gtag) === "function") {
      val view = js.Dynamic.literal(page_location = page.address(base), page_title = page.title)
      // The Google tag also sends events by itself, for example a scroll. With `set`, they do not have the real address.
      val _    = gtag("set", view)
      val _    = gtag("event", "page_view", view)
      NonEmptyList.fromList(measurementIds).foreach(whenReady(_)(done))
    } else done()
  }

  private def measurementIds: List[String] =
    (js.Dynamic.global.globalThis.selectDynamic(Site.MeasurementIds): Any) match {
      case ids: js.Array[?] => ids.toList.map(_.toString)
      case _ => Nil
    }

  /** Calls `done` after the Google tag of each ID started. Each ID has its own script, and each script sends the title of
    * the browser tab when it starts. The `event_callback` of an event does not wait for the script of the second ID, but
    * the answer to `get` does.
    */
  private def whenReady(ids: NonEmptyList[String])(done: () => Unit): Unit = {
    val next: js.Function1[js.Any, Unit] = _ => NonEmptyList.fromList(ids.tail).fold(done())(whenReady(_)(done))
    val _                                = js.Dynamic.global.globalThis.gtag("get", ids.head, "client_id", next)
  }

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

  /** Shows a `<dialog>` as a modal dialog. The browser then keeps the focus in it, and closes it on Escape. */
  def showDialog(id: String): IO[Unit] =
    awaitElement(id)
      .flatMap {
        case dialog: dom.HTMLDialogElement => IO(if (!dialog.open) dialog.showModal() else ())
        case _ => IO.unit
      }
      .handleError(_ => ())

  private val nextFrame: IO[Unit] = IO.async_ { done =>
    val _ = dom.window.requestAnimationFrame(_ => done(().asRight))
  }

  /** [[focus]] for an element that the last change of the page adds or replaces. */
  def focusWhenDrawn(id: String): IO[Unit] = nextFrame *> nextFrame *> focus(id)

  /** Scrolls the list of an element until the element is in view. The application draws the page in a frame of the
    * browser, so this waits for the page with the last change.
    */
  def scrollTo(id: String): IO[Unit] =
    nextFrame *> nextFrame *> IO {
      Option(dom.document.getElementById(id)).foreach { element =>
        // The types of the browser do not have the options of this function.
        element
          .asInstanceOf[js.Dynamic] // scalafix:ok DisableSyntax.asInstanceOf
          .scrollIntoView(js.Dynamic.literal(block = "nearest"))
      }
    }

  /** Closes a `<dialog>`. The browser then sends the event `close`, as it does after Escape. */
  def hideDialog(id: String): IO[Unit] = IO {
    dom.document.getElementById(id) match {
      case dialog: dom.HTMLDialogElement => dialog.close()
      case _ => ()
    }
  }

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
