package kevinlee.xmas.util

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.site.{Site, TrackedPage}

import scala.scalajs.js

/** Tests of [[Browser.sendPageView]] in Node.js. Node.js has no `gtag`, so each test sets a stub on `globalThis` and
  * removes it at the end.
  */
object BrowserSpec extends Properties {

  override def tests: List[Test] = List(
    example("with no gtag, sendPageView does not fail and is done at once", noGtag),
    example("sendPageView sets the address and the title for all events, then sends the page view", pageView),
    example("sendPageView is done only when the Google tag of each ID answered", doneAfterEachTag),
  )

  private val base: String = "https://xmas.kevinly.dev/"

  private val global: js.Dynamic = js.Dynamic.global.globalThis

  def noGtag: Result = {
    val done = js.Array[String]()
    Browser.sendPageView(base, TrackedPage.Gift) { () =>
      val _ = done.push("done")
    }
    Result.all(
      List(
        Result.assert(js.typeOf(global.gtag) === "undefined").log("gtag must stay undefined"),
        done.toList ==== List("done"),
      )
    )
  }

  /** Runs `run` with a stub of `gtag` that gives its arguments to `record`, and with the Measurement IDs of the page. */
  private def withGtag(ids: List[String])(record: js.Function4[js.Any, js.Any, js.Any, js.Any, Unit])(
    run: => Unit
  ): Unit = {
    global.updateDynamic("gtag")(record)
    global.updateDynamic(Site.MeasurementIds)(js.Array(ids*))
    try run
    finally {
      val _ = js.special.delete(global, "gtag")
      val _ = js.special.delete(global, Site.MeasurementIds)
    }
  }

  /** Whether the page view is done after each answer of the Google tag. The first one is before any answer. */
  private def doneAfterAnswers(ids: List[String]): List[Boolean] = {
    val done    = js.Array[String]()
    val answers = js.Array[js.Function0[Any]]()
    val states  = js.Array[Boolean]()
    withGtag(ids) { (command, _, _, callback) =>
      (command: Any, callback: Any) match {
        case ("get", answer: js.Function) =>
          val _ = answers.push(() => answer.call((), "123.456"))
        case _ => ()
      }
    } {
      Browser.sendPageView(base, TrackedPage.Gift) { () =>
        val _ = done.push("done")
      }
      val _ = states.push(done.nonEmpty)
      ids.foreach { _ =>
        if (answers.nonEmpty) { val _ = answers.shift()() }
        else ()
        val _ = states.push(done.nonEmpty)
      }
    }
    states.toList
  }

  def doneAfterEachTag: Result = Result.all(
    List(
      doneAfterAnswers(List("G-A1")) ==== List(false, true),
      doneAfterAnswers(List("G-A1", "G-B2")) ==== List(false, false, true),
      // With no IDs, nobody knows when the Google tag is ready.
      doneAfterAnswers(Nil) ==== List(false),
    )
  )

  def pageView: Result = {
    val calls = js.Array[String]()
    withGtag(List("G-A1")) { (command, first, second, _) =>
      val _ = calls.push(js.JSON.stringify(js.Array(command, first, second)))
    }(Browser.sendPageView(base, TrackedPage.Gift)(() => ()))
    val view  = """{"page_location":"https://xmas.kevinly.dev/gift","page_title":"A gift"}"""
    calls.toList ==== List(
      s"""["set",$view,null]""",
      s"""["event","page_view",$view]""",
      """["get","G-A1","client_id"]""",
    )
  }
}
