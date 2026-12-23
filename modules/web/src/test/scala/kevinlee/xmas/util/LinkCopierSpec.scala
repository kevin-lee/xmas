package kevinlee.xmas.util

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.app.LinkCopy

import scala.scalajs.js

/** Tests of [[LinkCopier.copy]] in Node.js. The promises are stubs that answer at once. */
object LinkCopierSpec extends Properties {

  override def tests: List[Test] = List(
    example("both ways to copy start during the click", bothStart),
    example("the link is copied when one of the 2 ways works", oneWorks),
    example("the link is only selected when both ways fail", bothFail),
  )

  private def answers(accepts: Boolean): js.Promise[Unit] = {
    val answer: js.Function2[js.Function1[Unit, Unit], js.Function1[Any, Unit], Unit] =
      (copied, refused) => if (accepts) copied(()) else refused("NotAllowedError")
    js.Dynamic.literal(`then` = answer).asInstanceOf[js.Promise[Unit]] // scalafix:ok DisableSyntax.asInstanceOf
  }

  /** What ran before the click event was over, and the results. */
  private def run(modern: Option[() => js.Promise[Unit]], older: () => Boolean): (List[String], List[LinkCopy]) = {
    val steps   = js.Array[String]()
    val results = js.Array[LinkCopy]()
    LinkCopier.copy(
      modern.map { start => () =>
        val _ = steps.push("clipboard")
        start()
      },
      () => {
        val _ = steps.push("older")
        older()
      },
    ) { result =>
      val _ = results.push(result)
    }
    (steps.toList, results.toList)
  }

  private val accepts: Option[() => js.Promise[Unit]] = (() => answers(accepts = true)).some
  private val refuses: Option[() => js.Promise[Unit]] = (() => answers(accepts = false)).some
  private val broken: Option[() => js.Promise[Unit]]  = (() => sys.error("no clipboard")).some

  def bothStart: Result = Result.all(
    List(accepts, refuses, broken).map(modern => run(modern, () => true)._1 ==== List("older", "clipboard"))
  )

  def oneWorks: Result = Result.all(
    (run(accepts, () => false)._2 ==== List(LinkCopy.Copied)) ::
      List(accepts, refuses, broken, none).map(modern => run(modern, () => true)._2 ==== List(LinkCopy.Copied))
  )

  def bothFail: Result = Result.all(
    List(refuses, broken, none).map(modern =>
      run(modern, () => sys.error("not allowed"))._2 ==== List(LinkCopy.Selected)
    ) ++ List(run(refuses, () => false)._2 ==== List(LinkCopy.Selected))
  )
}
