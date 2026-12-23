package kevinlee.xmas.util

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.util.ListKeys.Action

/** Tests of [[ListKeys.actionOf]] in Node.js, with no page. */
object ListKeysSpec extends Properties {

  override def tests: List[Test] = List(
    example("the up and down keys move the mark, also while the visitor holds them down", moves),
    example("Enter chooses, but not while the visitor holds it down", chooses),
    example("the keys of an input method are not for the list", composes),
    example("the other keys are for the browser", others),
  )

  private def plain(key: String, repeated: Boolean): Action = ListKeys.actionOf(key, composing = false, repeated)

  def moves: Result = Result.all(
    List(true, false).flatMap(repeated =>
      List(plain("ArrowDown", repeated) ==== Action.Move(1), plain("ArrowUp", repeated) ==== Action.Move(-1))
    )
  )

  def chooses: Result = Result.all(
    List(
      plain("Enter", repeated = false) ==== Action.Choose,
      plain("Enter", repeated = true) ==== Action.Ignore,
    )
  )

  def composes: Result =
    List("Enter", "ArrowDown", "ArrowUp", "Process").map(ListKeys.actionOf(_, composing = true, repeated = false)) ====
      List.fill(4)(Action.LeaveToBrowser)

  def others: Result =
    List("a", "Escape", "Tab", "ArrowLeft", "ArrowRight", "Home", "End", " ")
      .map(plain(_, repeated = false))
      .distinct ====
      List(Action.LeaveToBrowser)
}
