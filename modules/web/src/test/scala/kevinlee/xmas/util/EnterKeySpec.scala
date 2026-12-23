package kevinlee.xmas.util

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.util.EnterKey.Action

/** Tests of [[EnterKey.actionOf]] in Node.js, with no page. */
object EnterKeySpec extends Properties {

  override def tests: List[Test] = List(
    example("Enter moves to the next input", moves),
    example("Enter in the last input is for the browser, which submits the form", submits),
    example("Enter that finishes a letter of an input method does not move", composes),
    example("an Enter key that the visitor holds down does not go through the inputs", holds),
    example("an input has a next input only when a name is in it", nextNeedsName),
    example("an input that can stay empty has another next input when no name is in it", nextWhenEmpty),
  )

  private val next: Option[String] = "next".some

  def moves: Result =
    EnterKey.actionOf(composing = false, repeated = false, next) ==== Action.MoveTo("next")

  def submits: Result =
    EnterKey.actionOf(composing = false, repeated = false, none) ==== Action.LeaveToBrowser

  def composes: Result = Result.all(
    for {
      repeated <- List(true, false)
      target   <- List(next, none)
    } yield EnterKey.actionOf(composing = true, repeated, target) ==== Action.LeaveToBrowser
  )

  def nextNeedsName: Result = Result.all(
    List("", "  ", 0x200e.toChar.toString).map(EnterKey.nextOf(next, none, _) ==== none) ++
      List("K", " Kevin ", "케빈").map(EnterKey.nextOf(next, "empty".some, _) ==== next) ++
      List(EnterKey.nextOf(none, none, "dear") ==== none)
  )

  def nextWhenEmpty: Result = Result.all(
    List("", "  ").map(EnterKey.nextOf(next, "empty".some, _) ==== "empty".some)
  )

  def holds: Result = Result.all(
    List(next, none).map(EnterKey.actionOf(composing = false, repeated = true, _) ==== Action.Ignore)
  )
}
