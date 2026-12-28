package kevinlee.xmas.view

import hedgehog.*
import hedgehog.runner.*
import tyrian.Event

/** Tests of the attributes of a link that opens a new tab. */
object NewTabLinkSpec extends Properties {

  override def tests: List[Test] = List(
    example("the link has the address and opens a new tab", attributes),
    example("the link has no handler for the click, so the browser follows it", noHandler),
  )

  private val address: String = "https://www.scala-lang.org"

  // Tyrian follows a link with no `target` itself, so the link must have one.
  def attributes: Result =
    NewTabLink.to(address).map(_.toString).filter(_.nonEmpty) ====
      List(s"""href="$address"""", """target="_blank"""", """rel="noopener noreferrer"""")

  def noHandler: Result =
    NewTabLink.to(address).collect { case Event(name, _, _, _, _) => name } ==== Nil
}
