package kevinlee.xmas.util

import hedgehog.*
import hedgehog.runner.*

object VisibleHeightSpec extends Properties {

  override def tests: List[Test] = List(
    example("the style sheet gets the height, but not while the visitor zooms in", values)
  )

  def values: Result =
    List(VisibleHeight.valueOf(431.6, 1.0), VisibleHeight.valueOf(400.0, 2.0)) ==== List("432px", "")
}
