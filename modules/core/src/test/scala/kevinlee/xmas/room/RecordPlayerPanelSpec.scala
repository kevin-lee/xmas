package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*

object RecordPlayerPanelSpec extends Properties {

  override def tests: List[Test] = List(
    example("the player has 3 states with different names, and it starts with no choice of the visitor", states),
    property("with no choice, the player is open only on a wide page", autoOpen),
    property("a click on the turntable shows a hidden player and hides a shown one", toggleFlips),
    property("2 clicks on the turntable give the shown state of the start again", toggleTwice),
    property("after a click the size of the page does not change the player", toggledIsChosen),
  )

  private val genPanel: Gen[RecordPlayerPanel] = Gen.elementUnsafe(RecordPlayerPanel.all)

  def states: Result =
    Result.all(
      List(
        RecordPlayerPanel.all ==== List(RecordPlayerPanel.Auto, RecordPlayerPanel.Open, RecordPlayerPanel.Collapsed),
        RecordPlayerPanel.all.map(_.code) ==== List("auto", "open", "collapsed"),
        RecordPlayerPanel.Default ==== RecordPlayerPanel.Auto,
      )
    )

  def autoOpen: Property =
    Gen.boolean.forAll.map { small =>
      Result.all(
        List(
          RecordPlayerPanel.Auto.isOpen(small) ==== !small,
          RecordPlayerPanel.Open.isOpen(small) ==== true,
          RecordPlayerPanel.Collapsed.isOpen(small) ==== false,
        )
      )
    }

  def toggleFlips: Property =
    for {
      panel <- genPanel.forAll
      small <- Gen.boolean.forAll
    } yield panel.toggled(small).isOpen(small) ==== !panel.isOpen(small)

  def toggleTwice: Property =
    for {
      panel <- genPanel.forAll
      small <- Gen.boolean.forAll
    } yield panel.toggled(small).toggled(small).isOpen(small) ==== panel.isOpen(small)

  def toggledIsChosen: Property =
    for {
      panel <- genPanel.forAll
      small <- Gen.boolean.forAll
      other <- Gen.boolean.forAll
    } yield {
      val toggled = panel.toggled(small)
      toggled.isOpen(other) ==== toggled.isOpen(small)
    }
}
