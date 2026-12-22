package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*

/** How the music player of the Christmas Living Room shows. The player looks like the turntable of
  * the room. It is open, with all its controls, or it is collapsed to a small record button.
  */
enum RecordPlayerPanel derives Eq, Show {

  /** The visitor has not chosen. The player is open on a wide page and collapsed on a small page,
    * such as a phone. The style sheet knows the size of the page.
    */
  case Auto

  /** The visitor opened the player. */
  case Open

  /** The visitor collapsed the player. */
  case Collapsed
}

object RecordPlayerPanel {

  val Default: RecordPlayerPanel = RecordPlayerPanel.Auto

  val all: List[RecordPlayerPanel] = RecordPlayerPanel.values.toList

  extension (panel: RecordPlayerPanel) {

    /** The name of the state in the style sheet. */
    def code: String = panel match {
      case RecordPlayerPanel.Auto => "auto"
      case RecordPlayerPanel.Open => "open"
      case RecordPlayerPanel.Collapsed => "collapsed"
    }

    /** True when the player shows open. `small` is true on a small page, such as a phone. These
      * are the rules of the style sheet.
      */
    def isOpen(small: Boolean): Boolean = panel match {
      case RecordPlayerPanel.Open => true
      case RecordPlayerPanel.Collapsed => false
      case RecordPlayerPanel.Auto => !small
    }

    /** The state after a click on the turntable in the room: an open player collapses, and a
      * collapsed player opens.
      */
    def toggled(small: Boolean): RecordPlayerPanel =
      if (panel.isOpen(small)) RecordPlayerPanel.Collapsed else RecordPlayerPanel.Open
  }
}
