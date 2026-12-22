package kevinlee.xmas.model

import cats.{Eq, Show}
import cats.derived.*

/** How much the site moves. The setting of the operating system for reduced motion decides it. */
enum Motion derives Eq, Show {
  case Full

  /** The letters are in their places at once, and the lights, the snow and the camera do not move by themselves. */
  case Reduced
}

object Motion {

  def of(prefersReduced: Boolean): Motion = if (prefersReduced) Motion.Reduced else Motion.Full

  extension (motion: Motion) {
    def isReduced: Boolean = motion match {
      case Motion.Full => false
      case Motion.Reduced => true
    }
  }
}
