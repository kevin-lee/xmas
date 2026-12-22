package kevinlee.xmas.room

/** The random numbers of the approved design of the Retro Room (the generator "mulberry32").
  *
  * The design places the books, the plants, the trees and the tapes with this generator and fixed
  * seeds. The Retro Room uses the same generator and the same seeds, so it gets the same room.
  */
final case class Mulberry32(state: Int)

object Mulberry32 {

  private val Step: Int = 0x6d2b79f5

  /** 2 to the power of 32, as the number of values of 32 bits. */
  private val Values: Double = 4294967296.0

  extension (rng: Mulberry32) {

    /** The next generator, and a number from 0 (included) to 1 (not included). */
    def next: (Mulberry32, Double) = {
      val a     = rng.state + Step
      val t     = (a ^ (a >>> 15)) * (1 | a)
      val mixed = (t + ((t ^ (t >>> 7)) * (61 | t))) ^ t
      val bits  = (mixed ^ (mixed >>> 14)).toLong & 0xffffffffL
      (Mulberry32(a), bits.toDouble / Values)
    }

    /** `count` numbers, and the generator after them. */
    def take(count: Int): (Mulberry32, List[Double]) = {
      val (last, numbers) = (0 until count).foldLeft((rng, List.empty[Double])) {
        case ((current, acc), _) =>
          val (following, number) = current.next
          (following, number :: acc)
      }
      (last, numbers.reverse)
    }
  }
}
