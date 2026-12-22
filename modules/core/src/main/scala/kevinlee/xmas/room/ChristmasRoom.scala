package kevinlee.xmas.room

/** The sizes of the Christmas Living Room, from the approved design.
  *
  * The space of the room: +x is east (the fireplace wall), -x is west (the bookcase wall), -z is
  * north (the window wall) and +z is south (the side that is open to the hall). y goes up from the
  * floor. 1 unit is 1 metre. The tree stands at the origin.
  */
object ChristmasRoom {

  /** Half of the width (x) and half of the depth (z) of the living room, and its height. */
  val HalfWidth: Double = 4.5
  val HalfDepth: Double = 4.2
  val Height: Double    = 2.9

  /** The window in the north wall: half of its width, the height of its bottom and of its top. */
  val WindowHalfWidth: Double = 2.15
  val Sill: Double            = 0.6
  val WindowTop: Double       = 2.48

  /** Half of the width of the opening in the south side, between the 2 short walls. */
  val OpeningHalfWidth: Double = 3.5

  /** The hall behind the opening goes from this z to [[HallEnd]], where the front door is. */
  val HallStart: Double = HalfDepth + 0.2
  val HallEnd: Double   = HalfDepth + 11.3
}
