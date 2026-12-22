package kevinlee.xmas.room

/** The garden and the street outside the north window of the Christmas Living Room. North is -z. */
object Garden {

  /** The height of the ground outside. It is 0.32 m below the floor of the room. */
  val Ground: Double = -0.32

  /** The z of the outer side of the north wall. */
  val Wall: Double = -ChristmasRoom.HalfDepth - 0.3

  /** The 3 street lamps: the x of each, the z of all 3, and the height of their light over the ground. */
  val LampXs: List[Double] = List(-7.6, 0.9, 8.8)
  val LampZ: Double        = Wall - 6.6
  val LampHeight: Double   = 3.25
}

/** How much snow lies on the trees of the garden, from 0 (a little) to 1 (a lot). */
object GardenSnow {

  /** The load of the app: the value of the approved mock-up (issue 122). */
  val Load: Double = 0.75
}
