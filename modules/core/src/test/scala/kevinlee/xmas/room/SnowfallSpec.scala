package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object SnowfallSpec extends Properties {

  override def tests: List[Test] = List(
    example("amount 1 is the number of flakes of the old snowfall in each cubic metre", perUnit),
    example("a computer gets 10 times that number, and a phone gets a third of the flakes of a computer", counts),
    example("the flakes are larger and faster than the old ones, and the wind moves them to the side", values),
    property("each flake starts inside the space of the snowfall", inside),
    example("a few flakes are large, and no flake is dark", sizes),
    example("the same seed gives the same flakes", sameSeed),
    example("the street lamps that light the flakes are the 3 lamps of the street", lamps),
    example("the snow in the air makes the far things paler by 45 %", haze),
    example("the hall has a small space of snow behind its front door and its kitchen window", hallSpace),
    example(
      "the snow of the hall has the same number of flakes in each cubic metre, and a third on a phone",
      hallCounts
    ),
    property("each flake of the hall starts inside the space of the hall", insideHall),
  )

  def perUnit: Result = {
    val space = Snowfall.Space
    Result.all(
      List(
        space.width * space.height * space.depth ==== 24.0 * 7.8 * 12.0,
        // 620 flakes in 16 m by 6.2 m by 7 m is 0.893 flakes in a cubic metre.
        Snowfall.PerUnit ==== 2006,
      )
    )
  }

  def counts: Result =
    Result.all(
      List(
        Snowfall.Amount ==== 10.0,
        Snowfall.count(ChristmasQuality.Desktop) ==== 20060,
        Snowfall.count(ChristmasQuality.Phone) ==== 6687,
        ChristmasQuality.Desktop.flakes ==== 1.0,
        Result.assert(math.abs(ChristmasQuality.Phone.flakes - 1.0 / 3.0) < 1e-12).log("a third"),
      )
    )

  def values: Result =
    Result.all(
      List(
        Result.assert(math.abs(Snowfall.Size - 0.055 * 1.25) < 1e-12).log(s"size ${Snowfall.Size}"),
        Result.assert(math.abs(Snowfall.Speed - 0.55 * 1.15) < 1e-12).log(s"speed ${Snowfall.Speed}"),
        Snowfall.Wind ==== 0.5,
      )
    )

  private val flakes: Vector[Snowflake] = Snowfall.flakes(Snowfall.Seed, Snowfall.count(ChristmasQuality.Desktop))

  def inside: Property =
    for {
      index <- Gen.int(Range.linear(0, flakes.length - 1)).forAll
    } yield {
      val space = Snowfall.Space
      val flake = flakes(index)
      Result
        .assert(
          flake.place.x >= space.west && flake.place.x <= space.west + space.width &&
            // The height of a flake is how far it has fallen at the start, from 0 to the height of the space.
            flake.place.y >= 0.0 && flake.place.y <= space.height &&
            flake.place.z <= space.near && flake.place.z >= space.near - space.depth &&
            flake.speed >= 0.6 && flake.speed <= 1.4 && flake.phase >= 0.0 && flake.phase < 6.284
        )
        .log(flake.toString)
    }

  def sizes: Result = {
    val large = flakes.count(_.size > 1.4).toDouble / flakes.length.toDouble
    Result.all(
      List(
        flakes.length ==== 20060,
        Result.assert(large > 0.04 && large < 0.1).log(s"$large of the flakes are large"),
        Result.assert(flakes.forall(flake => flake.size >= 0.55 && flake.size <= 2.2)).log("sizes"),
        Result.assert(flakes.forall(flake => flake.bright >= 0.55 && flake.bright <= 1.0)).log("brightness"),
      )
    )
  }

  def sameSeed: Result =
    Result.all(
      List(
        Snowfall.flakes(Snowfall.Seed, 300) ==== flakes.take(300),
        Result.assert(Snowfall.flakes(Snowfall.Seed + 1, 300) =!= flakes.take(300)).log("another seed"),
        Snowfall.flakes(Snowfall.Seed, 0) ==== Vector.empty[Snowflake],
      )
    )

  def lamps: Result =
    Result.all(
      List(
        Snowfall.Lamps.map(_.x) ==== Garden.LampXs,
        Snowfall.Lamps.length ==== 3,
        Result
          .assert(Snowfall.Lamps.forall(lamp => lamp.y === Garden.Ground + 3.25 && lamp.z === Garden.LampZ))
          .log("places"),
      )
    )

  def haze: Result = Snowfall.Haze ==== 0.45

  def hallSpace: Result = {
    val space = Snowfall.HallSpace
    Result.all(
      List(
        // The space is south of the south wall of the hall, in front of the painted street.
        Result
          .assert(space.near - space.depth > ChristmasRoom.HallEnd + 0.2)
          .log(s"its north side: ${space.near - space.depth}"),
        Result.assert(space.near < ChristmasRoom.HallEnd + 2.55).log(s"its south side: ${space.near}"),
        // It is as wide as the kitchen window (x from -3.9 to -2.5) and the front door (x from -1 to 1) together.
        Result
          .assert(space.west < -3.9 && space.west + space.width > 1.0)
          .log(s"from ${space.west}, ${space.width} wide"),
        // It goes from below the floor to above the top of the door (2.3 m).
        Result
          .assert(space.top > 2.3 && space.top - space.height < 0.0)
          .log(s"from ${space.top - space.height} to ${space.top}"),
      )
    )
  }

  def hallCounts: Result = {
    val space   = Snowfall.HallSpace
    val volume  = space.width * space.height * space.depth
    // Amount 1 is 620 flakes in 16 m by 6.2 m by 7 m, as a whole number of flakes for the space. The app has 10 times that.
    val perUnit = math.round(620.0 / (16.0 * 6.2 * 7.0) * volume).toInt
    Result.all(
      List(
        perUnit ==== 45,
        Snowfall.countIn(space, ChristmasQuality.Desktop) ==== 450,
        Snowfall.countIn(space, ChristmasQuality.Phone) ==== 150,
        Result
          .assert(Snowfall.countIn(space, ChristmasQuality.Desktop) > 200)
          .log("enough flakes to see some in a small pane"),
        // The count of the north snowfall is the count for its own space.
        Snowfall.countIn(Snowfall.Space, ChristmasQuality.Desktop) ==== Snowfall.count(ChristmasQuality.Desktop),
        Snowfall.countIn(Snowfall.Space, ChristmasQuality.Phone) ==== Snowfall.count(ChristmasQuality.Phone),
      )
    )
  }

  private val hallFlakes: Vector[Snowflake] =
    Snowfall.flakesIn(
      Snowfall.HallSpace,
      Snowfall.HallSeed,
      Snowfall.countIn(Snowfall.HallSpace, ChristmasQuality.Desktop)
    )

  def insideHall: Property =
    for {
      index <- Gen.int(Range.linear(0, hallFlakes.length - 1)).forAll
    } yield {
      val space = Snowfall.HallSpace
      val flake = hallFlakes(index)
      Result.all(
        List(
          Result
            .assert(
              flake.place.x >= space.west && flake.place.x <= space.west + space.width &&
                flake.place.y >= 0.0 && flake.place.y <= space.height &&
                flake.place.z <= space.near && flake.place.z >= space.near - space.depth
            )
            .log(flake.toString),
          // The flakes of the north snowfall are the flakes for its own space.
          Snowfall.flakesIn(Snowfall.Space, Snowfall.Seed, 50) ==== Snowfall.flakes(Snowfall.Seed, 50),
        )
      )
    }
}
