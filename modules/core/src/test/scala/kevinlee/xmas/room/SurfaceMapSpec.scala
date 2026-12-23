package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.model.Vec3

object SurfaceMapSpec extends Properties {

  override def tests: List[Test] = List(
    property("a flat place has a direction straight out of the surface", flat),
    example("a groove tilts the direction of its 2 sides to the groove", groove),
    property("a stronger map tilts more", stronger),
    property("each part of a direction is a byte", bytes),
    example("the gaps between floor boards are matt, and worn wood is more matt than new wood", roughness),
    example("moonlight reaches a point in the room only through the window", windowPoint),
    example("moonlight comes through the window up to each of its 4 edges, and not beside it", windowEdges),
    example("the air and the floor have the values that Kevin selected in the mock-up", selectedValues),
  )

  def selectedValues: Result =
    Result.all(
      List(
        (ChristmasHaze.Density, ContactShadow.Strength, ContactShadow.Radius) ==== ((0.03, 0.88, 0.42)),
        (MoonShaft.Strength, FloorMirror.Strength, FloorMirror.StudioShare) ==== ((0.3, 2.2, 0.2)),
        // the haze is warm in the house and cold outside
        Result
          .assert(ChristmasHaze.Warm.red > ChristmasHaze.Warm.blue && ChristmasHaze.Cold.blue > ChristmasHaze.Cold.red)
          .log("haze colours"),
        Result.assert(MoonShaft.Colour.blue > MoonShaft.Colour.red).log("the moonlight is blue"),
      )
    )

  private val genHeight: Gen[Double] = Gen.double(Range.linearFrac(0.0, 1.0))

  private def parts(packed: Int): (Int, Int, Int) = ((packed >> 16) & 0xff, (packed >> 8) & 0xff, packed & 0xff)

  def flat: Property =
    for {
      height   <- genHeight.forAll
      strength <- Gen.double(Range.linearFrac(0.5, 6.0)).forAll
    } yield parts(SurfaceMap.normal(height, height, height, height, strength)) ==== ((127, 127, 255))

  def groove: Result = {
    // The point at the right is lower, so the surface leans to the right: the red part is more than a half.
    val (leanRight, _, _) = parts(SurfaceMap.normal(left = 0.8, right = 0.2, up = 0.5, down = 0.5, strength = 2.0))
    val (leanLeft, _, _)  = parts(SurfaceMap.normal(left = 0.2, right = 0.8, up = 0.5, down = 0.5, strength = 2.0))
    // The picture has its first row at the top. The point below is higher, so the surface leans up.
    val (_, leanUp, _)    = parts(SurfaceMap.normal(left = 0.5, right = 0.5, up = 0.2, down = 0.8, strength = 2.0))
    Result.all(
      List(
        Result.assert(leanRight > 127).log(s"red $leanRight"),
        Result.assert(leanLeft < 127).log(s"red $leanLeft"),
        Result.assert(leanUp > 127).log(s"green $leanUp"),
      )
    )
  }

  def stronger: Property =
    for {
      left  <- Gen.double(Range.linearFrac(0.6, 1.0)).forAll
      right <- Gen.double(Range.linearFrac(0.0, 0.4)).forAll
    } yield {
      val (weak, _, _)   = parts(SurfaceMap.normal(left, right, 0.5, 0.5, 1.0))
      val (strong, _, _) = parts(SurfaceMap.normal(left, right, 0.5, 0.5, 4.0))
      Result.assert(strong > weak).log(s"weak $weak, strong $strong")
    }

  def bytes: Property =
    for {
      left     <- genHeight.forAll
      right    <- genHeight.forAll
      up       <- genHeight.forAll
      down     <- genHeight.forAll
      strength <- Gen.double(Range.linearFrac(0.5, 6.0)).forAll
    } yield {
      val packed = SurfaceMap.normal(left, right, up, down, strength)
      Result.assert(packed >= 0 && packed <= 0xffffff && (packed & 0xff) >= 127).log(s"$packed")
    }

  def roughness: Result =
    Result.all(
      List(
        // A very dark point of the picture of the boards is a gap.
        Result.assert(SurfaceMap.boardRoughness(scuff = 76, luminance = 0.1) >= 220).log("a gap is matt"),
        Result
          .assert(
            SurfaceMap.boardRoughness(scuff = 120, luminance = 0.4) > SurfaceMap
              .boardRoughness(scuff = 76, luminance = 0.4)
          )
          .log("a scuff is more matt"),
        Result.assert(SurfaceMap.boardRoughness(scuff = 255, luminance = 0.0) <= 255).log("at most 255"),
        Result.assert(SurfaceMap.boardRoughness(scuff = 0, luminance = 1.0) >= 0).log("at least 0"),
      )
    )

  def windowEdges: Result = {
    val middle                               = (ChristmasRoom.Sill + ChristmasRoom.WindowTop) / 2.0
    // A point in the room 10 cm along the light from a point on the plane of the window.
    def isLit(x: Double, y: Double): Boolean =
      MoonShaft.windowPoint(Vec3(x, y, MoonShaft.WindowZ) + (MoonShaft.Direction * 0.1)).isDefined
    val half                                 = ChristmasRoom.WindowHalfWidth
    Result.all(
      List(
        (isLit(-half + 0.05, middle), isLit(-half - 0.05, middle)) ==== ((true, false)),
        (isLit(half - 0.05, middle), isLit(half + 0.05, middle)) ==== ((true, false)),
        (isLit(0.0, ChristmasRoom.Sill + 0.05), isLit(0.0, ChristmasRoom.Sill - 0.05)) ==== ((true, false)),
        (isLit(0.0, ChristmasRoom.WindowTop - 0.05), isLit(0.0, ChristmasRoom.WindowTop + 0.05)) ==== ((true, false)),
      )
    )
  }

  def windowPoint: Result = {
    val light  = MoonShaft.Direction
    val window = Vec3(0.0, (ChristmasRoom.Sill + ChristmasRoom.WindowTop) / 2.0, MoonShaft.WindowZ)
    Result.all(
      List(
        // The light goes down and to the south.
        Result.assert(light.y < 0.0 && light.z > 0.0 && math.abs(light.length - 1.0) < 1e-9).log(s"$light"),
        // A point 1 m along the light from the middle of the window gets the light of the middle.
        MoonShaft.windowPoint(window + light).map {
          case (u, v) => (math.round(u * 1000.0), math.round(v * 1000.0))
        } ====
          Some((500L, 500L)),
        // A point north of the window is outside the room.
        MoonShaft.windowPoint(window + (light * -1.0)) ==== None,
        // A point far to the east gets no light: the light would have to come through the wall.
        MoonShaft.windowPoint(Vec3(4.0, 0.5, -3.0)) ==== None,
        // A point under the floor gets no light.
        MoonShaft.windowPoint(window + (light * 6.0)) ==== None,
      )
    )
  }
}
