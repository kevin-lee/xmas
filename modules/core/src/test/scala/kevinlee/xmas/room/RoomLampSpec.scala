package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.model.Motion

object RoomLampSpec extends Properties {

  override def tests: List[Test] = List(
    example("the room has 2 lamps with different codes", twoLamps),
    example("the 2 lamps are on when the visitor has no stored choice", defaultIsOn),
    property("a click changes only the lamp of the click, and 2 clicks give the first state", toggled),
    property("a lamp with a new switch has that switch, and the other lamp does not change", withLamp),
    property("the levels of lamps at their switches are 1 for on and 0 for off", levelsOfSwitches),
    property("with reduced motion the levels are the levels of the switches at once", stepReduced),
    property("a step of the fade moves each level toward its switch, and never past it", stepToward),
    property("a fade of FadeSec takes each level to its switch", stepFullFade),
    property("levels at their switches stay", stepAtTarget),
    property("the shade of a lamp that is on has the light of the lamps of the look", shadeOn),
    property("the shade of a lamp that is off has only the faint light", shadeOff),
    property("a higher level never gives less light, when on is brighter than the faint light", shadeMonotonic),
    property("a level outside 0 to 1 is the level of 0 or of 1", shadeClamped),
  )

  private val genSwitch: Gen[DeskLamp] = Gen.element1(DeskLamp.On, DeskLamp.Off)

  private val genLamp: Gen[RoomLamp] = Gen.elementUnsafe(RoomLamp.all)

  private val genLamps: Gen[RoomLamps] =
    for {
      floor <- genSwitch
      table <- genSwitch
    } yield RoomLamps(floor, table)

  private val genUnit: Gen[Double] = Gen.double(Range.linearFrac(0.0, 1.0))

  private val genLevels: Gen[LampLevels] =
    for {
      floor <- genUnit
      table <- genUnit
    } yield LampLevels(floor, table)

  private val genGlow: Gen[Glow] =
    for {
      face <- Gen.double(Range.linearFrac(1.0, 1.3))
      halo <- Gen.double(Range.linearFrac(0.0, 0.5))
    } yield Glow(face, halo)

  /** The factor of the lamps of the look of the room, and a lower factor. */
  private val genLookLamp: Gen[Double] = Gen.element1(ChristmasLook.night(HeavyEffects.On).lamp, 0.5)

  private def other(lamp: RoomLamp): RoomLamp = lamp match {
    case RoomLamp.Floor => RoomLamp.Table
    case RoomLamp.Table => RoomLamp.Floor
  }

  private def near(a: Double, b: Double): Boolean = math.abs(a - b) < 1e-9

  def twoLamps: Result =
    Result.all(
      List(
        RoomLamp.all ==== List(RoomLamp.Floor, RoomLamp.Table),
        RoomLamp.all.map(_.code) ==== List("floor-lamp", "table-lamp"),
      )
    )

  def defaultIsOn: Result =
    Result.all(RoomLamp.all.map(lamp => RoomLamps.Default.of(lamp) ==== DeskLamp.On))

  def toggled: Property =
    for {
      lamps <- genLamps.forAll
      lamp  <- genLamp.forAll
    } yield {
      val after = lamps.toggled(lamp)
      Result.all(
        List(
          after.of(lamp) ==== lamps.of(lamp).toggled,
          after.of(other(lamp)) ==== lamps.of(other(lamp)),
          after.toggled(lamp) ==== lamps,
        )
      )
    }

  def withLamp: Property =
    for {
      lamps  <- genLamps.forAll
      lamp   <- genLamp.forAll
      switch <- genSwitch.forAll
    } yield {
      val after = lamps.withLamp(lamp, switch)
      Result.all(
        List(
          after.of(lamp) ==== switch,
          after.of(other(lamp)) ==== lamps.of(other(lamp)),
        )
      )
    }

  def levelsOfSwitches: Property =
    for {
      lamps <- genLamps.forAll
    } yield Result.all(RoomLamp.all.map(lamp => LampLevels.of(lamps).of(lamp) ==== lamps.of(lamp).level))

  def stepReduced: Property =
    for {
      levels <- genLevels.forAll
      lamps  <- genLamps.forAll
      dt     <- Gen.double(Range.linearFrac(0.0, 0.1)).forAll
    } yield levels.stepped(lamps, dt, Motion.Reduced) ==== LampLevels.of(lamps)

  def stepToward: Property =
    for {
      levels <- genLevels.forAll
      lamps  <- genLamps.forAll
      dt     <- Gen.double(Range.linearFrac(0.0, 0.1)).forAll
    } yield {
      val after = levels.stepped(lamps, dt, Motion.Full)
      Result.all(
        RoomLamp.all.map { lamp =>
          val target = lamps.of(lamp).level
          val before = levels.of(lamp)
          val now    = after.of(lamp)
          Result
            .assert(
              math.abs(now - target) <= math.abs(before - target) + 1e-12 &&
                math.min(before, target) - 1e-12 <= now && now <= math.max(before, target) + 1e-12 &&
                math.abs(now - before) <= dt / DeskLamp.FadeSec + 1e-12
            )
            .log(s"${lamp.code}: $before -> $now, target $target")
        }
      )
    }

  def stepFullFade: Property =
    for {
      levels <- genLevels.forAll
      lamps  <- genLamps.forAll
    } yield levels.stepped(lamps, DeskLamp.FadeSec, Motion.Full) ==== LampLevels.of(lamps)

  def stepAtTarget: Property =
    for {
      lamps  <- genLamps.forAll
      dt     <- Gen.double(Range.linearFrac(0.0, 0.1)).forAll
      motion <- Gen.element1(Motion.Full, Motion.Reduced).forAll
    } yield LampLevels.of(lamps).stepped(lamps, dt, motion) ==== LampLevels.of(lamps)

  def shadeOn: Property =
    for {
      look <- genLookLamp.forAll
      glow <- genGlow.forAll
    } yield Result
      .assert(near(LampShade.emissive(look, 1.0, glow), LampShade.Lit * look * glow.face))
      .log("the light of a shade that is on")

  def shadeOff: Property =
    for {
      look <- genLookLamp.forAll
      glow <- genGlow.forAll
    } yield Result.assert(near(LampShade.emissive(look, 0.0, glow), glow.halo)).log("the light of a shade that is off")

  def shadeMonotonic: Property =
    for {
      look <- genLookLamp.forAll
      glow <- genGlow.forAll
      a    <- genUnit.forAll
      b    <- genUnit.forAll
    } yield {
      val low  = math.min(a, b)
      val high = math.max(a, b)
      // A shade that is on is brighter than the faint light of a shade that is off.
      Result.all(
        List(
          Result.assert(LampShade.Lit * look * glow.face > glow.halo).log("on is not brighter than off"),
          Result
            .assert(LampShade.emissive(look, low, glow) <= LampShade.emissive(look, high, glow) + 1e-12)
            .log("a higher level gives less light"),
          Result.assert(LampShade.emissive(look, low, glow) >= 0.0).log("the light is negative"),
        )
      )
    }

  def shadeClamped: Property =
    for {
      look  <- genLookLamp.forAll
      glow  <- genGlow.forAll
      above <- Gen.double(Range.linearFrac(1.0, 5.0)).forAll
      below <- Gen.double(Range.linearFrac(-5.0, 0.0)).forAll
    } yield Result.all(
      List(
        LampShade.emissive(look, above, glow) ==== LampShade.emissive(look, 1.0, glow),
        LampShade.emissive(look, below, glow) ==== LampShade.emissive(look, 0.0, glow),
      )
    )
}
