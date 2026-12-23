package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object ChristmasGlowSpec extends Properties {

  override def tests: List[Test] = List(
    property("the light of a glow is never negative, and it stays below its limits", limits),
    property("a thing glows more under the pointer", pointerIsBrighter),
    property("the turntable glows more at the high point of its pulse", turntablePulses),
    example("each thing that takes a click and is not the gift has a glow", allGlows),
    property("the shade of a lamp that is on does not pulse", litLampDoesNotPulse),
    property("the faint light of a lamp that is off is below the light of a lamp that is on", offLampIsFaint),
  )

  private val genPulse: Gen[Double] = Gen.double(Range.linearFrac(0.0, 1.0))

  def limits: Property =
    for {
      pulse   <- genPulse.forAll
      pointed <- Gen.boolean.forAll
    } yield Result.all(
      ChristmasGlow.all.map { glow =>
        val light = glow.at(pulse, pointed)
        Result
          .assert(light.face >= 0.0 && light.face <= glow.faceLimit && light.halo >= 0.0 && light.halo <= 1.0)
          .log(light.toString)
      }
    )

  def pointerIsBrighter: Property =
    for {
      pulse <- genPulse.forAll
    } yield Result.all(
      ChristmasGlow.all.map { glow =>
        val plain   = glow.at(pulse, pointed = false)
        val pointed = glow.at(pulse, pointed = true)
        Result
          .assert(pointed.face >= plain.face && pointed.halo >= plain.halo && pointed =!= plain)
          .log(s"$plain, $pointed")
      }
    )

  def allGlows: Result =
    ChristmasGlow.all ==== List(
      ChristmasGlow.Turntable,
      ChristmasGlow.Lamp,
    )

  def turntablePulses: Property =
    for {
      pointed <- Gen.boolean.forAll
    } yield {
      val low  = ChristmasGlow.Turntable.at(0.0, pointed)
      val high = ChristmasGlow.Turntable.at(1.0, pointed)
      Result.assert(high.face > low.face && high.halo >= low.halo && low.halo > 0.0).log(s"$low, $high")
    }

  def litLampDoesNotPulse: Property =
    for {
      a       <- genPulse.forAll
      b       <- genPulse.forAll
      pointed <- Gen.boolean.forAll
    } yield ChristmasGlow.Lamp.at(a, pointed).face ==== ChristmasGlow.Lamp.at(b, pointed).face

  def offLampIsFaint: Property =
    for {
      pulse   <- genPulse.forAll
      pointed <- Gen.boolean.forAll
    } yield {
      val look = ChristmasLook.night(HeavyEffects.On).lamp
      val glow = ChristmasGlow.Lamp.at(pulse, pointed)
      Result
        .assert(LampShade.emissive(look, 0.0, glow) < LampShade.emissive(look, 1.0, glow))
        .log(s"look $look, $glow")
    }
}
