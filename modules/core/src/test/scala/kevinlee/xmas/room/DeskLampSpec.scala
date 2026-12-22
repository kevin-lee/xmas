package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.model.Motion

object DeskLampSpec extends Properties {

  override def tests: List[Test] = List(
    example("the desk lamp is on when the visitor has no stored choice", defaultIsOn),
    property("the code of a lamp gives the same lamp back", codeRoundTrip),
    property("a text that is not the code of a lamp gives no lamp", parseOther),
    property("a click turns the lamp to the other state, and 2 clicks give the first state", toggled),
    example("the level of a lamp that is on is 1, and of a lamp that is off is 0", levels),
    property("with reduced motion the level is the level of the lamp at once", stepReduced),
    property("a step of the fade moves toward the lamp by dt / FadeSec at most", stepToward),
    property("a step of the fade never goes past the level of the lamp", stepStopsAtTarget),
    property("a fade of FadeSec takes the level from one end to the other", stepFullFade),
    property("a level at the level of the lamp stays", stepAtTarget),
    property("a step with no time or a negative time does not move the level", stepNoTime),
  )

  private val genLamp: Gen[DeskLamp] = Gen.element1(DeskLamp.On, DeskLamp.Off)

  private val genLevel: Gen[Double] = Gen.double(Range.linearFrac(0.0, 1.0))

  private val genDt: Gen[Double] = Gen.double(Range.linearFrac(0.0, 0.05))

  def defaultIsOn: Result = DeskLamp.Default ==== DeskLamp.On

  def codeRoundTrip: Property =
    genLamp.forAll.map(lamp => DeskLamp.parse(lamp.code) ==== lamp.some)

  def parseOther: Property =
    Gen
      .string(Gen.alphaNum, Range.linear(0, 8))
      .filter(text => text =!= "on" && text =!= "off")
      .forAll
      .map(text => DeskLamp.parse(text) ==== none[DeskLamp])

  def toggled: Property =
    genLamp.forAll.map { lamp =>
      Result.all(
        List(
          Result.assert(lamp.toggled =!= lamp).log("the other state"),
          lamp.toggled.toggled ==== lamp,
          lamp.toggled.level ==== 1.0 - lamp.level,
        )
      )
    }

  def levels: Result =
    Result.all(List(DeskLamp.On.level ==== 1.0, DeskLamp.Off.level ==== 0.0))

  def stepReduced: Property =
    for {
      level <- genLevel.forAll
      lamp  <- genLamp.forAll
      dt    <- genDt.forAll
    } yield DeskLamp.step(level, lamp, dt, Motion.Reduced) ==== lamp.level

  def stepToward: Property =
    for {
      level <- genLevel.forAll
      lamp  <- genLamp.forAll
      dt    <- genDt.forAll
    } yield {
      val next = DeskLamp.step(level, lamp, dt, Motion.Full)
      Result.all(
        List(
          Result
            .assert(math.abs(lamp.level - next) <= math.abs(lamp.level - level))
            .log(s"$level to $next, not nearer to ${lamp.level}"),
          Result.assert(math.abs(next - level) <= dt / DeskLamp.FadeSec + 1e-12).log(s"$level to $next in $dt s"),
        )
      )
    }

  def stepStopsAtTarget: Property =
    for {
      level <- genLevel.forAll
      lamp  <- genLamp.forAll
      dt    <- Gen.double(Range.linearFrac(0.0, 5.0)).forAll
    } yield {
      val next = DeskLamp.step(level, lamp, dt, Motion.Full)
      Result.assert(next >= 0.0 && next <= 1.0).log(next.toString)
    }

  def stepFullFade: Property =
    genLamp.forAll.map { lamp =>
      val from   = lamp.toggled.level
      // The frames of the scene are 0.05 seconds long at most.
      val frames = List.fill((DeskLamp.FadeSec / 0.05).ceil.toInt)(0.05)
      val end    = frames.foldLeft(from)((level, dt) => DeskLamp.step(level, lamp, dt, Motion.Full))
      val half   = DeskLamp.step(from, lamp, DeskLamp.FadeSec / 2.0, Motion.Full)
      Result.all(
        List(
          end ==== lamp.level,
          Result.assert(math.abs(half - 0.5) < 1e-9).log(s"half way: $half"),
        )
      )
    }

  def stepAtTarget: Property =
    for {
      lamp   <- genLamp.forAll
      dt     <- genDt.forAll
      motion <- Gen.element1(Motion.Full, Motion.Reduced).forAll
    } yield DeskLamp.step(lamp.level, lamp, dt, motion) ==== lamp.level

  def stepNoTime: Property =
    for {
      level <- genLevel.forAll
      lamp  <- genLamp.forAll
      dt    <- Gen.double(Range.linearFrac(-1.0, 0.0)).forAll
    } yield DeskLamp.step(level, lamp, dt, Motion.Full) ==== level
}
