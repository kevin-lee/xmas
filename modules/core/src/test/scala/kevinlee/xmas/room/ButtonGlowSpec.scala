package kevinlee.xmas.room

import hedgehog.*
import hedgehog.runner.*

object ButtonGlowSpec extends Properties {

  override def tests: List[Test] = List(
    property("the plate of a button never passes its limit, so its text is easy to read", faceBelowLimit),
    property("the halo is from 0 to 1, and the plate is brighter than 0", valuesInRange),
    property("the pointer on a button makes its halo brighter, and never makes its plate darker", pointerIsBrighter),
    property("a higher place in the pulse never makes the light weaker", pulseGrows),
    property("a place outside the pulse is the low point or the high point", pulseIsClamped),
    example("the halo changes more than the plate through a pulse", haloCarriesThePulse),
    example("Play, Eject and the paused Play/Pause pulse, and Pause does not", whichButtonsPulse),
    example("the limit of each plate is below the brightness where the bloom starts", limitsBelowBloom),
    property("the pulse is from 0 to 1", pulseInRange),
    property("with reduced motion the pulse stays in the middle", reducedPulse),
    property("a blink goes from no light to the light of the high point", blinkRange),
    property("a blink does not blink under the pointer, and gives the light of the high point", blinkPointed),
    property("a higher place in the pulse never makes a blink weaker", blinkGrows),
    example("the pulse starts in the middle and comes back after a full turn", pulsePeriod),
    example("the glow of the desk lamp pulses and stays faint, so the shade is not a second bulb", lampIsFaint),
    property("a blink cycle gives a level from 0 to 1, and comes back after 1 blink", cycleLevelInRange),
    property("with reduced motion a blink cycle gives half of the light", cycleReduced),
    example("a blink cycle is off, rises, is full and fades, in this order", cycleParts),
    property("the soft change never goes down, from 0 to 1", softGrows),
    property("the soft change is even on the screen", softIsEvenOnScreen),
    example("a box name blinks slowly and stays off and full for a long time", boxNameBlinksSlowly),
  )

  private val genCycle: Gen[BlinkCycle] =
    for {
      off  <- Gen.double(Range.linearFrac(0.1, 3.0))
      rise <- Gen.double(Range.linearFrac(0.1, 3.0))
      full <- Gen.double(Range.linearFrac(0.1, 3.0))
      fade <- Gen.double(Range.linearFrac(0.1, 3.0))
    } yield BlinkCycle(off, rise, full, fade)

  def cycleLevelInRange: Property =
    for {
      cycle <- genCycle.log("cycle")
      time  <- Gen.double(Range.linearFrac(-100.0, 3600.0)).log("time")
    } yield {
      val level = cycle.level(time, reduced = false)
      val next  = cycle.level(time + cycle.seconds, reduced = false)
      Result.all(
        List(
          Result.assert(level >= 0.0 && level <= 1.0).log("level: " + level.toString),
          Result.assert(math.abs(level - next) < 1e-6).log(s"$level then $next"),
        )
      )
    }

  def cycleReduced: Property =
    for {
      cycle <- genCycle.log("cycle")
      time  <- Gen.double(Range.linearFrac(0.0, 3600.0)).log("time")
    } yield cycle.level(time, reduced = true) ==== 0.5

  def cycleParts: Result = {
    val cycle                    = BlinkCycle(off = 1.0, rise = 2.0, full = 3.0, fade = 4.0)
    def at(time: Double): Double = cycle.level(time, reduced = false)
    Result.all(
      List(
        at(0.0) ==== 0.0,
        at(0.99) ==== 0.0,
        at(3.0) ==== 1.0,
        at(5.99) ==== 1.0,
        Result.assert(math.abs(at(2.0) - at(8.0)) < 1e-9).log("the middle of the rise and of the fade"),
        Result.assert(at(2.0) < 0.3).log("the middle of the rise is dim for its number: " + at(2.0).toString),
        Result.assert(at(1.5) < 0.06).log("the first quarter of the rise is dim for its number: " + at(1.5).toString),
        Result.assert(at(1.5) < at(2.5)).log("rises"),
        Result.assert(at(7.0) > at(9.0)).log("fades"),
      )
    )
  }

  def softGrows: Property =
    for {
      a <- Gen.double(Range.linearFrac(-0.5, 1.5)).log("a")
      b <- Gen.double(Range.linearFrac(-0.5, 1.5)).log("b")
    } yield {
      val low  = BlinkCycle.soft(math.min(a, b))
      val high = BlinkCycle.soft(math.max(a, b))
      Result.all(
        List(
          Result.assert(low <= high).log(s"$low then $high"),
          Result.assert(low >= 0.0 && high <= 1.0).log("range"),
        )
      )
    }

  def softIsEvenOnScreen: Property =
    Gen.double(Range.linearFrac(0.0, 1.0)).log("x").map { x =>
      val onScreen = math.pow(BlinkCycle.soft(x), 1.0 / BlinkCycle.EyePower)
      Result.assert(math.abs(onScreen - x) < 1e-9).log("on the screen: " + onScreen.toString)
    }

  def boxNameBlinksSlowly: Result = {
    val blink = ButtonGlow.BoxNameBlink
    Result.all(
      List(
        Result.assert(blink.seconds >= 3.5 && blink.seconds <= 5.0).log("blink: " + blink.seconds.toString),
        Result.assert(blink.rise >= 0.8 && blink.fade >= 0.8).log("soft rise and fade"),
        Result.assert(blink.off >= 1.0 && blink.full >= 0.8).log("long off and full parts"),
        Result.assert(ButtonGlow.BoxNameStep > 0.0 && ButtonGlow.BoxNameStep < blink.seconds).log("step"),
      )
    )
  }

  private val genGlow: Gen[ButtonGlow] = Gen.elementUnsafe(ButtonGlow.all)

  private val genPulse: Gen[Double] = Gen.double(Range.linearFrac(0.0, 1.0))

  def faceBelowLimit: Property =
    for {
      glow    <- genGlow.log("glow")
      pulse   <- genPulse.log("pulse")
      pointed <- Gen.boolean.log("pointed")
    } yield Result.assert(glow.at(pulse, pointed).face <= glow.faceLimit)

  def valuesInRange: Property =
    for {
      glow    <- genGlow.log("glow")
      pulse   <- genPulse.log("pulse")
      pointed <- Gen.boolean.log("pointed")
    } yield {
      val light = glow.at(pulse, pointed)
      Result.all(
        List(
          Result.assert(light.halo >= 0.0 && light.halo <= 1.0).log("halo: " + light.halo.toString),
          Result.assert(light.face > 0.0).log("face: " + light.face.toString),
        )
      )
    }

  def pointerIsBrighter: Property =
    for {
      glow  <- genGlow.log("glow")
      pulse <- genPulse.log("pulse")
    } yield {
      val rest    = glow.at(pulse, pointed = false)
      val pointed = glow.at(pulse, pointed = true)
      Result.all(
        List(
          Result.assert(pointed.halo > rest.halo).log("halo"),
          Result.assert(pointed.face >= rest.face).log("face"),
        )
      )
    }

  def pulseGrows: Property =
    for {
      glow    <- genGlow.log("glow")
      a       <- genPulse.log("a")
      b       <- genPulse.log("b")
      pointed <- Gen.boolean.log("pointed")
    } yield {
      val low  = glow.at(math.min(a, b), pointed)
      val high = glow.at(math.max(a, b), pointed)
      Result.all(
        List(
          Result.assert(high.face >= low.face).log("face"),
          Result.assert(high.halo >= low.halo).log("halo"),
        )
      )
    }

  def pulseIsClamped: Property =
    for {
      glow    <- genGlow.log("glow")
      beyond  <- Gen.double(Range.linearFrac(0.0, 5.0)).log("beyond")
      pointed <- Gen.boolean.log("pointed")
    } yield Result.all(
      List(
        glow.at(-beyond, pointed) ==== glow.at(0.0, pointed),
        glow.at(1.0 + beyond, pointed) ==== glow.at(1.0, pointed),
      )
    )

  def haloCarriesThePulse: Result =
    Result.all(
      List(ButtonGlow.Play, ButtonGlow.Eject, ButtonGlow.DeckPaused).map { glow =>
        val low  = glow.at(0.0, pointed = false)
        val high = glow.at(1.0, pointed = false)
        Result.assert(high.halo / low.halo > high.face / low.face).log(glow.toString)
      }
    )

  def whichButtonsPulse: Result = {
    def pulses(glow: ButtonGlow): Boolean = glow.at(1.0, pointed = false) != glow.at(0.0, pointed = false)
    Result.all(
      List(
        pulses(ButtonGlow.Play) ==== true,
        pulses(ButtonGlow.Eject) ==== true,
        pulses(ButtonGlow.DeckPaused) ==== true,
        pulses(ButtonGlow.DeckPlaying) ==== false,
        pulses(ButtonGlow.Lamp) ==== true,
      )
    )
  }

  /** The brightness of a colour for the eye, from its 3 parts in linear light. */
  private def luminance(red: Double, green: Double, blue: Double): Double =
    0.2126 * red + 0.7152 * green + 0.0722 * blue

  /** The bloom of the Retro Room starts at a brightness of 0.92. The numbers are the colours of the
    * plates in linear light: orange (#ff8a30), amber (#ffab2e) and green (#58ffa6).
    */
  def limitsBelowBloom: Result = {
    val bloomStart = 0.92
    val orange     = luminance(1.0, 0.254, 0.03)
    val amber      = luminance(1.0, 0.407, 0.027)
    val green      = luminance(0.098, 1.0, 0.381)
    Result.all(
      List(
        Result.assert(ButtonGlow.Play.faceLimit * orange < bloomStart).log("Play"),
        Result.assert(ButtonGlow.Eject.faceLimit * amber < bloomStart).log("Eject"),
        Result.assert(ButtonGlow.DeckPlaying.faceLimit * green < bloomStart).log("Pause"),
        Result.assert(ButtonGlow.DeckPaused.faceLimit * green < bloomStart).log("Play on the video recorder"),
      )
    )
  }

  def lampIsFaint: Result = {
    val brightest = ButtonGlow.Lamp.at(1.0, pointed = true)
    Result.all(
      List(
        Result.assert(brightest.face <= 0.15).log("face: " + brightest.face.toString),
        Result.assert(brightest.halo <= 0.6).log("halo: " + brightest.halo.toString),
        Result
          .assert(brightest.face < ButtonGlow.Boombox.at(0.0, pointed = false).face)
          .log("fainter than the boombox"),
      )
    )
  }

  def pulseInRange: Property =
    for {
      seconds <- Gen.double(Range.linearFrac(0.0, 3600.0)).log("seconds")
      speed   <- Gen.double(Range.linearFrac(0.1, 10.0)).log("speed")
      reduced <- Gen.boolean.log("reduced")
    } yield {
      val pulse = ButtonGlow.pulse(seconds, speed, reduced)
      Result.assert(pulse >= 0.0 && pulse <= 1.0).log(pulse.toString)
    }

  def reducedPulse: Property =
    for {
      seconds <- Gen.double(Range.linearFrac(0.0, 3600.0)).log("seconds")
      speed   <- Gen.double(Range.linearFrac(0.1, 10.0)).log("speed")
    } yield ButtonGlow.pulse(seconds, speed, reduced = true) ==== 0.5

  def pulsePeriod: Result = {
    val speed = 4.2
    val turn  = 2.0 * math.Pi / speed
    Result.all(
      List(
        ButtonGlow.pulse(0.0, speed, reduced = false) ==== 0.5,
        Result.assert(math.abs(ButtonGlow.pulse(turn / 4.0, speed, reduced = false) - 1.0) < 1e-9).log("high point"),
        Result.assert(math.abs(ButtonGlow.pulse(turn * 0.75, speed, reduced = false)) < 1e-9).log("low point"),
        Result.assert(math.abs(ButtonGlow.pulse(turn, speed, reduced = false) - 0.5) < 1e-9).log("full turn"),
      )
    )
  }

  def blinkRange: Property =
    genGlow.forAll.map { glow =>
      Result.all(
        List(
          glow.blink(0.0, pointed = false) ==== Glow(0.0, 0.0),
          glow.blink(1.0, pointed = false) ==== glow.at(1.0, pointed = false),
          glow.blink(-0.5, pointed = false) ==== Glow(0.0, 0.0),
          glow.blink(1.5, pointed = false) ==== glow.at(1.0, pointed = false),
        )
      )
    }

  def blinkPointed: Property =
    for {
      glow  <- genGlow.forAll
      pulse <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
    } yield glow.blink(pulse, pointed = true) ==== glow.at(1.0, pointed = true)

  def blinkGrows: Property =
    for {
      glow <- genGlow.forAll
      a    <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
      b    <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
    } yield {
      val (low, high) = (math.min(a, b), math.max(a, b))
      val weak        = glow.blink(low, pointed = false)
      val strong      = glow.blink(high, pointed = false)
      Result.assert(weak.face <= strong.face && weak.halo <= strong.halo).log(s"$weak then $strong")
    }
}
