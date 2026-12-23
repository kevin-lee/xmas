package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object ChristmasLookSpec extends Properties {

  override def tests: List[Test] = List(
    example("the first design of the room has these values", designValues),
    example("low-key light: less light from everywhere, and stronger lamps, tree lights and glows", lowKey),
    example("the reflections of the room itself: weak for matt things, strong for metal", ownReflections),
    example("the light in the tree takes the place of a part of the lights round the tree", treeShadows),
    example("the room at night has low-key light and its own reflections on each device", night),
    example("only a computer has the light in the tree that casts shadows", nightOfDevice),
    example("the moon comes in through the north window, and it is weak and blue", nightLights),
    example("a phone gets less work than a computer", quality),
  )

  def designValues: Result =
    Result.all(
      List(
        ChristmasLook.Design.exposure ==== 1.02,
        ChristmasLook.Design.bloom ==== 0.44,
        ChristmasLook.Design.moonIntensity ==== 0.8,
        ChristmasLook.Design.hemiIntensity ==== 0.11,
        ChristmasLook.Design.fillIntensity ==== 1.5,
        ChristmasLook.Design.reflections ==== 0.22,
        ChristmasLook.Design.environment ==== 0.07,
        ChristmasLook.Design.sky ==== Tint(0.22, 0.28, 0.48),
        (
          ChristmasLook.Design.lamp,
          ChristmasLook.Design.tree,
          ChristmasLook.Design.fire,
          ChristmasLook.Design.glow
        ) ====
          ((1.0, 1.0, 1.0, 1.0)),
        (ChristmasLook.Design.metal, ChristmasLook.Design.treeOuter, ChristmasLook.Design.treeCore) ====
          ((1.0, 1.0, 0.0)),
      )
    )

  private def near(a: Double, b: Double): Boolean = math.abs(a - b) < 1e-9

  def lowKey: Result = {
    val design = ChristmasLook.Design
    val look   = ChristmasLook.lowKey(design)
    Result.all(
      List(
        Result.assert(near(look.hemiIntensity, 0.11 * 0.3)).log(s"hemisphere ${look.hemiIntensity}"),
        Result.assert(near(look.fillIntensity, 1.5 * 0.6)).log(s"fill ${look.fillIntensity}"),
        Result.assert(near(look.environment, 0.07 * 0.5)).log(s"environment ${look.environment}"),
        Result.assert(near(look.exposure, 1.02 * 1.1)).log(s"exposure ${look.exposure}"),
        Result
          .assert(near(look.lamp, 1.15) && near(look.tree, 1.3) && near(look.glow, 1.15))
          .log(s"lamp ${look.lamp}, tree ${look.tree}, glow ${look.glow}"),
        // the moon, the fire and the bloom do not change
        (look.moonIntensity, look.fire, look.bloom) ==== ((design.moonIntensity, design.fire, design.bloom)),
      )
    )
  }

  def ownReflections: Result = {
    val design = ChristmasLook.Design
    val look   = ChristmasLook.ownReflections(design)
    Result.all(
      List(
        (look.environment, look.reflections, look.metal) ==== ((0.26, 0.8, 2.4)),
        Result.assert(near(look.hemiIntensity, 0.11 * 0.45)).log(s"hemisphere ${look.hemiIntensity}"),
        look.exposure ==== design.exposure,
      )
    )
  }

  def treeShadows: Result = {
    val look = ChristmasLook.treeShadows(ChristmasLook.Design)
    Result.all(List((look.treeOuter, look.treeCore) ==== ((0.35, 6.0)), look.tree ==== ChristmasLook.Design.tree))
  }

  def night: Result =
    Result.all(
      List(
        ChristmasLook.night(HeavyEffects.Off) ==== ChristmasLook.ownReflections(
          ChristmasLook.lowKey(ChristmasLook.Design)
        ),
        ChristmasLook.night(HeavyEffects.On) ====
          ChristmasLook.treeShadows(ChristmasLook.ownReflections(ChristmasLook.lowKey(ChristmasLook.Design))),
      )
    )

  def nightOfDevice: Result = {
    val computer = ChristmasLook.night(HeavyEffects.On)
    val phone    = ChristmasLook.night(HeavyEffects.Off)
    Result.all(
      List(
        Result.assert(computer.treeCore > 0.0 && computer.treeOuter < 1.0).log(s"computer $computer"),
        (phone.treeCore, phone.treeOuter) ==== ((0.0, 1.0)),
        computer.copy(treeOuter = phone.treeOuter, treeCore = phone.treeCore) ==== phone,
      )
    )
  }

  def nightLights: Result = {
    val night = ChristmasLook.night(HeavyEffects.On)
    Result.all(
      List(
        // The moon is in the north and above the room.
        Result.assert(night.moonDirection.z < 0.0).log("from the north"),
        Result.assert(night.moonDirection.y > 0.0).log("from above"),
        // The light of the moon is weak and blue: the warm lights of the room are the main light.
        Result.assert(night.moonIntensity < 1.0).log("the moon is weak"),
        Result.assert((night.moonColour & 0xff) > ((night.moonColour >> 16) & 0xff)).log("the moon is blue"),
      )
    )
  }

  private def isPowerOfTwo(n: Int): Boolean = n > 0 && (n & (n - 1)) === 0

  def quality: Result = {
    val phone   = ChristmasQuality.Phone
    val desktop = ChristmasQuality.Desktop
    Result.all(
      List(
        ChristmasQuality.of(coarsePointer = true) ==== phone,
        ChristmasQuality.of(coarsePointer = false) ==== desktop,
        desktop ==== ChristmasQuality(4096, 1024, 2.0, 4, MinorLamps.On, HeavyEffects.On, 1.0),
        // a phone gets a third of the snow flakes outside the window
        Result.assert(phone.flakes < desktop.flakes && phone.flakes > 0.0).log("flakes"),
        // contact shadows, the mirror of the floor, lamp and tree shadows, moonlight shafts
        (desktop.heavy, phone.heavy) ==== ((HeavyEffects.On, HeavyEffects.Off)),
        Result.assert(phone.moonShadow < desktop.moonShadow && isPowerOfTwo(phone.moonShadow)).log("moon shadow"),
        Result.assert(phone.fireShadow === 0 && isPowerOfTwo(desktop.fireShadow)).log("fire shadow"),
        Result.assert(phone.pixelRatio < desktop.pixelRatio && phone.pixelRatio >= 1.0).log("pixel ratio"),
        Result.assert(phone.samples === 0 && phone.minorLamps === MinorLamps.Off).log("samples and small lamps"),
      )
    )
  }
}
