package kevinlee.xmas.room

import cats.{Eq, Show}
import cats.derived.*
import kevinlee.xmas.model.Vec3

/** The light of the Christmas Living Room. It is always night and always winter: warm lamps, the
  * moon through the north window and a strong glow.
  *
  *  - `moon` is the light of the moon: its colour, its intensity and the direction to it.
  *  - `hemiSky`, `hemiGround` and `hemiIntensity` are the soft light from above and from below.
  *  - `fill` is the light from the window panes into the room.
  *  - `sky` multiplies the red, green and blue of the painted street outside, each from 0 to 1.
  *  - `reflections` multiplies the reflections of the materials that are not metal.
  *  - `environment` is the strength of the reflection picture for the whole scene.
  *  - `lamp`, `tree`, `fire` and `glow` multiply the lamps, the lights of the tree, the fire and
  *    the halos.
  *  - `metal` multiplies the reflections of metal.
  *  - `treeOuter` multiplies the 3 lights round the tree, and `treeCore` is the strength of the
  *    light in the tree that casts the shadows of the branches. 0 is no such light.
  */
final case class ChristmasLook(
  moonColour: Int,
  moonIntensity: Double,
  moonDirection: Vec3,
  hemiSky: Int,
  hemiGround: Int,
  hemiIntensity: Double,
  fillColour: Int,
  fillIntensity: Double,
  sky: Tint,
  reflections: Double,
  exposure: Double,
  bloom: Double,
  environment: Double,
  lamp: Double,
  tree: Double,
  fire: Double,
  glow: Double,
  metal: Double,
  treeOuter: Double,
  treeCore: Double,
) derives Eq,
      Show

object ChristmasLook {

  /** The look of the first design of the room (issue 100). The room has no look of the day. */
  val Design: ChristmasLook = ChristmasLook(
    moonColour = 0x8ea6ff,
    moonIntensity = 0.8,
    moonDirection = Vec3(-0.3, 0.75, -1.0),
    hemiSky = 0x39405e,
    hemiGround = 0x2a1a10,
    hemiIntensity = 0.11,
    fillColour = 0x7f96d8,
    fillIntensity = 1.5,
    sky = Tint(0.22, 0.28, 0.48),
    reflections = 0.22,
    exposure = 1.02,
    bloom = 0.44,
    environment = 0.07,
    lamp = 1.0,
    tree = 1.0,
    fire = 1.0,
    glow = 1.0,
    metal = 1.0,
    treeOuter = 1.0,
    treeCore = 0.0,
  )

  /** Low-key light: less light from everywhere, so that the room has pools of light and dark
    * corners. The lamps, the lights of the tree and the halos are stronger, and the camera lets
    * more light in.
    */
  def lowKey(look: ChristmasLook): ChristmasLook =
    look.copy(
      hemiIntensity = look.hemiIntensity * 0.3,
      fillIntensity = look.fillIntensity * 0.6,
      environment = look.environment * 0.5,
      exposure = look.exposure * 1.1,
      lamp = look.lamp * 1.15,
      tree = look.tree * 1.3,
      glow = look.glow * 1.15,
    )

  /** The reflection picture is a picture of the room itself, and not of a photo studio. That
    * picture is also a light. It is weak for matt things, because the lamps already light them. It
    * is strong for metal, because metal shows only reflections and the room is darker than a studio.
    */
  def ownReflections(look: ChristmasLook): ChristmasLook =
    look.copy(environment = 0.26, reflections = 0.8, hemiIntensity = look.hemiIntensity * 0.45, metal = 2.4)

  /** A light in the tree casts the shadows of the branches and of the gifts into the room. The 3
    * lights round the tree are weaker then.
    */
  def treeShadows(look: ChristmasLook): ChristmasLook = look.copy(treeOuter = 0.35, treeCore = 6.0)

  /** The look of the room. It is always night. A device with no heavy effects has no light in the tree. */
  def night(heavy: HeavyEffects): ChristmasLook = {
    val base = ownReflections(lowKey(Design))
    heavy match {
      case HeavyEffects.On => treeShadows(base)
      case HeavyEffects.Off => base
    }
  }
}
