package kevinlee.xmas.three

import kevinlee.xmas.room.{ChristmasRoom, Garden, Snowfall}

import scala.scalajs.js

/** The winter view outside the north window of the room: the far view on 2 curved
  * backdrops (the sky with the hills and the far trees, and the moon and the stars), the street and
  * the garden as 3D models ([[ChristmasStreet]]), the snow that falls, the snow in the air that
  * makes far things paler, and the snow and the frost on the window ([[ChristmasFrost]]). It also
  * makes the picture of the painted street that the hall shows behind its front door and its
  * kitchen window.
  *
  * The look of the room tints all of it with the colour of the night sky.
  *
  * [[ChristmasSnowfall]] makes the snow that falls (issue 122).
  */
private[three] object ChristmasOutside {

  private val HZ: Double = ChristmasRoom.HalfDepth

  /** Half of the angle of the curved backdrops. */
  private val Arc: Double = 1.5

  /** The far view is this many times farther away than the painted street of the first design. */
  private val FarScale: Double = 1.8

  /** The colour of the snow in the air, before the look of the room tints it. */
  private val HazeColour: Int = 0xdde6f6

  /** The snow in the air is a flat layer in front of the houses and a curved layer in front of the
    * far view. These are their strengths for a haze of 1.
    */
  private val NearHaze: Double = 0.42
  private val FarHaze: Double  = 0.6

  /** The z of the flat layer: behind the trees of the garden and in front of the houses. */
  private val NearHazeZ: Double = -12.3

  def build(kit: ChristmasKit): Unit = {
    val scene = kit.scene

    // The painted street and its lights at night. The hall shows this picture behind its front door
    // and its kitchen window.
    val street      = kit.ctex(4096, 2048, Wrap.Clamp)(ChristmasOutsidePaint.street)
    val nightLights = kit.ctex(2048, 1024, Wrap.Clamp)(ChristmasOutsidePaint.lights)
    // Behind the north window the houses and the garden are 3D models. The far view behind them is a
    // painting with no houses. It is farther away than the painted street was, so that the houses
    // have room in front of it.
    val farView     = Gl.basic(js.Dynamic.literal(side = Gl.BackSide))
    val farLights   = Gl.basic(
      js.Dynamic.literal(side = Gl.BackSide, blending = Gl.AdditiveBlending, transparent = true, depthWrite = false)
    )
    farView.map = kit.ctex(4096, 2048, Wrap.Clamp)(ChristmasOutsidePaint.farView)
    farLights.map = kit.ctex(2048, 1024, Wrap.Clamp)(ChristmasOutsidePaint.farLights)
    val back        = Gl.mesh(Gl.cylinderArcGeometry(11.0, 17.0, 64, math.Pi - Arc, Arc * 2.0), farView)
    val _           = back.position.set(0.0, 5.0, -HZ - 0.4)
    val _           = back.scale.setScalar(FarScale)
    val _           = scene.add(back)
    val lightsMesh  = Gl.mesh(Gl.cylinderArcGeometry(10.9, 17.0, 64, math.Pi - Arc, Arc * 2.0), farLights)
    val _           = lightsMesh.position.copy(back.position)
    val _           = lightsMesh.scale.setScalar(FarScale)
    val _           = scene.add(lightsMesh)

    ChristmasStreet.build(kit)

    // The snow in the air. It is drawn before the other clear things and the flakes after it, so
    // that the lights of the room stay in front of both.
    val haze = Gl.basic(js.Dynamic.literal(transparent = true, depthWrite = false, opacity = Snowfall.Haze * NearHaze))
    val farHaze   = Gl.basic(
      js.Dynamic
        .literal(transparent = true, depthWrite = false, opacity = Snowfall.Haze * FarHaze, side = Gl.BackSide)
    )
    val nearLayer = Gl.mesh(Gl.planeGeometry(60.0, 16.0), haze)
    val _         = nearLayer.position.set(0.0, Garden.Ground + 7.6, NearHazeZ)
    nearLayer.renderOrder = -2
    val _         = scene.add(nearLayer)
    val farLayer  = Gl.mesh(Gl.cylinderArcGeometry(10.8, 17.0, 48, math.Pi - Arc, Arc * 2.0), farHaze)
    val _         = farLayer.position.copy(back.position)
    val _         = farLayer.scale.setScalar(FarScale)
    farLayer.renderOrder = -2
    val _         = scene.add(farLayer)

    ChristmasFrost.build(kit)

    // the snow that falls
    ChristmasSnowfall.build(kit, Snowfall.Space, Snowfall.Seed)

    val tint = Gl.colourOf(0xffffff)
    kit.onLook { look =>
      val _ = tint.setRGB(look.sky.red, look.sky.green, look.sky.blue)
      kit.outsideBack.map = street
      val _ = kit.outsideBack.color.copy(tint)
      kit.outsideBack.needsUpdate = true
      kit.outsideLights.map = nightLights
      kit.outsideLights.opacity = 1.0
      kit.outsideLights.needsUpdate = true
      val _ = farView.color.copy(tint)
      // the snow in the air has the colour of the sky near the ground
      val _ = haze.color.set(HazeColour).multiply(tint).multiplyScalar(1.5)
      val _ = farHaze.color.copy(haze.color)
    }
  }
}
