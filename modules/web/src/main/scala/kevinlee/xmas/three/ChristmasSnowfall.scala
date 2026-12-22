package kevinlee.xmas.three

import kevinlee.xmas.room.{SnowSpace, Snowfall}

import scala.scalajs.js
import scala.scalajs.js.typedarray.Float32Array

/** Snow that falls in one space outside the room (issue 122): north of the room,
  * or behind the front door and the kitchen window of the hall.
  *
  * The graphics card moves the flakes (`ChristmasShaders.SnowVertex`), so the script does no work
  * for a flake in a frame. `Snowfall` has the spaces, the number of the flakes and their values.
  * The look of the room tints the flakes with the colour of the night sky.
  */
private[three] object ChristmasSnowfall {

  /** The light that a street lamp adds to a flake next to it. It is brighter than white, so that the bloom shows it. */
  private val LampLight: (Double, Double, Double) = (3.4, 2.1, 0.85)

  /** The flakes are this much brighter than the colour of the night sky, so that they show in the dark. */
  private val Bright: Double = 2.4

  /** Builds the snowfall of a space. A device gets the number of flakes of its quality. */
  def build(kit: ChristmasKit, space: SnowSpace, seed: Int): Unit = {
    val flakes                         = Snowfall.flakesIn(space, seed, Snowfall.countIn(space, kit.quality))
    val positions                      = new Float32Array(flakes.length * 3)
    val seeds                          = new Float32Array(flakes.length * 4)
    flakes.zipWithIndex.foreach {
      case (flake, i) =>
        positions(i * 3) = flake.place.x.toFloat
        positions(i * 3 + 1) = flake.place.y.toFloat
        positions(i * 3 + 2) = flake.place.z.toFloat
        seeds(i * 4) = flake.phase.toFloat
        seeds(i * 4 + 1) = flake.speed.toFloat
        seeds(i * 4 + 2) = flake.size.toFloat
        seeds(i * 4 + 3) = flake.bright.toFloat
    }
    val geometry                       = Gl.bufferGeometry()
    val _                              = geometry.setAttribute("position", Gl.floatAttribute(positions, 3))
    val _                              = geometry.setAttribute("aSeed", Gl.floatAttribute(seeds, 4))
    def value(of: js.Any): js.Dynamic  = js.Dynamic.literal(value = of)
    val (lampRed, lampGreen, lampBlue) = LampLight
    val uniforms                       = js
      .Dynamic
      .literal(
        uTime = value(0.0),
        uSize = value(Snowfall.Size),
        uSpeed = value(Snowfall.Speed),
        uWind = value(Snowfall.Wind),
        uScale = value(kit.pixelHeight / 2.0),
        uMap = value(kit.glowTexture),
        uTop = value(space.top),
        uHeight = value(space.height),
        uWest = value(space.west),
        uWidth = value(space.width),
        uColor = value(Gl.colourOf(0xffffff)),
        uLamps = value(js.Array(Snowfall.Lamps.map(Gl.vector)*)),
        uLampColor = value(Gl.colourRgb(lampRed, lampGreen, lampBlue)),
      )
    val material                       = Gl.shader(
      js.Dynamic
        .literal(
          uniforms = uniforms,
          vertexShader = ChristmasShaders.SnowVertex,
          fragmentShader = ChristmasShaders.SnowFragment,
          transparent = true,
          depthWrite = false,
        )
    )
    val fall                           = Gl.points(geometry, material)
    fall.frustumCulled = false
    // The flakes are drawn after the snow in the air and before the other clear things, so that the
    // lights of the room stay in front of them.
    fall.renderOrder = -1
    val _                              = kit.scene.add(fall)

    val tint = Gl.colourOf(0xffffff)
    kit.onLook { look =>
      val _ = tint.setRGB(look.sky.red, look.sky.green, look.sky.blue)
      val _ = uniforms.uColor.value.set(0xffffff).multiply(tint).multiplyScalar(Bright)
    }
    kit.onFrame { (seconds, _, _) =>
      uniforms.uTime.value = seconds
      // The size of a flake on the page follows the height of the canvas.
      uniforms.uScale.value = kit.pixelHeight / 2.0
    }
  }
}
