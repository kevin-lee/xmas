package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.message.{
  LetterFlight,
  LetterPicture,
  MessageArea,
  MessageFont,
  MessageLayout,
  MessageLine,
  PlacedLetter,
  RoleColors,
  TextRole
}
import kevinlee.xmas.model.{GiftCard, TextDirection, Vec3}
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js

/** The letters of the message. They come out of the gift box, float in the room and make the
  * message in front of the camera. Where a letter is at a time is in [[LetterFlight]], and where it
  * stands in the message is in [[MessageLayout]].
  *
  * The message always faces the camera, so the visitor can go round the tree and still read it.
  *
  * @param source the place in the box where the letters come from
  */
final private[three] class ChristmasLetters(kit: ChristmasKit, source: Vec3) {

  // scalafix:off DisableSyntax.asInstanceOf

  /** The material of a letter, and how much wider than high its picture is. */
  final private case class Picture(material: Obj, aspect: Double)

  /** One letter: its mesh, how much wider than high the mesh is, its place in the message, 2 random numbers for its way, and its turns on the way. */
  final private case class Letter(
    mesh: Obj,
    aspect: Double,
    place: PlacedLetter,
    chanceA: Double,
    chanceB: Double,
    spin: Double,
  )

  private val handFont: HandFont = {
    val (_, g) = kit.canvas(8, 8)
    new HandFont(g)
  }

  private val sheet: Obj = kit.group(0.0, 0.0, 0.0)
  sheet.visible = false
  kit.reflectionsHide = sheet :: kit.reflectionsHide

  private val quad: Obj = Gl.planeGeometry(1.0, 1.0)

  private val patch: Obj = {
    val mesh = Gl.mesh(
      quad,
      Gl.basic(
        js.Dynamic
          .literal(
            map = kit.ctex(64, 64, Wrap.Clamp)(LetterPaint.patch),
            color = 0x0a0402,
            transparent = true,
            depthWrite = false,
            opacity = 0.0,
          )
      ),
    )
    mesh.renderOrder = 20
    val _    = sheet.add(mesh)
    mesh
  }

  // Mutable interop state, confined to this three.js boundary.
  // scalafix:off DisableSyntax.var
  private var card: Option[GiftCard]                                    = none[GiftCard]
  private var font: MessageFont                                         = MessageFont.Default
  private var letters: Vector[Letter]                                   = Vector.empty
  private var pictures: Map[(String, TextDirection, TextRole), Picture] = Map.empty
  private var laidFor: Option[(Double, Double)]                         = none[(Double, Double)]
  private var width: Double                                             = 1.0
  private var height: Double                                            = 1.0
  // scalafix:on DisableSyntax.var

  private val right: Obj  = Gl.vector3(0.0, 0.0, 0.0)
  private val up: Obj     = Gl.vector3(0.0, 0.0, 0.0)
  private val back: Obj   = Gl.vector3(0.0, 0.0, 0.0)
  private val roll: Obj   = Gl.emptyQuaternion()
  private val turn: Obj   = Gl.emptyQuaternion()
  private val alongZ: Obj = Gl.vector3(0.0, 0.0, 1.0)
  private val alongY: Obj = Gl.vector3(0.0, 1.0, 0.0)

  /** The picture of a letter. The same letter has one picture for each of its colors in the whole message. */
  private def picture(letter: String, direction: TextDirection, role: TextRole): Picture =
    pictures.getOrElse(
      (letter, direction, role), {
        val ink      = RoleColors.message(role)
        val wide     = LetterPicture.width(handFont.measure(font)(letter))
        val texture  =
          kit.ctex(wide, LetterPicture.Height, Wrap.Clamp)(LetterPaint.letter(letter, direction, ink, font))
        // The letters write their depth. Without it, the pass that darkens corners (ambient occlusion)
        // draws the corners of the tree behind them on their faces.
        val material = Gl.basic(
          js.Dynamic.literal(map = texture, transparent = true, alphaTest = 0.4, side = Gl.DoubleSide, fog = false)
        )
        // A little brighter than white, so that the letters glow.
        val _        = material.color.setRGB(ink.glow.red, ink.glow.green, ink.glow.blue)
        val made     = Picture(material, wide.toDouble / LetterPicture.Height.toDouble)
        pictures = pictures.updated((letter, direction, role), made)
        made
      },
    )

  private def clear(): Unit = {
    letters.foreach { letter =>
      val _ = sheet.remove(letter.mesh)
    }
    letters = Vector.empty
    laidFor = none[(Double, Double)]
  }

  /** Shows the message of another card, or draws the letters again after a font arrived. */
  def write(next: Option[GiftCard], nextFont: MessageFont): Unit = {
    clear()
    pictures.values.foreach { picture =>
      val _ = picture.material.map.applyDynamic("dispose")()
      val _ = picture.material.applyDynamic("dispose")()
    }
    pictures = Map.empty
    card = next
    font = nextFont
  }

  /** The size of the picture at the distance of the message. */
  private def view(): (Double, Double) = {
    val fov  = kit.camera.fov.asInstanceOf[Double]
    val tall = 2.0 * ChristmasLetters.Distance * math.tan(math.toRadians(fov / 2.0))
    (tall * kit.camera.aspect.asInstanceOf[Double], tall)
  }

  /** Lays the message out for the size of the page, once for each size. */
  private def layOut(size: (Double, Double)): Unit =
    if (laidFor.contains(size)) ()
    else {
      clear()
      val (wide, tall) = size
      val area         = MessageArea(
        math.min(wide * ChristmasLetters.WidthPart, ChristmasLetters.MaxWidth),
        tall * ChristmasLetters.HeightPart,
        ChristmasLetters.MaxFont,
      )
      val layout       = MessageLayout.of(card.toList.flatMap(MessageLine.of), handFont.measure(font), area)
      val random       = kit.random(99)
      letters = layout
        .letters
        .map { place =>
          val painted = picture(place.letter, place.direction, place.role)
          val mesh    = Gl.mesh(quad, painted.material)
          mesh.renderOrder = 21
          mesh.frustumCulled = false
          val _       = sheet.add(mesh)
          Letter(mesh, painted.aspect, place, random.next(), random.next(), (random.next() - 0.5) * 7.0)
        }
        .toVector
      width = layout.width
      height = layout.height
      laidFor = size.some
    }

  private def vec(value: Obj): Vec3 =
    Vec3(value.x.asInstanceOf[Double], value.y.asInstanceOf[Double], value.z.asInstanceOf[Double])

  /** Puts each letter in its place at a time of the way. `seconds` is the clock of the room, for
    * the small movement of the message.
    */
  def show(clock: Double, seconds: Double): Unit = {
    sheet.visible = clock > 0.0
    if (clock > 0.0) {
      val size         = view()
      layOut(size)
      val _            = kit.camera.matrixWorld.extractBasis(right, up, back)
      val (wide, tall) = size
      val toRight      = vec(right)
      val toUp         = vec(up)
      val ahead        = vec(back) * -1.0
      val middle       =
        vec(kit.camera.position) + (ahead * ChristmasLetters.Distance) + (toUp * (tall * ChristmasLetters.Rise))
      val facing       = kit.camera.quaternion

      Gl.place(patch, middle + (ahead * 0.06))
      val _ = patch.quaternion.copy(facing)
      val _ = patch.scale.set(width * 1.9, height * 1.9, 1.0)
      patch.material.opacity = LetterFlight.message(clock) * ChristmasLetters.PatchOpacity

      // On the way out a letter goes up through the opening of the box first.
      val above = source.copy(y = source.y + 0.95)
      letters.zipWithIndex.foreach {
        case (letter, index) =>
          val stage = LetterFlight.stage(index, letters.length, letter.chanceA, clock)
          val at    = LetterFlight.swirl(index, letters.length, letter.chanceA, letter.chanceB, clock)
          val cloud =
            middle + (toRight * (at.x * wide * 0.42)) + (toUp * (at.y * tall * 0.32)) - (ahead * (at.near * 0.35))
          val bob   = 0.004 * math.sin(seconds * 1.4 + index.toDouble * 0.5)
          val home = middle + (toRight * letter.place.x) + (toUp * (letter.place.y + bob)) - (ahead * letter.place.near)
          val out  = stage.out
          val rest = 1.0 - out
          val curve = (source * (rest * rest)) + (above * (2.0 * out * rest)) + (cloud * (out * out))
          val free  = 1.0 - stage.settle
          Gl.place(letter.mesh, curve.lerp(home, stage.settle))
          val _     = roll.setFromAxisAngle(
            alongZ,
            free * (math.sin(clock * 1.3 + letter.chanceB * 9.0) * 0.55 + rest * letter.spin),
          )
          val _     = turn.setFromAxisAngle(alongY, free * math.sin(clock * 1.7 + letter.chanceA * 11.0) * 0.8)
          val _     = letter.mesh.quaternion.copy(facing).multiply(roll).multiply(turn)
          val grown = if (out > 0.0) 0.12 + 0.88 * math.min(1.0, out * 1.5) else 0.001
          val high  = letter.place.size * LetterPaint.MeshPerFont * grown
          val _     = letter.mesh.scale.set(high * letter.aspect, high, high)
      }
    } else ()
  }

  // scalafix:on DisableSyntax.asInstanceOf
}

private[three] object ChristmasLetters {

  /** The message is this far in front of the camera, in metres. The tree and the box are farther away. */
  private val Distance: Double = 1.6

  /** The part of the picture that the message can use, and how far its middle is above the middle of
    * the picture, so that the gift box below it stays free.
    */
  private val WidthPart: Double  = 0.86
  private val HeightPart: Double = 0.55
  private val Rise: Double       = 0.13

  /** The limits on a wide page. */
  private val MaxWidth: Double = 2.5
  private val MaxFont: Double  = 0.23

  private val PatchOpacity: Double = 0.66
}
