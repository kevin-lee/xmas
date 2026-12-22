package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.room.SurfaceMap
import kevinlee.xmas.three.Gl.Obj
import kevinlee.xmas.three.CanvasPaint.{blob, speckle, Ctx}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.typedarray.Float32Array

/** The small bumps and the matt places of the surfaces of the room (issue 119):
  * a normal map for wood, plaster, bricks and cloth, and a roughness map for the floor boards. The
  * maps come from the pictures that the materials already have, so a dark line of a picture is a
  * groove. The numbers of each point are pure functions in `SurfaceMap`.
  */
private[three] object ChristmasSurface {

  // scalafix:off DisableSyntax.asInstanceOf

  /** One kind of surface: its normal map, the strength of that map, its roughness map, if it has one,
    * and how many times the normal map repeats for each time that the picture repeats.
    */
  final private case class Detail(normal: Obj, scale: Double, rough: Option[Obj], repeat: Double)

  private def pixels(source: dom.html.Canvas): js.Array[Int] =
    source
      .getContext("2d")
      .asInstanceOf[Ctx]
      .getImageData(0.0, 0.0, source.width.toDouble, source.height.toDouble)
      .data
      .asInstanceOf[js.Array[Int]]

  /** The brightness of each point of a canvas, from 0 to 1. */
  private def luminance(source: dom.html.Canvas): Float32Array = {
    val data   = pixels(source)
    val result = new Float32Array(source.width * source.height)
    (0 until source.width * source.height).foreach { i =>
      result(i) = ((data(i * 4).toDouble * 0.3 + data(i * 4 + 1).toDouble * 0.59 + data(
        i * 4 + 2
      ).toDouble * 0.11) / 255.0).toFloat
    }
    result
  }

  /** A normal map from the brightness of a canvas. The picture repeats, so the points at its edges
    * look at the points of the other edge.
    */
  def normalMap(kit: ChristmasKit, source: dom.html.Canvas, strength: Double): Obj = {
    val w            = source.width
    val h            = source.height
    val heights      = luminance(source)
    val (element, g) = kit.canvas(w, h)
    val image        = g.createImageData(w.toDouble, h.toDouble)
    val out          = image.data.asInstanceOf[js.Array[Int]]
    (0 until h).foreach { y =>
      (0 until w).foreach { x =>
        val packed = SurfaceMap.normal(
          left = heights(y * w + (x + w - 1) % w).toDouble,
          right = heights(y * w + (x + 1) % w).toDouble,
          up = heights(((y + h - 1) % h) * w + x).toDouble,
          down = heights(((y + 1) % h) * w + x).toDouble,
          strength = strength,
        )
        val i      = (y * w + x) * 4
        out(i) = (packed >> 16) & 0xff
        out(i + 1) = (packed >> 8) & 0xff
        out(i + 2) = packed & 0xff
        out(i + 3) = 255
      }
    }
    g.putImageData(image, 0.0, 0.0)
    kit.dataTexture(element)
  }

  /** The roughness map of the varnished floor boards: scuffs and worn places are more matt, and the
    * gaps between the boards are matt.
    */
  private def boardRoughness(kit: ChristmasKit, boards: dom.html.Canvas): Obj = {
    val w            = boards.width
    val h            = boards.height
    val light        = luminance(boards)
    val (element, g) = kit.canvas(w, h)
    val r            = kit.random(61)
    g.fillStyle = "rgb(76,76,76)"
    g.fillRect(0.0, 0.0, w.toDouble, h.toDouble)
    (0 until 130).foreach { _ =>
      val x      = r.next() * w.toDouble
      val y      = r.next() * h.toDouble
      val radius = 30.0 + r.next() * 150.0
      val rgb    = if (r.next() < 0.62) "255,255,255" else "0,0,0"
      blob(g, x, y, radius, rgb, 0.1 + r.next() * 0.16)
    }
    g.strokeStyle = "rgba(255,255,255,0.2)"
    g.lineWidth = 1.0
    (0 until 160).foreach { _ =>
      val x      = r.next() * w.toDouble
      val y      = r.next() * h.toDouble
      val angle  = r.next() * 6.28
      val length = 20.0 + r.next() * 90.0
      g.beginPath()
      g.moveTo(x, y)
      g.lineTo(x + math.cos(angle) * length, y + math.sin(angle) * length)
      g.stroke()
    }
    val image        = g.getImageData(0.0, 0.0, w.toDouble, h.toDouble)
    val out          = image.data.asInstanceOf[js.Array[Int]]
    (0 until w * h).foreach { i =>
      val value = SurfaceMap.boardRoughness(out(i * 4), light(i).toDouble)
      out(i * 4) = value
      out(i * 4 + 1) = value
      out(i * 4 + 2) = value
    }
    g.putImageData(image, 0.0, 0.0)
    kit.dataTexture(element)
  }

  /** The heights of plaster: the strokes of the trowel, and fine grains. */
  private def plasterHeights(kit: ChristmasKit): dom.html.Canvas = {
    val (element, g) = kit.canvas(512, 512)
    val r            = kit.random(907)
    g.fillStyle = "#808080"
    g.fillRect(0.0, 0.0, 512.0, 512.0)
    g.lineCap = "round"
    (0 until 420).foreach { _ =>
      val x      = r.next() * 512.0
      val y      = r.next() * 512.0
      val angle  = r.next() * 6.28
      val length = 30.0 + r.next() * 110.0
      g.strokeStyle = if (r.next() < 0.5) "rgba(255,255,255,0.1)" else "rgba(0,0,0,0.1)"
      g.lineWidth = 4.0 + r.next() * 22.0
      g.beginPath()
      g.moveTo(x, y)
      g.quadraticCurveTo(
        x + math.cos(angle + 0.6) * length * 0.5,
        y + math.sin(angle + 0.6) * length * 0.5,
        x + math.cos(angle) * length,
        y + math.sin(angle) * length,
      )
      g.stroke()
    }
    speckle(g, 512.0, 512.0, 26000, r, 0.16)
    element
  }

  /** The heights of cloth: threads that go over and under each other. */
  private def weaveHeights(kit: ChristmasKit): dom.html.Canvas = {
    val (element, g) = kit.canvas(64, 64)
    g.fillStyle = "#606060"
    g.fillRect(0.0, 0.0, 64.0, 64.0)
    for {
      y <- 0 until 8
      x <- 0 until 8
    } {
      val over     = (x + y) % 2 === 0
      val left     = x.toDouble * 8.0
      val top      = y.toDouble * 8.0
      val gradient =
        g.createLinearGradient(left, top, left + (if (over) 8.0 else 0.0), top + (if (over) 0.0 else 8.0))
      gradient.addColorStop(0.0, "#3a3a3a")
      gradient.addColorStop(0.5, if (over) "#e8e8e8" else "#b0b0b0")
      gradient.addColorStop(1.0, "#3a3a3a")
      g.fillStyle = gradient
      g.fillRect(left, top, 8.0, 8.0)
    }
    element
  }

  private def canvasOf(texture: Obj): dom.html.Canvas = texture.image.asInstanceOf[dom.html.Canvas]

  /** Gives each material of the room that has one of the known pictures its normal map, and the floor
    * boards their roughness map. Call it after all parts of the room are built.
    */
  def apply(kit: ChristmasKit): Unit = {
    val weave   = normalMap(kit, weaveHeights(kit), 3.0)
    val boards  = canvasOf(kit.plankTexture)
    val details = List(
      kit.plankTexture     -> Detail(normalMap(kit, boards, 2.6), 0.9, boardRoughness(kit, boards).some, 1.0),
      kit.plasterTexture   -> Detail(normalMap(kit, plasterHeights(kit), 2.2), 0.55, none[Obj], 1.0),
      kit.darkBrickTexture -> Detail(normalMap(kit, canvasOf(kit.darkBrickTexture), 5.0), 1.2, none[Obj], 1.0),
      kit.knitTexture      -> Detail(normalMap(kit, canvasOf(kit.knitTexture), 4.0), 1.2, none[Obj], 1.0),
    ) ++ ChristmasWood.values.toList.map { kind =>
      val strength = if (kind === ChristmasWood.Frame) 1.2 else 2.4
      kit.woodTexture(kind) -> Detail(normalMap(kit, canvasOf(kit.woodTexture(kind)), strength), 0.6, none[Obj], 1.0)
    } ++ Plaid.values.toList.map(kind => kit.plaid(kind) -> Detail(weave, 0.7, none[Obj], 14.0))

    /** A copy of a map that repeats as the picture of the material does. */
    def like(map: Obj, picture: Obj, repeat: Double): Obj = {
      val copy = map.applyDynamic("clone")()
      val _    = copy.repeat.copy(picture.repeat).multiplyScalar(repeat)
      val _    = copy.offset.copy(picture.offset)
      copy.rotation = picture.rotation
      val _    = copy.center.copy(picture.center)
      copy.wrapS = Gl.RepeatWrapping
      copy.wrapT = Gl.RepeatWrapping
      copy.needsUpdate = true
      copy
    }

    def defined(value: js.Dynamic): Boolean = !js.isUndefined(value) && value != null // scalafix:ok DisableSyntax.null

    val done                                  = js.Array[Obj]()
    val visit: js.Function1[js.Dynamic, Unit] = obj =>
      if (!js.isUndefined(obj.material)) {
        val materials: js.Array[js.Dynamic] =
          if (js.Array.isArray(obj.material)) obj.material.asInstanceOf[js.Array[js.Dynamic]]
          else js.Array(obj.material)
        materials.foreach { material =>
          val standard =
            defined(material.isMeshStandardMaterial) && material.isMeshStandardMaterial.asInstanceOf[Boolean]
          if (standard && defined(material.map) && !defined(material.normalMap) && !done.exists(_ eq material)) {
            details.find { case (picture, _) => picture.source eq material.map.source }.foreach {
              case (_, detail) =>
                material.normalMap = like(detail.normal, material.map, detail.repeat)
                val _ = material.normalScale.set(detail.scale, detail.scale)
                detail.rough.foreach { rough =>
                  material.roughnessMap = like(rough, material.map, 1.0)
                  material.roughness = 1.0
                }
                material.needsUpdate = true
                val _ = done.push(material)
            }
          } else ()
        }
      } else ()
    val _                                     = kit.scene.traverse(visit)
  }

  // scalafix:on DisableSyntax.asInstanceOf
}
