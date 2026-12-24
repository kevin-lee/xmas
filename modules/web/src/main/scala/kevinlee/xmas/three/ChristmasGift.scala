package kevinlee.xmas.three

import cats.syntax.all.*
import kevinlee.xmas.message.{
  GiftBox,
  GiftTag,
  LetterFlight,
  LineAlign,
  MessageArea,
  MessageFont,
  MessageLayout,
  MessageLine,
  RoleColors
}
import kevinlee.xmas.i18n.Languages
import kevinlee.xmas.model.{GiftCard, PersonName}
import kevinlee.xmas.room.{ChristmasPick, GiftPlace}
import kevinlee.xmas.three.CanvasPaint.Ctx
import kevinlee.xmas.three.ChristmasPaint.Paper
import kevinlee.xmas.three.Gl.Obj

import scala.scalajs.js
import scala.scalajs.js.typedarray.Float32Array

/** The big gift box under the tree, with the name of the receiver on its tag, its glow, and the
  * letters that come out of it ([[ChristmasLetters]]).
  */
final private[three] class ChristmasGift(kit: ChristmasKit) {

  import ChristmasGift.*

  // Mutable interop state, confined to this three.js boundary.
  // scalafix:off DisableSyntax.var
  private var box: GiftBox      = GiftBox.Closed
  private var clock: Double     = 0.0
  private var tag: GiftTag      = GiftTag.of(none[PersonName], Languages.English.language)
  private var font: MessageFont = MessageFont.Default
  private var ready: Boolean    = false
  // scalafix:on DisableSyntax.var

  // --- materials -----------------------------------------------------------------------------------

  private val paper: Obj = {
    val picture = kit.paper(Paper.Stars, "#9c121c", "#e9c46a").map
    kit.stdWith(
      0xffffff,
      0.45,
      0.0,
      js.Dynamic.literal(map = picture, emissive = 0xffffff, emissiveMap = picture, emissiveIntensity = 0.2),
    )
  }

  private val ribbon: Obj = kit.stdWith(
    0xe9c46a,
    0.36,
    0.25,
    js.Dynamic
      .literal(
        side = Gl.DoubleSide,
        envMap = kit.environment,
        envMapIntensity = 0.6,
        emissive = 0xe9c46a,
        emissiveIntensity = 0.16,
      ),
  )

  private val inside: Obj =
    kit.stdWith(0xffdf9a, 0.8, 0.0, js.Dynamic.literal(emissive = 0xffb84a, emissiveIntensity = 0.4))

  // --- the box and its lid ---------------------------------------------------------------------------

  private val root: Obj = kit.group(GiftPlace.Box.x, GiftPlace.Box.y, GiftPlace.Box.z, GiftPlace.Bearing)

  /** A box of wrapping paper. The pattern has one size on all faces, also on the thin sides of the
    * lid. The lid moves, and the shadow maps of the room are drawn only once, so it casts no shadow.
    */
  private def wrapped(
    w: Double,
    h: Double,
    d: Double,
    x: Double,
    y: Double,
    z: Double,
    parent: Obj,
    shadow: Shadow
  ): Unit = {
    val mesh  = kit.box(w, h, d, paper, x, y, z, parent, shadow)
    val uv    = mesh.geometry.attributes.uv
    val faces = Vector((d, h), (d, h), (w, d), (w, d), (w, h), (w, h))
    faces.zipWithIndex.foreach {
      case ((across, along), face) =>
        (0 until 4).foreach { corner =>
          val i = face * 4 + corner
          val u = uv.getX(i).asInstanceOf[Double] // scalafix:ok DisableSyntax.asInstanceOf
          val v = uv.getY(i).asInstanceOf[Double] // scalafix:ok DisableSyntax.asInstanceOf
          val _ = uv.setXY(i, u * across / PatternSize, v * along / PatternSize)
        }
    }
  }

  private def band(w: Double, h: Double, d: Double, x: Double, y: Double, z: Double, parent: Obj): Unit = {
    val _ = kit.box(w, h, d, ribbon, x, y, z, parent, Shadow.Receive)
  }

  private def plain(w: Double, h: Double, d: Double, x: Double, y: Double, z: Double): Unit = {
    val _ = kit.box(w, h, d, inside, x, y, z, root, Shadow.Neither)
  }

  private def body(): Unit = {
    List(-1.0, 1.0).foreach { side =>
      wrapped(W, H, Wall, 0.0, H / 2.0, side * (D / 2.0 - Wall / 2.0), root, Shadow.Both)
      wrapped(Wall, H, D, side * (W / 2.0 - Wall / 2.0), H / 2.0, 0.0, root, Shadow.Both)
      band(RibbonWidth, H, 0.006, 0.0, H / 2.0, side * (D / 2.0 + 0.002), root)
      band(0.006, H, RibbonWidth, side * (W / 2.0 + 0.002), H / 2.0, 0.0, root)
      plain(W - Wall * 2.0, H - 0.02, 0.004, 0.0, H / 2.0, side * (D / 2.0 - Wall - 0.002))
      plain(0.004, H - 0.02, D - Wall * 2.0, side * (W / 2.0 - Wall - 0.002), H / 2.0, 0.0)
    }
    plain(W - Wall * 2.0, 0.01, D - Wall * 2.0, 0.0, 0.02, 0.0)
  }

  /** Light comes out of the gap below the lid. */
  private val seam: Obj = {
    val mesh = Gl.mesh(Gl.boxGeometry(W + 0.01, 0.022, D + 0.01), Gl.basic(js.Dynamic.literal(color = 0xffd890)))
    mesh.position.y = H + 0.005
    val _    = root.add(mesh)
    mesh
  }

  /** The lid turns round its back edge. */
  private val hinge: Obj = kit.group(0.0, H + 0.012, -LidDepth / 2.0, 0.0, root)
  private val lid: Obj   = kit.group(0.0, 0.0, LidDepth / 2.0, 0.0, hinge)

  private def cover(): Unit = {
    wrapped(LidWidth, 0.02, LidDepth, 0.0, LidHeight - 0.01, 0.0, lid, Shadow.Receive)
    List(-1.0, 1.0).foreach { side =>
      wrapped(LidWidth, LidHeight, 0.02, 0.0, LidHeight / 2.0, side * (LidDepth / 2.0 - 0.01), lid, Shadow.Receive)
      wrapped(0.02, LidHeight, LidDepth, side * (LidWidth / 2.0 - 0.01), LidHeight / 2.0, 0.0, lid, Shadow.Receive)
      band(RibbonWidth, LidHeight, 0.006, 0.0, LidHeight / 2.0, side * (LidDepth / 2.0 + 0.002), lid)
      band(0.006, LidHeight, RibbonWidth, side * (LidWidth / 2.0 + 0.002), LidHeight / 2.0, 0.0, lid)
    }
    band(RibbonWidth, 0.006, LidDepth, 0.0, LidHeight + 0.002, 0.0, lid)
    band(LidWidth, 0.006, RibbonWidth, 0.0, LidHeight + 0.002, 0.0, lid)
  }

  /** A flat ribbon along points in the plane of x and y. It is `ends` wide at its ends and `middle` in its middle. */
  private def strip(points: List[(Double, Double)], ends: Double, middle: Double, parent: Obj): Obj = {
    val last      = math.max(1, points.length - 1).toDouble
    val positions = points.zipWithIndex.flatMap {
      case ((x, y), i) =>
        val half = (ends + (middle - ends) * math.sin(i.toDouble / last * math.Pi)) / 2.0
        List(x, y, -half, x, y, half)
    }
    val triangles = (1 until points.length).toList.flatMap { i =>
      val k = i * 2
      List(k - 2, k - 1, k, k, k - 1, k + 1)
    }
    val geometry  = Gl.bufferGeometry()
    val _         = geometry.setAttribute("position", Gl.floatAttribute(Gl.floats(positions), 3))
    val _         = geometry.setIndex(js.Array(triangles*))
    val _         = geometry.computeVertexNormals()
    kit.add(Gl.mesh(geometry, ribbon), parent, Shadow.Receive)
  }

  /** The bow: 6 loops, 2 ends that lie on the lid, and a knot. */
  private def bow(): Unit = {
    val g = kit.group(0.0, LidHeight + 0.004, 0.0, 0.0, lid)

    def loop(length: Double, tall: Double, turn: Double, lift: Double): Unit = {
      val points = (0 to 28).toList.map { i =>
        val angle = i.toDouble / 28.0 * math.Pi * 2.0
        val along = (1.0 - math.cos(angle)) / 2.0
        (along * length, 0.012 + lift * along + math.sin(angle) * tall * (0.35 + 0.65 * along))
      }
      val mesh   = strip(points, 0.05, 0.105, g)
      mesh.rotation.y = turn
      mesh.position.y = 0.035
    }
    List(0.0, math.Pi).foreach { side =>
      loop(0.23, 0.075, side + 0.12, 0.085)
      loop(0.2, 0.065, side + 1.0, 0.06)
      loop(0.2, 0.065, side - 0.8, 0.06)
    }
    List(0.75, 2.2).foreach { angle =>
      val end = strip(List((0.0, 0.03), (0.07, 0.045), (0.15, 0.02), (0.23, 0.012), (0.29, 0.03)), 0.055, 0.085, g)
      end.rotation.y = -angle
    }
    val knot                                                                 = kit.sph(0.042, ribbon, 0.0, 0.06, 0.0, g)
    knot.scale.y = 0.85
    knot.castShadow = false
  }

  // --- the tag with the name -------------------------------------------------------------------------

  private val handFont: HandFont = {
    val (_, g) = kit.canvas(8, 8)
    new HandFont(g)
  }

  private def drawTag(g: Ctx, w: Double, h: Double): Unit = {
    val middle = w / 2.0 + 50.0
    g.fillStyle = "#f7ecd2"
    g.beginPath()
    List(
      (120.0, 12.0),
      (w - 12.0, 12.0),
      (w - 12.0, h - 12.0),
      (120.0, h - 12.0),
      (12.0, h / 2.0 + 100.0),
      (12.0, h / 2.0 - 100.0),
    ).foreach { case (x, y) => g.lineTo(x, y) }
    g.closePath()
    g.fill()
    g.strokeStyle = "#c89a3c"
    g.lineWidth = 12.0
    g.stroke()
    g.fillStyle = "#5a3420"
    g.beginPath()
    g.arc(84.0, h / 2.0, 22.0, 0.0, CanvasPaint.Tau)
    g.fill()
    g.textAlign = "center"
    g.textBaseline = "middle"
    CanvasPaint.turnText(g, tag.direction)
    g.fillStyle = "#9c5a34"
    g.font = "84px " + font.stack
    tag.above.foreach(word => g.fillText(word, middle, 108.0))
    val center = if (tag.above.isDefined) 310.0 else h / 2.0
    val layout =
      MessageLayout.of(
        List(MessageLine.of(tag.text, tag.direction, tag.role, LineAlign.Middle, 1.0, 0.0)),
        handFont.measure(font),
        MessageArea(780.0, 270.0, 230.0)
      )
    g.fillStyle = RoleColors.tag(tag.role)
    g.font = layout.font.toString + "px " + font.stack
    layout.letters.foreach { letter =>
      CanvasPaint.turnText(g, letter.direction)
      g.fillText(letter.letter, middle + letter.x, center - letter.y)
    }
  }

  private val redrawTag: () => Unit = {
    val (picture, redraw) = kit.liveTexture(1024, 512)(drawTag)
    val material          = Gl.standard(
      js.Dynamic
        .literal(
          map = picture,
          transparent = true,
          alphaTest = 0.5,
          roughness = 0.8,
          emissive = 0xffe8c0,
          emissiveMap = picture,
          emissiveIntensity = 0.34,
          side = Gl.DoubleSide,
        )
    )
    val mesh              = Gl.mesh(Gl.planeGeometry(0.58, 0.29), material)
    val _                 = mesh.position.set(0.0, H * 0.5, D / 2.0 + 0.026)
    mesh.rotation.x = -0.05
    mesh.rotation.z = 0.03
    val _                 = root.add(mesh)
    redraw
  }

  // --- the glow --------------------------------------------------------------------------------------

  private val halo: Obj = kit.glow(0xffa030, 3.1, 0.0, 0.34, -0.3, root, 0.4)
  private val core: Obj = kit.glow(0xffe2a0, 1.3, 0.0, H + 0.12, 0.0, root, 0.0)

  /** The light of the box on the rug. */
  private val pool: Obj = {
    val mesh = Gl.mesh(
      Gl.planeGeometry(2.7, 2.5),
      Gl.basic(
        js.Dynamic
          .literal(
            map = kit.glowTexture,
            color = 0xffb040,
            transparent = true,
            depthWrite = false,
            blending = Gl.AdditiveBlending,
          )
      ),
    )
    mesh.rotation.x = -math.Pi / 2.0
    mesh.position.y = 0.012
    val _    = root.add(mesh)
    mesh
  }

  private val lamp: Obj = {
    val light = Gl.pointLight("#ffbe62", 1.0, 3.2, 1.8)
    val _     = light.position.set(0.0, H + 0.5, 0.35)
    val _     = root.add(light)
    light
  }

  /** The light that goes up out of the open box. */
  private val beam: Obj = {
    val material = Gl.shader(
      js.Dynamic
        .literal(
          transparent = true,
          depthWrite = false,
          depthTest = false,
          side = Gl.DoubleSide,
          blending = Gl.AdditiveBlending,
          uniforms = js
            .Dynamic
            .literal(uK = js.Dynamic.literal(value = 0.0), uTime = js.Dynamic.literal(value = 0.0)),
          vertexShader = BeamVertex,
          fragmentShader = BeamFragment,
        )
    )
    val mesh     = Gl.mesh(Gl.cylinderGeometry(0.75, 0.3, 1.6, 40, open = true), material)
    mesh.position.y = H + 0.8
    val _        = root.add(mesh)
    mesh
  }

  /** One small light that rises round the box: its angle, its distance, its start and its speed. */
  final private case class Spark(angle: Double, distance: Double, start: Double, speed: Double)

  private val sparks: Vector[Spark] = {
    val r = kit.random(2412)
    Vector.fill(SparkCount)(
      Spark(r.next() * CanvasPaint.Tau, 0.42 + r.next() * 0.32, r.next(), 0.05 + r.next() * 0.09)
    )
  }

  private val sparkPlaces: Float32Array = new Float32Array(SparkCount * 3)

  private val sparkPoints: Obj = {
    val geometry = Gl.bufferGeometry()
    val _        = geometry.setAttribute("position", Gl.floatAttribute(sparkPlaces, 3))
    val points   = Gl.points(
      geometry,
      Gl.pointsMaterial(
        js.Dynamic
          .literal(
            map = kit.glowTexture,
            color = 0xffd890,
            size = 0.045,
            transparent = true,
            depthWrite = false,
            blending = Gl.AdditiveBlending,
          )
      ),
    )
    points.frustumCulled = false
    val _        = root.add(points)
    points
  }

  private def stepSparks(seconds: Double): Unit = {
    sparks.zipWithIndex.foreach {
      case (spark, i) =>
        val rise  = (spark.start + seconds * spark.speed) % 1.0
        val angle = spark.angle + seconds * 0.18
        sparkPlaces(i * 3) = (math.cos(angle) * spark.distance).toFloat
        sparkPlaces(i * 3 + 1) = (rise * 1.05).toFloat
        sparkPlaces(i * 3 + 2) = (math.sin(angle) * spark.distance).toFloat
    }
    sparkPoints.geometry.attributes.position.needsUpdate = true
  }

  // --- the parts together ------------------------------------------------------------------------------

  private val letters: ChristmasLetters =
    new ChristmasLetters(kit, GiftPlace.Box.copy(y = GiftPlace.Box.y + H * 0.45))

  private def clickArea(): Unit = {
    val area = Gl.mesh(Gl.boxGeometry(W + 0.16, 0.8, D + 0.16), Gl.basic(js.Dynamic.literal(visible = false)))
    area.position.y = 0.36
    val _    = root.add(area)
    kit.pick(area, ChristmasPick.Gift)
  }

  body()
  cover()
  bow()
  clickArea()
  kit.reflectionsHide = List(halo, core, pool, sparkPoints) ++ kit.reflectionsHide
  kit.onFrame((seconds, dt, _) => frame(seconds, dt))

  private def frame(seconds: Double, dt: Double): Unit = {
    clock = LetterFlight.stepped(clock, box, dt)
    val open  = LetterFlight.lid(clock)
    val hot   = if (kit.pointed.contains(ChristmasPick.Gift)) 1.0 else 0.0
    val pulse = 0.5 + 0.5 * math.sin(seconds * 2.2)

    // A closed box that waits for a click shakes a little now and then.
    val beat  = seconds % ShakeEvery
    val shake =
      if (clock <= 0.0 && ready && beat < ShakeFor)
        math.sin(beat * 42.0) * (ShakeFor - beat) * 0.022
      else 0.0
    root.rotation.z = shake
    lid.position.y = math.abs(shake) * 0.8 + (if (clock <= 0.0) hot * 0.018 else 0.0)
    hinge.rotation.x = -open * LidTurn

    seam.visible = open < 0.05
    val _ = seam
      .material
      .color
      .setRGB(1.6 + pulse * 0.9 + hot, 1.15 + pulse * 0.6 + hot * 0.7, 0.55 + pulse * 0.25 + hot * 0.3)
    pool.material.opacity = 0.42 + 0.36 * pulse + hot * 0.2
    halo.material.opacity = 0.62 + 0.3 * pulse + hot * 0.2 + open * 0.1
    core.material.opacity = open * 0.75
    lamp.intensity = 1.0 + 0.8 * pulse + hot * 0.6 + open * 0.9
    inside.emissiveIntensity = 0.4 + open * 0.5
    paper.emissiveIntensity = 0.16 + 0.12 * pulse + hot * 0.1
    beam.visible = open > 0.01
    beam.material.uniforms.uK.value = open * 0.5
    beam.material.uniforms.uTime.value = seconds
    sparkPoints.material.opacity = 0.55 + pulse * 0.25
    stepSparks(seconds)
    letters.show(clock, seconds)
  }

  // --- what the scene tells the gift --------------------------------------------------------------------

  /** Writes the tag, and puts a message into the box. */
  def write(nextTag: GiftTag, nextFont: MessageFont, ready: Boolean, card: Option[GiftCard]): Unit = {
    tag = nextTag
    font = nextFont
    this.ready = ready
    redrawTag()
    letters.write(card, font)
  }

  /** Opens or closes the box. The letters go on from where they are. */
  def turn(next: GiftBox): Unit = box = next

  /** Closes the box at once, with all letters in it. */
  def reset(): Unit = {
    box = GiftBox.Closed
    clock = 0.0
  }

  /** The end that all letters reached: the message is complete, or the closed box has all of them. */
  def settled: Option[GiftBox] = box match {
    case GiftBox.Open => Option.when(clock >= LetterFlight.Duration)(GiftBox.Open)
    case GiftBox.Closed => Option.when(clock <= 0.0)(GiftBox.Closed)
  }
}

private[three] object ChristmasGift {

  private val W: Double = GiftPlace.Width
  private val H: Double = GiftPlace.Height
  private val D: Double = GiftPlace.Depth

  private val Wall: Double        = 0.018
  private val RibbonWidth: Double = 0.105
  private val LidWidth: Double    = W + 0.05
  private val LidDepth: Double    = D + 0.05
  private val LidHeight: Double   = 0.11

  /** The pattern of the paper repeats after this length, in metres. */
  private val PatternSize: Double = 0.42

  /** How far the lid turns, in radians. A larger turn moves it into the branches. */
  private val LidTurn: Double = 1.5

  private val SparkCount: Int = 70

  /** A closed box shakes each 5 seconds, for 0.7 seconds. */
  private val ShakeEvery: Double = 5.0
  private val ShakeFor: Double   = 0.7

  private val BeamVertex: String =
    """varying vec2 vUv; varying vec3 vN; varying vec3 vV;
      |void main() {
      |  vUv = uv;
      |  vec4 mv = modelViewMatrix * vec4(position, 1.0);
      |  vN = normalize(normalMatrix * normal);
      |  vV = normalize(-mv.xyz);
      |  gl_Position = projectionMatrix * mv;
      |}""".stripMargin

  // `max` keeps the base of `pow` at 0 or more. A negative base gives invalid pixels, and the bloom
  // pass spreads them over the picture as a black area.
  private val BeamFragment: String =
    """uniform float uK, uTime; varying vec2 vUv; varying vec3 vN; varying vec3 vV;
      |void main() {
      |  float edge = pow(abs(dot(normalize(vN), normalize(vV))), 1.6);
      |  float ray = 0.75 + 0.25 * sin(vUv.x * 44.0 + uTime * 0.7) * sin(vUv.x * 19.0 - uTime * 0.4);
      |  float a = pow(max(0.0, 1.0 - vUv.y), 1.7) * edge * ray * uK;
      |  gl_FragColor = vec4(vec3(1.0, 0.76, 0.38) * a, 1.0);
      |}""".stripMargin
}
