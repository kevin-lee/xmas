package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.model.Vec3

object GardenTreeSpec extends Properties {

  override def tests: List[Test] = List(
    example("the garden has 3 bare trees at the places of the old ones", sites),
    example("a limb ends at its length along its direction, and its middle is half of the way", limbPoints),
    example("each limb but the trunk starts where another limb ends", joined),
    example("a limb is never thicker than the limb that it grows from", thinner),
    example("each tree forks low and is not tall, so that its limbs show in the window", lowAndWide),
    example("each tree has thick limbs and thin twigs", twigs),
    example("the same seed gives the same trees", sameSeed),
    example("with the load of the app, snow lies along the top of each thick limb that is not steep", lyingSnow),
    property("a steep limb has no snow on its top, and a limb that lies flat has snow", steepLimb),
    property("more snow on a limb is deeper", deeperSnow),
    example("with the load of the app, the wind pressed snow on one side of each trunk", pressedSnow),
    example("a light load leaves the trunks with no snow on their sides", lightLoad),
  )

  private val trees: Vector[GardenTree] = GardenTree.layout(GardenTree.Seed)

  private def near(a: Vec3, b: Vec3): Boolean = a.distanceTo(b) < 1e-9

  private def dot(a: Vec3, b: Vec3): Double = a.x * b.x + a.y * b.y + a.z * b.z

  def sites: Result =
    Result.all(
      List(
        trees.length ==== 3,
        trees.toList.flatMap(_.limbs.headOption.map(trunk => (trunk.from.x, trunk.from.z))) ====
          GardenTree.Sites.map(site => (site.x, site.z)),
        Result
          .assert(
            trees.forall(_.limbs.headOption.exists(trunk => trunk.from.y <= Garden.Ground && trunk.direction.y > 0.9))
          )
          .log("each trunk starts in the ground and grows up"),
      )
    )

  def limbPoints: Result = {
    val limb = TreeLimb(from = Vec3(1.0, 2.0, 3.0), direction = Vec3(0.0, 1.0, 0.0), length = 4.0, radius = 0.1)
    Result.all(List(limb.to ==== Vec3(1.0, 6.0, 3.0), limb.middle ==== Vec3(1.0, 4.0, 3.0)))
  }

  def joined: Result =
    Result.all(
      trees.toList.map { tree =>
        val loose = tree.limbs.drop(1).filterNot(limb => tree.limbs.exists(other => near(other.to, limb.from)))
        Result.assert(loose.isEmpty).log(s"${loose.length} limbs start in the air: ${loose.take(2)}")
      }
    )

  def thinner: Result =
    Result.all(
      trees.toList.map { tree =>
        val thicker = tree.limbs.drop(1).filter { limb =>
          tree.limbs.filter(other => near(other.to, limb.from)).exists(parent => limb.radius > parent.radius + 1e-12)
        }
        Result
          .assert(thicker.isEmpty && tree.limbs.forall(limb => limb.radius > 0.0 && limb.length > 0.0))
          .log(s"${thicker.length} limbs are thicker than their parent")
      }
    )

  def lowAndWide: Result =
    Result.all(
      trees.toList.map { tree =>
        val foot   = tree.limbs.headOption.map(_.from).getOrElse(Vec3.zero)
        val top    = tree.limbs.map(_.to.y).max - Garden.Ground
        val spread = tree.limbs.map(limb => math.hypot(limb.to.x - foot.x, limb.to.z - foot.z)).max
        val seen   = tree.limbs.count(limb => limb.to.y - Garden.Ground < 3.3).toDouble / tree.limbs.length.toDouble
        // A fork is a place where 2 or more limbs start.
        val forks  = tree.limbs.groupBy(_.from).collect { case (place, starts) if starts.length >= 2 => place.y }
        val fork   = forks.min - Garden.Ground
        Result
          .assert(top < 5.2 && top > 2.0 && spread > 1.2 && seen > 0.6 && fork < 1.4 && forks.size > 20)
          .log(s"top $top, spread $spread, part below 3.3 m $seen, first fork $fork")
      }
    )

  def twigs: Result =
    Result.all(
      trees.toList.map { tree =>
        val thick = tree.limbs.map(_.radius).max
        val thin  = tree.limbs.map(_.radius).min
        Result
          .assert(tree.limbs.length > 150 && tree.limbs.length < 700 && thick > 0.08 && thick < 0.2 && thin < 0.012)
          .log(s"${tree.limbs.length} limbs, from $thin to $thick")
      }
    )

  def sameSeed: Result =
    Result.all(
      List(
        GardenTree.layout(GardenTree.Seed) ==== trees,
        Result.assert(GardenTree.layout(GardenTree.Seed + 1) =!= trees).log("another seed gives other trees"),
      )
    )

  def lyingSnow: Result = {
    val limbs = trees.flatMap(_.limbs)
    val snow  = limbs.flatMap(limb => GardenTree.lying(limb, GardenSnow.Load).map(limb -> _))
    Result.all(
      List(
        // A limb that is not steep and that is thick enough to carry snow has snow. A fine twig has none.
        Result
          .assert(limbs.filter(limb => math.abs(limb.direction.y) < 0.8 && limb.radius > 0.008).forall { limb =>
            GardenTree.lying(limb, GardenSnow.Load).isDefined
          })
          .log("a thick limb that is not steep has no snow"),
        Result.assert(limbs.filter(_.radius < 0.004).forall(GardenTree.lying(_, GardenSnow.Load).isEmpty)).log("twigs"),
        Result.assert(snow.length >= 90).log(s"${snow.length} of ${limbs.length} limbs have snow"),
        Result
          .assert(snow.forall {
            case (limb, heap) =>
              // The snow is on the top side: its up direction is across the limb and points up.
              math.abs(dot(heap.up, limb.direction)) < 1e-9 && heap.up.y > 0.0 &&
              math.abs(heap.up.length - 1.0) < 1e-9 && heap.centre.y > limb.middle.y &&
              heap.depth > 0.0 && heap.width > limb.radius && heap.length > 0.0
          })
          .log("a heap of snow that is not on the top of its limb"),
      )
    )
  }

  private val genLimb: Gen[TreeLimb] =
    for {
      turn   <- Gen.double(Range.linearFrac(0.0, 6.28))
      rise   <- Gen.double(Range.linearFrac(-0.2, 1.0))
      radius <- Gen.double(Range.linearFrac(0.02, 0.12))
    } yield {
      val flat = math.sqrt(math.max(0.0, 1.0 - rise * rise))
      TreeLimb(Vec3(1.0, 1.0, -6.0), Vec3(math.cos(turn) * flat, rise, math.sin(turn) * flat), 0.5, radius)
    }

  def steepLimb: Property =
    for {
      limb <- genLimb.forAll
      load <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
    } yield {
      val heap = GardenTree.lying(limb, load)
      if (math.abs(limb.direction.y) > 0.92) Result.assert(heap.isEmpty).log(s"snow on a steep limb: $limb")
      else if (math.abs(limb.direction.y) < 0.6) Result.assert(heap.isDefined).log(s"no snow on a flat limb: $limb")
      else Result.success
    }

  def deeperSnow: Property =
    for {
      limb <- genLimb.map(limb => limb.copy(direction = Vec3(1.0, 0.0, 0.0))).forAll
      a    <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
      b    <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
    } yield {
      val (less, more) = if (a <= b) (a, b) else (b, a)
      (GardenTree.lying(limb, less), GardenTree.lying(limb, more)) match {
        case (Some(thin), Some(deep)) => Result.assert(deep.depth >= thin.depth).log(s"$thin, $deep")
        case other => Result.failure.log(s"a flat thick limb has snow with each load: $other")
      }
    }

  def pressedSnow: Result = {
    val trunks = trees.flatMap(_.limbs.headOption)
    val snow   = trunks.flatMap(trunk => GardenTree.pressed(trunk, GardenSnow.Load).map(trunk -> _))
    Result.all(
      List(
        snow.length ==== 3,
        Result
          .assert(snow.forall {
            case (trunk, heap) =>
              // The snow is on the side of the trunk, not on its top, and it is thin.
              math.abs(dot(heap.up, trunk.direction)) < 1e-9 && math.abs(heap.up.y) < 0.3 &&
              heap.depth < trunk.radius * 0.5 && heap.width < trunk.radius * 2.0
          })
          .log(snow.toString),
        Result
          .assert(trees.flatMap(_.limbs).filter(_.radius < 0.05).forall(GardenTree.pressed(_, GardenSnow.Load).isEmpty))
          .log("the wind presses snow only on a thick limb that grows up"),
      )
    )
  }

  def lightLoad: Result =
    Result
      .assert(trees.flatMap(_.limbs).forall(GardenTree.pressed(_, 0.3).isEmpty))
      .log("snow on a trunk with a light load")
}
