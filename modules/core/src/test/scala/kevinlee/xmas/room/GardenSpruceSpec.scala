package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.model.Vec3

object GardenSpruceSpec extends Properties {

  override def tests: List[Test] = List(
    example("the garden has 7 spruces at the places of the old conifers, and 2 of them are young", sites),
    example("the tip of a bough follows its yaw and its pitch", tip),
    example("each spruce has boughs in whorls from near the ground to its top", whorls),
    example("a low bough hangs down and a bough at the top points up", pitch),
    example("a low bough is longer than a bough at the top, and no bough is longer than the tree is wide", reach),
    example("with the load of the app each bough has snow on it", loadOfTheApp),
    example("a light load leaves some boughs with no snow", lightLoad),
    property("more snow makes the low boughs hang lower", loadBends),
    property("more snow covers more of a bough and is deeper", loadCovers),
    example("the same seed gives the same spruces", sameSeed),
    property("the outline of a bough is 0 at its root and at its tip, and it is never wider than 1", outline),
    property("a bough hangs lower along its length, down to its tip", sag),
  )

  private val spruces: Vector[GardenSpruce] = GardenSpruce.layout(GardenSpruce.Seed, GardenSnow.Load)

  /** The height of the root of a bough on its tree, from 0 (the ground) to 1 (the top). */
  private def heightOn(tree: GardenSpruce, bough: SpruceBough): Double = (bough.root.y - tree.foot.y) / tree.height

  private val genLoad: Gen[Double] = Gen.double(Range.linearFrac(0.0, 1.0))

  def sites: Result = {
    val young = spruces.filter(_.height < 3.4)
    Result.all(
      List(
        spruces.length ==== 7,
        spruces.map(tree => (tree.foot.x, tree.foot.z)).toList ==== GardenSpruce.Sites.map(site => (site.x, site.z)),
        Result.assert(spruces.forall(_.foot.y === Garden.Ground)).log("each spruce stands on the ground outside"),
        young.length ==== 2,
        // From the room only the lowest 3 m of a near tree show, so a young spruce shows its top.
        Result.assert(spruces.exists(_.height > 5.0)).log(s"heights: ${spruces.map(_.height)}"),
      )
    )
  }

  def tip: Result = {
    val root                                                      = Vec3(1.0, 2.0, 3.0)
    def tipIs(yaw: Double, pitch: Double, expected: Vec3): Result = {
      val at = SpruceBough(root, yaw, pitch, roll = 0.0, length = 2.0, width = 0.5, snow = none[Double]).tip
      Result.assert(at.distanceTo(expected) < 1e-9).log(s"yaw $yaw, pitch $pitch: $at")
    }
    Result.all(
      List(
        tipIs(yaw = 0.0, pitch = 0.0, Vec3(3.0, 2.0, 3.0)),
        // A positive yaw turns the bough to -z.
        tipIs(yaw = math.Pi / 2.0, pitch = 0.0, Vec3(1.0, 2.0, 1.0)),
        tipIs(yaw = 0.0, pitch = math.Pi / 2.0, Vec3(1.0, 4.0, 3.0)),
      )
    )
  }

  def whorls: Result =
    Result.all(
      spruces.toList.map { tree =>
        val heights = tree.boughs.map(heightOn(tree, _))
        Result
          .assert(
            tree.boughs.length >= 60 && tree.boughs.length <= 260 &&
              heights.min < 0.2 && heights.min > 0.05 && heights.max > 0.9 && heights.max <= 1.0
          )
          .log(s"${tree.boughs.length} boughs from ${heights.min} to ${heights.max}")
      }
    )

  def pitch: Result =
    Result.all(
      spruces.toList.map { tree =>
        val low  = tree.boughs.filter(heightOn(tree, _) < 0.3).map(_.pitch)
        val high = tree.boughs.filter(heightOn(tree, _) > 0.9).map(_.pitch)
        Result
          .assert(low.forall(_ < 0.0) && high.forall(_ > 0.3))
          .log(s"low: ${low.max}, high: ${high.min}")
      }
    )

  def reach: Result =
    Result.all(
      spruces.toList.map { tree =>
        def mean(values: Vector[Double]): Double = values.sum / values.length.toDouble
        val low                                  = mean(tree.boughs.filter(heightOn(tree, _) < 0.3).map(_.length))
        val high                                 = mean(tree.boughs.filter(heightOn(tree, _) > 0.8).map(_.length))
        val far = tree.boughs.map(bough => math.hypot(bough.tip.x - tree.foot.x, bough.tip.z - tree.foot.z)).max
        Result
          .assert(low > high * 2.0 && far <= tree.radius * 1.6 && tree.radius < tree.height * 0.35)
          .log(s"low $low, high $high, far $far, radius ${tree.radius}, height ${tree.height}")
      }
    )

  def loadOfTheApp: Result =
    Result.all(
      List(
        GardenSnow.Load ==== 0.75,
        Result.assert(spruces.forall(_.boughs.forall(_.snow.isDefined))).log("a bough with no snow"),
        Result
          .assert(spruces.forall(_.boughs.forall(_.snow.forall(scale => scale >= 0.9 && scale <= 1.06))))
          .log("the size of a heap"),
      )
    )

  def lightLoad: Result = {
    val light = GardenSpruce.layout(GardenSpruce.Seed, 0.0).flatMap(_.boughs)
    val bare  = light.count(_.snow.isEmpty).toDouble / light.length.toDouble
    Result.assert(bare > 0.3 && bare < 0.6).log(s"$bare of the boughs have no snow")
  }

  def loadBends: Property =
    for {
      a <- genLoad.forAll
      b <- genLoad.forAll
    } yield {
      val (less, more)                         = if (a <= b) (a, b) else (b, a)
      def lowest(load: Double): Vector[Double] =
        GardenSpruce.layout(GardenSpruce.Seed, load).flatMap(tree => tree.boughs.take(8).map(_.pitch))
      Result
        .assert(lowest(more).zip(lowest(less)).forall { case (heavy, light) => heavy <= light })
        .log(s"$less and $more")
    }

  def loadCovers: Property =
    for {
      a <- genLoad.forAll
      b <- genLoad.forAll
    } yield {
      val (less, more) = if (a <= b) (a, b) else (b, a)
      Result
        .assert(
          GardenSpruce.snowCover(more) >= GardenSpruce.snowCover(less) &&
            GardenSpruce.snowDepth(more) >= GardenSpruce.snowDepth(less) &&
            GardenSpruce.snowStart(more) <= GardenSpruce.snowStart(less) &&
            GardenSpruce.snowCover(less) > 0.0 && GardenSpruce.snowCover(more) <= 1.0 &&
            GardenSpruce.snowDepth(less) > 0.0
        )
        .log(s"$less and $more")
    }

  def sameSeed: Result =
    Result.all(
      List(
        GardenSpruce.layout(GardenSpruce.Seed, GardenSnow.Load) ==== spruces,
        Result
          .assert(GardenSpruce.layout(GardenSpruce.Seed + 1, GardenSnow.Load) =!= spruces)
          .log("another seed gives other spruces"),
      )
    )

  def outline: Property =
    for {
      t <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
    } yield Result.all(
      List(
        Result.assert(GardenSpruce.outline(t) >= 0.0 && GardenSpruce.outline(t) <= 1.0).log(s"at $t"),
        Result.assert(GardenSpruce.outline(0.0) < 1e-9 && GardenSpruce.outline(1.0) < 1e-6).log("the 2 ends"),
        Result.assert(GardenSpruce.outline(0.4) > 0.9).log("the widest part"),
      )
    )

  def sag: Property =
    for {
      a <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
      b <- Gen.double(Range.linearFrac(0.0, 1.0)).forAll
    } yield {
      val (near, far) = if (a <= b) (a, b) else (b, a)
      Result
        .assert(GardenSpruce.sag(far) <= GardenSpruce.sag(near) && GardenSpruce.sag(0.0) === 0.0)
        .log(s"$near: ${GardenSpruce.sag(near)}, $far: ${GardenSpruce.sag(far)}")
    }
}
