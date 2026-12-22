package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object TreeBoughsSpec extends Properties {

  override def tests: List[Test] = List(
    example("the tree has 17 layers, and a lower layer has more branches", layers),
    example("each branch has a limb of wood, a sprig at its tip and sprigs at its 2 sides", branchParts),
    example("the same seed gives the same tree", sameSeed),
    example("no sprig goes far out of the outline of the tree, so the ornaments still fit", insideOutline),
    example("the sprigs near the trunk are darker than the sprigs at the tips", darkInside),
    example("each limb starts near the trunk and ends inside the tree", limbsInside),
  )

  private val boughs: TreeBoughs = TreeBoughs.layout(TreeBoughs.Seed)

  private def radius(sprig: BoughSprig): Double = math.hypot(sprig.position.x, sprig.position.z)

  /** The outline of the tree at a height above the floor. */
  private def outline(height: Double): Double =
    TreeShape.radiusAt((height - TreeShape.Base) / (TreeShape.Top - TreeShape.Base))

  def layers: Result = {
    val counts = (0 until TreeBoughs.Layers).toList.map(TreeBoughs.branchesOf)
    Result.all(
      List(
        TreeBoughs.Layers ==== 17,
        Result
          .assert(counts.sliding(2).forall { pair =>
            pair.headOption.exists(first => pair.lastOption.exists(_ <= first))
          })
          .log(s"branches of each layer from the floor up: $counts"),
        counts.headOption ==== 15.some,
        boughs.limbs.length ==== counts.sum,
      )
    )
  }

  def branchParts: Result = {
    val tips = boughs.sprigs.count(_.part === BoughPart.Tip)
    Result.all(
      List(
        // 7 more tips are the shoot at the top of the tree.
        tips ==== boughs.limbs.length + TreeBoughs.TopShoot,
        Result.assert(boughs.sprigs.count(_.part === BoughPart.Side) >= boughs.limbs.length * 2).log("side sprigs"),
        Result.assert(boughs.sprigs.exists(_.part === BoughPart.Inner)).log("inner sprigs"),
        Result
          .assert(boughs.sprigs.length > 1200 && boughs.sprigs.length < 2400)
          .log(s"${boughs.sprigs.length} sprigs"),
      )
    )
  }

  def sameSeed: Result =
    Result.all(
      List(
        TreeBoughs.layout(TreeBoughs.Seed) ==== boughs,
        Result.assert(TreeBoughs.layout(TreeBoughs.Seed + 1) =!= boughs).log("another seed gives another tree"),
      )
    )

  def insideOutline: Result = {
    // The end of a sprig, on the floor plan. A sprig is `length` long and points along its yaw.
    val outside = boughs.sprigs.filter { sprig =>
      val reach = radius(sprig) + sprig.length * math.cos(sprig.tilt) *
        math.max(0.0, math.cos(sprig.yaw - (math.atan2(sprig.position.x, sprig.position.z) - math.Pi / 2.0)))
      // 0.3 m is the length of a small sprig: beads and ornaments hang 0.02 to 0.05 m out of the outline.
      reach > outline(math.max(TreeShape.Base, sprig.position.y)) + 0.3
    }
    Result.assert(outside.isEmpty).log(s"${outside.length} sprigs are out of the outline: ${outside.take(3)}")
  }

  def darkInside: Result = {
    def mean(part: BoughPart): Double = {
      val shades = boughs.sprigs.filter(_.part === part).map(_.shade)
      shades.sum / shades.length.toDouble
    }
    Result
      .assert(mean(BoughPart.Inner) < mean(BoughPart.Side) && mean(BoughPart.Side) < mean(BoughPart.Tip))
      .log(s"inner ${mean(BoughPart.Inner)}, side ${mean(BoughPart.Side)}, tip ${mean(BoughPart.Tip)}")
  }

  def limbsInside: Result = {
    val bad = boughs.limbs.filter { limb =>
      val start = math.hypot(limb.from.x, limb.from.z)
      val end   = math.hypot(limb.to.x, limb.to.z)
      !(start < end && end < outline(limb.to.y) + 0.05 && limb.radius > 0.0)
    }
    Result.assert(bad.isEmpty).log(s"${bad.length} limbs: ${bad.take(3)}")
  }
}
