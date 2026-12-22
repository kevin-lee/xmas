package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.model.Vec3

object SoftShapeSpec extends Properties {

  override def tests: List[Test] = List(
    property("a soft block stays inside the box of its size", insideBox),
    property("a soft block touches the 6 sides of its box", touchesBox),
    property("the surface of a soft block has no hole: each triangle uses points of the block", closed),
    property("the directions of the surface point out of the block", normalsOut),
    example("a cushion that someone sat on is lower in the middle of its top", sag),
    example("a pillow is thin at its edges", pinch),
    example("rounder edges take away more of the corners of the box", rounder),
  )

  private val genShape: Gen[SoftShape] =
    for {
      width  <- Gen.double(Range.linearFrac(0.2, 2.4))
      height <- Gen.double(Range.linearFrac(0.1, 0.8))
      depth  <- Gen.double(Range.linearFrac(0.15, 1.0))
      edge   <- Gen.double(Range.linearFrac(0.25, 1.0))
      corner <- Gen.double(Range.linearFrac(0.2, 1.0))
    } yield SoftShape.block(width, height, depth, edge, corner)

  private val Eps: Double = 1e-9

  def insideBox: Property =
    for {
      shape <- genShape.forAll
    } yield {
      val mesh = SoftShape.mesh(shape)
      Result
        .assert(mesh.positions.forall { at =>
          math.abs(at.x) <= shape.width / 2.0 + Eps && math.abs(at.y) <= shape.height / 2.0 + Eps &&
          math.abs(at.z) <= shape.depth / 2.0 + Eps
        })
        .log(s"$shape")
    }

  def touchesBox: Property =
    for {
      shape <- genShape.forAll
    } yield {
      val mesh                                = SoftShape.mesh(shape)
      def reach(part: Vec3 => Double): Double = mesh.positions.map(at => math.abs(part(at))).max
      Result.all(
        List(
          Result.assert(reach(_.x) > shape.width / 2.0 * 0.98).log(s"x ${reach(_.x)} of $shape"),
          Result.assert(reach(_.y) > shape.height / 2.0 * 0.98).log(s"y ${reach(_.y)} of $shape"),
          Result.assert(reach(_.z) > shape.depth / 2.0 * 0.98).log(s"z ${reach(_.z)} of $shape"),
        )
      )
    }

  def closed: Property =
    for {
      shape <- genShape.forAll
    } yield {
      val mesh = SoftShape.mesh(shape)
      Result.all(
        List(
          Result.assert(mesh.positions.nonEmpty && mesh.triangles.nonEmpty).log("not empty"),
          mesh.triangles.length % 3 ==== 0,
          mesh.normals.length ==== mesh.positions.length,
          Result.assert(mesh.triangles.forall(index => index >= 0 && index < mesh.positions.length)).log("indexes"),
        )
      )
    }

  def normalsOut: Property =
    for {
      shape <- genShape.forAll
    } yield {
      val mesh    = SoftShape.mesh(shape)
      val inward  = mesh.positions.zip(mesh.normals).count {
        case (at, normal) =>
          at.x * normal.x + at.y * normal.y + at.z * normal.z < -1e-6
      }
      val notUnit = mesh.normals.count(normal => math.abs(normal.length - 1.0) > 1e-6)
      Result.all(
        List(
          Result.assert(inward === 0).log(s"$inward directions point in, $shape"),
          Result.assert(notUnit === 0).log(s"$notUnit directions do not have the length 1"),
        )
      )
    }

  private def top(shape: SoftShape): Double =
    SoftShape.mesh(shape).positions.filter(at => math.hypot(at.x, at.z) < 0.02).map(_.y).max

  def sag: Result = {
    val flat = SoftShape.block(1.0, 0.2, 0.7, 0.6, 0.3)
    val sat  = flat.copy(sag = 0.03)
    Result.all(
      List(
        Result.assert(math.abs(top(flat) - 0.1) < 1e-6).log(s"flat top ${top(flat)}"),
        Result.assert(math.abs(top(sat) - 0.07) < 1e-6).log(s"top after a sit ${top(sat)}"),
      )
    )
  }

  def pinch: Result = {
    val pillow                               = SoftShape.pillow(0.46, 0.44, 0.2)
    val mesh                                 = SoftShape.mesh(pillow)
    def thickness(nearEdge: Boolean): Double =
      mesh
        .positions
        .filter { at =>
          val u = math.abs(at.x) / (pillow.width / 2.0)
          val v = math.abs(at.y) / (pillow.height / 2.0)
          if (nearEdge) math.max(u, v) > 0.9 else math.max(u, v) < 0.3
        }
        .map(at => math.abs(at.z))
        .max
    Result
      .assert(thickness(nearEdge = true) < thickness(nearEdge = false) * 0.5)
      .log(s"edge ${thickness(nearEdge = true)}, middle ${thickness(nearEdge = false)}")
  }

  def rounder: Result = {
    def corner(edge: Double): Double =
      SoftShape.mesh(SoftShape.block(1.0, 1.0, 1.0, edge, edge)).positions.map(at => at.x + at.y + at.z).max
    Result
      .assert(corner(1.0) < corner(0.5) && corner(0.5) < corner(0.25))
      .log(s"${corner(1.0)}, ${corner(0.5)}, ${corner(0.25)}")
  }
}
