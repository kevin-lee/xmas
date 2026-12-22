package kevinlee.xmas.room

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*

object OrnamentPlanSpec extends Properties {

  override def tests: List[Test] = List(
    example("the tree has 57 ornaments, and it has each kind", eachKind),
    example("the same kind never hangs next to itself in a row", mixed),
    example("the big ornaments do not touch each other", apart),
    example("each ornament hangs at the outside of the branches, between the skirt and the star", onTheTree),
  )

  def eachKind: Result = Result.all(
    List(
      OrnamentPlan.all.length ==== 57,
      OrnamentPlan.all.map(_.kind).distinct.length ==== OrnamentKind.values.length,
    )
  )

  def mixed: Result = {
    val (_, rows) = OrnamentPlan.Rows.foldLeft((OrnamentPlan.all, List.empty[List[HungOrnament]])) {
      case ((left, done), (_, count)) => (left.drop(count), left.take(count) :: done)
    }
    Result.all(rows.map { row =>
      Result.assert(row.zip(row.drop(1)).forall { case (a, b) => a.kind =!= b.kind }).log(row.map(_.kind).toString)
    })
  }

  def apart: Result = Result.all(
    OrnamentPlan.all.combinations(2).toList.collect {
      case List(a, b) =>
        Result.assert(a.middle.distanceTo(b.middle) > a.size + b.size).log(a.show + " " + b.show)
    }
  )

  def onTheTree: Result = Result.all(OrnamentPlan.all.map { ornament =>
    val at = ornament.middle
    Result
      .assert(!TreeShape.inside(at) && at.y > 0.15 && at.y < TreeShape.Top && math.hypot(at.x, at.z) < 1.2)
      .log(ornament.show)
  })
}
