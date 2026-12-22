package kevinlee.xmas.room

import kevinlee.xmas.model.Vec3

/** A surface of triangles. `triangles` has 3 indexes of `positions` for each triangle. The corners
  * of a triangle go against the clock for an eye that looks at the outer side.
  */
final case class Mesh(positions: Vector[Vec3], normals: Vector[Vec3], triangles: Vector[Int])

object Mesh {

  val empty: Mesh = Mesh(Vector.empty, Vector.empty, Vector.empty)

  /** All meshes as one mesh. */
  def concat(meshes: List[Mesh]): Mesh = {
    val positions = Vector.newBuilder[Vec3]
    val normals   = Vector.newBuilder[Vec3]
    val triangles = Vector.newBuilder[Int]
    val _         = meshes.foldLeft(0) { (offset, mesh) =>
      positions ++= mesh.positions
      normals ++= mesh.normals
      triangles ++= mesh.triangles.map(_ + offset)
      offset + mesh.positions.length
    }
    Mesh(positions.result(), normals.result(), triangles.result())
  }

  extension (mesh: Mesh) {

    def ++(other: Mesh): Mesh = concat(List(mesh, other))

    /** The same mesh after `turn`, for the positions and the directions, and then moved by `offset`.
      * `turn` must be a rotation, so that the outer side stays the outer side.
      */
    def placed(turn: Vec3 => Vec3, offset: Vec3): Mesh =
      Mesh(mesh.positions.map(position => turn(position) + offset), mesh.normals.map(turn), mesh.triangles)

    /** The same triangles, with only the points that a triangle uses. */
    def compact: Mesh = {
      val used  = mesh.triangles.distinct.sorted
      val index = used.zipWithIndex.toMap
      Mesh(used.map(mesh.positions), used.map(mesh.normals), mesh.triangles.map(index))
    }
  }
}
