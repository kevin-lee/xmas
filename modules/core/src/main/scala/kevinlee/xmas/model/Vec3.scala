package kevinlee.xmas.model

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*

/** A point or a direction in the room. +x is east, +y is up and +z is south. */
final case class Vec3(x: Double, y: Double, z: Double) derives Eq, Show

object Vec3 {
  val zero: Vec3 = Vec3(0.0, 0.0, 0.0)

  extension (vec: Vec3) {
    def +(other: Vec3): Vec3    = Vec3(vec.x + other.x, vec.y + other.y, vec.z + other.z)
    def -(other: Vec3): Vec3    = Vec3(vec.x - other.x, vec.y - other.y, vec.z - other.z)
    def *(scalar: Double): Vec3 = Vec3(vec.x * scalar, vec.y * scalar, vec.z * scalar)

    def length: Double = math.sqrt(vec.x * vec.x + vec.y * vec.y + vec.z * vec.z)

    def normalized: Vec3 = {
      val len = vec.length
      if (len === 0.0) Vec3.zero else vec * (1.0 / len)
    }

    def distanceTo(other: Vec3): Double = (vec - other).length

    def lerp(target: Vec3, t: Double): Vec3 = vec + ((target - vec) * t)
  }
}
