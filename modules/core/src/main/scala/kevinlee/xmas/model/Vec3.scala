package kevinlee.xmas.model

import cats.{Eq, Show}
import cats.derived.*
import cats.syntax.all.*

/** A point or a direction in the room. +x is east, +y is up and +z is south. */
final case class Vec3(x: Double, y: Double, z: Double) derives Eq, Show {
  def +(other: Vec3): Vec3    = Vec3(x + other.x, y + other.y, z + other.z)
  def -(other: Vec3): Vec3    = Vec3(x - other.x, y - other.y, z - other.z)
  def *(scalar: Double): Vec3 = Vec3(x * scalar, y * scalar, z * scalar)

  def length: Double = math.sqrt(x * x + y * y + z * z)

  def normalized: Vec3 = {
    val len = length
    if (len === 0.0) Vec3.zero else this * (1.0 / len)
  }

  def distanceTo(other: Vec3): Double = (this - other).length

  def lerp(target: Vec3, t: Double): Vec3 = this + ((target - this) * t)
}

object Vec3 {
  val zero: Vec3 = Vec3(0.0, 0.0, 0.0)
}
