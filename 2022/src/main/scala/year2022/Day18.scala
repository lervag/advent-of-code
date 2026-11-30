package year2022

import scala.annotation.tailrec
import scala.io.Source
import scala.collection.immutable.Queue

case class Point(x: Int, y: Int, z: Int)

val tripletRegex = """(\d+),(\d+),(\d+)""".r
val example = Set(
  Point(2, 2, 2),
  Point(1, 2, 2),
  Point(3, 2, 2),
  Point(2, 1, 2),
  Point(2, 3, 2),
  Point(2, 2, 1),
  Point(2, 2, 3),
  Point(2, 2, 4),
  Point(2, 2, 6),
  Point(1, 2, 5),
  Point(3, 2, 5),
  Point(2, 1, 5),
  Point(2, 3, 5)
)

def day18: Unit = {
  // val cubes = example
  val cubes: Set[Point] = Source
    .fromFile("inputs/day-18")
    .getLines
    .collect { case tripletRegex(a, b, c) => Point(a.toInt, b.toInt, c.toInt) }
    .toSet

  val allFaces = countFaces(cubes)
  println(s"Part 1: ${allFaces}")
  // example answer: 64

  val bubbles: Set[Point] = getBubbles(cubes)
  val innerFaces = countFaces(bubbles)
  println(s"Part 2: ${allFaces - innerFaces}")
  // example answer: 58
}

def countFaces(cubes: Set[Point]): Int =
  cubes.iterator.map(c => getNeighbours(c).count(n => !cubes(n))).sum

def getNeighbours(p: Point): Seq[Point] =
  Seq(
    p.copy(x = p.x + 1),
    p.copy(x = p.x - 1),
    p.copy(y = p.y + 1),
    p.copy(y = p.y - 1),
    p.copy(z = p.z + 1),
    p.copy(z = p.z - 1)
  )

def getBubbles(cubes: Set[Point]): Set[Point] =
  // Bounding box padded by 1, so the outer shell is guaranteed empty
  val (minX, maxX) = (cubes.map(_.x).min - 1, cubes.map(_.x).max + 1)
  val (minY, maxY) = (cubes.map(_.y).min - 1, cubes.map(_.y).max + 1)
  val (minZ, maxZ) = (cubes.map(_.z).min - 1, cubes.map(_.z).max + 1)

  def inBounds(p: Point): Boolean =
    p.x >= minX && p.x <= maxX &&
      p.y >= minY && p.y <= maxY &&
      p.z >= minZ && p.z <= maxZ

  @tailrec
  def fill(queue: Queue[Point], outside: Set[Point]): Set[Point] =
    queue.dequeueOption match
      case None => outside
      case Some((p, rest)) =>
        val next =
          getNeighbours(p).filter(n => inBounds(n) && !cubes(n) && !outside(n))
        fill(rest.enqueueAll(next), outside ++ next)

  val start = Point(minX, minY, minZ)
  val outside = fill(Queue(start), Set(start))

  for
    x <- (minX to maxX).toSet
    y <- minY to maxY
    z <- minZ to maxZ
    p = Point(x, y, z)
    if !cubes(p) && !outside(p)
  yield p
