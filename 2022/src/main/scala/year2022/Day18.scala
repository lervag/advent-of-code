package year2022

import scala.io.Source
import scala.collection.mutable

case class Point(x: Int, y: Int, z: Int)

val tripletRegex = """(\d+),(\d+),(\d+)""".r
val example = Vector(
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

//     (1,1) (1,2) (2,1) (2,2)
//
//      x x x x
//      _ _ _ _
//    x| | | | |x
//      _ _ _ _
//    x| |o|o| |x
//      _ _ _ _
//    x| | | | |x
//      _ _ _ _
//      x x x x
//
//     4
//     +4 - 2
//     +4 - 2
//     +4 - 2
//     +4 - 2
//     +4 - 4 - 4

def day18: Unit = {
  // val input = example
  val input: Vector[Point] = Source
    .fromFile("inputs/day-18")
    .getLines
    .map { line =>
      line match {
        case tripletRegex(a, b, c) => Point(a.toInt, b.toInt, c.toInt)
        case _ => Point(0, 0, 0)
      }
    }
    .toVector

  var n = 0
  val seen: mutable.Set[Point] = mutable.Set.empty
  for (cube <- input) {
    val edges = getEdges(cube)
    val foundEdges = seen.intersect(edges)

    n += 6 - foundEdges.size * 2

    seen.add(cube)
  }

  println(f"Part 1: ${n}")
  println(f"Part 2: ...")
  // example answers: 64
}

def getEdges(p: Point): Set[Point] =
  Set(
    p.copy(x = p.x + 1),
    p.copy(x = p.x - 1),
    p.copy(y = p.y + 1),
    p.copy(y = p.y - 1),
    p.copy(z = p.z + 1),
    p.copy(z = p.z - 1)
  )
