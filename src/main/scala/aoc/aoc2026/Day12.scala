package aoc.aoc2026

import aoc.aoc2026.Day3.Coord

object Day12 extends aoc.Aoc("aoc2026/input12.txt", identity):

  type Grid = Array[Array[Char]]
  case class Coord(y: Int, x: Int)
  case class Schematic(room: Char, recursive: Grid, mundane: Grid)
  
  extension (g: Grid)
    def nx: Int = g.head.length
    def ny: Int = g.length
    def get(c: Coord): Char = g(c.y)(c.x)
    def set(c: Coord, v: Char): Unit = g(c.y)(c.x) = v
    // BFS
    def shortestFromLeft2Right(): Int =
      val distances = Array.fill(ny, nx)(-1)
      val queue = scala.collection.mutable.Queue.empty[Coord]
      for (y <- 0 until ny if get(Coord(y, 0)) == '.') {
        distances(y)(0) = 0
        queue.enqueue(Coord(y, 0))
      }
      val directions = List(Coord(-1, 0), Coord(1, 0), Coord(0, -1), Coord(0, 1))
      while (queue.nonEmpty) {
        val current = queue.dequeue()
        if (current.x == nx - 1) return distances(current.y)(current.x)

        directions.foreach { d =>
          val next = Coord(current.y + d.y, current.x + d.x)
          if (next.y >= 0 && next.y < ny && next.x >= 0 && next.x < nx &&
              get(next) == '.' && distances(next.y)(next.x) == -1) {
            distances(next.y)(next.x) = distances(current.y)(current.x) + 1
            queue.enqueue(next)
          }
        }
      }
      -1
    def mergeRight(o: Grid): Grid =
      require(g.length == o.length, "grids must have the same height")
      g.zip(o).map((left, right) => left ++ right)
    def mergeBottom(o: Grid): Grid = g ++ o
    def show(): Unit = {
      for (y <- 0 until ny) {
        for (x <- 0 until nx) {
          val c = Coord(y, x)
          print(get(c))
        }
        println()
      }
    }

  val groups = splitByEmptyLine(input).filter(_.nonEmpty).grouped(3).toList
  val rooms = groups.map(g => Schematic(g.head(0).drop(6).charAt(0), g(1).map(_.toCharArray).toArray, g(2).map(_.toCharArray).toArray))
    .groupMapReduce(_.room)(identity)((a, _) => a)

  def expand(o: Grid, conv: Schematic => Grid): Grid = {
    val y = o.map(l => l.map(c => conv(rooms(c)))).map(a => a.tail.foldLeft(a.head)((b, accu) => accu.mergeRight(b)))
    y.tail.foldLeft(y.head)((b, accu) => accu.mergeBottom(b))
  }

  val start = Array(Array('T'))
  // 8 recursion + mundane = 152 billion characters
  val codes = LazyList.iterate(start)(expand(_, _.recursive)).take(2).last
  //codes.show()
  println("codes are ready")
  val map = expand(codes, _.mundane)
  val res = map.shortestFromLeft2Right()
  //map.show()
  println(s"part1: $res")


