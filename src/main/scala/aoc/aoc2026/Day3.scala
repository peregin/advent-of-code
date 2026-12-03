package aoc.aoc2026

import scala.collection.mutable

object Day3 extends aoc.Aoc("aoc2026/input3.txt", _.toArray):
  type Grid = Array[Array[Char]]
  val grid: Grid = input.toArray

  case class Coord(y: Int, x: Int):
    def +(that: Coord): Coord = Coord(this.y + that.y, this.x + that.x)
  case class Square(t: Coord, length: Int) // top left and length of the edge defining the square

  extension (g: Grid)
    def nx: Int = g.head.length
    def ny: Int = g.length
    def get(c: Coord): Char = g(c.y)(c.x)
    def set(c: Coord, v: Char): Unit = g(c.y)(c.x) = v
    def count(c: Char): Int = g.flatten.count(_ == c)
    def find(c: Char): Coord = (for {
      y <- 0 until ny
      x <- 0 until nx
      if get(Coord(y, x)) == c
    } yield Coord(y, x)).head
    def isSquare(c: Coord, l: Int): Boolean = {
      get(c) == '#' && get(c + Coord(0, l)) == '#' && get(c + Coord(l, 0)) == '#' && get(c + Coord(l, l)) == '#'
    }
    def print(marks: mutable.HashSet[Square] = mutable.HashSet.empty): Unit = {
      val checks = marks.map(_.t)
      for (y <- 0 until ny) {
        for (x <- 0 until nx) {
          val c = Coord(y, x)
          if (checks.contains(c)) {
            System.out.print("*")
          } else {
            System.out.print(get(c))
          }
        }
        println()
      }
    }

  def countSquaresWithRotation(g: Grid): Long = {
    val trees = (for {
      y <- g.indices
      x <- g(y).indices
      if g(y)(x) == '#'
    } yield Coord(y, x)).toSet

    var total = 0L
    for {
      a <- trees
      b <- trees
      // each square has exactly one clockwise edge pointing right and level or down
      if b.x > a.x && b.y >= a.y
      perpendicular = Coord(b.x - a.x, a.y - b.y)
      if trees.contains(a + perpendicular) && trees.contains(b + perpendicular)
    } total += 1
    total
  }

  //grid.print()

  val squares = mutable.HashSet[Square]()
  val res = for {
    y <- 0 until grid.ny - 1
    x <- 0 until grid.nx - 1
    c = Coord(y, x)
    r = for (l <- 1 to math.min(grid.ny - y - 1, grid.nx - x - 1)) {
      if (grid.isSquare(c, l)) {
        squares.add(Square(c, l))
      }
    }
  } yield true

  //println(s"res: $squares")
  //grid.print(squares)

  println(s"res: ${squares.size}") // 292
  println(s"Part 2: ${countSquaresWithRotation(grid)}") // 1021
