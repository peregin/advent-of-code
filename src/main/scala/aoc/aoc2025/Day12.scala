package aoc.aoc2025

import scala.collection.mutable

object Day12 extends aoc.Aoc("aoc2025/input12.txt", identity):

  private case class Orientation(cells: Vector[(Int, Int)], width: Int, height: Int):
    val area: Int = cells.length

  private case class Shape(index: Int, orientations: Vector[Orientation]):
    val area: Int = orientations.head.area

  private case class Region(width: Int, height: Int, counts: Vector[Int])

  private val shapeHeader = raw"(\d+):".r
  private val regionHeader = raw"(\d+)x(\d+):\s*(.*)".r

  private val (shapes, regions) = parseInput(input)

  private def parseInput(lines: List[String]): (Vector[Shape], List[Region]) =
    val firstRegionIdx = lines.indexWhere {
      case regionHeader(_, _, _) => true
      case _ => false
    }
    val shapeSection =
      if firstRegionIdx == -1 then lines
      else lines.take(firstRegionIdx)
    val regionSection =
      if firstRegionIdx == -1 then Nil
      else lines.drop(firstRegionIdx)

    val rawShapes = mutable.Map.empty[Int, Vector[String]]
    var i = 0
    while i < shapeSection.length do
      shapeSection(i) match
        case shapeHeader(idxStr) =>
          val idx = idxStr.toInt
          i += 1
          val rows = mutable.ListBuffer.empty[String]
          while i < shapeSection.length && shapeSection(i).nonEmpty do
            rows += shapeSection(i)
            i += 1
          rawShapes(idx) = rows.toVector
        case "" =>
          i += 1
        case other =>
          throw new IllegalArgumentException(s"Unexpected line in shape section: '$other'")
    end while

    val maxShapeIdx = rawShapes.keys.maxOption.getOrElse(-1)
    val shapes = (0 to maxShapeIdx).map { idx =>
      val rows = rawShapes.getOrElse(idx, throw new IllegalArgumentException(s"Missing shape $idx"))
      buildShape(idx, rows)
    }.toVector

    val regions = regionSection.flatMap {
      case regionHeader(wStr, hStr, rest) =>
        val counts =
          if rest.trim.isEmpty then Vector.empty
          else rest.trim.split("\\s+").toVector.map(_.toInt)
        Some(Region(wStr.toInt, hStr.toInt, counts))
      case "" => None
      case other => throw new IllegalArgumentException(s"Unexpected line in region section: '$other'")
    }

    (shapes, regions)
  end parseInput

  private def buildShape(idx: Int, rows: Vector[String]): Shape =
    val cells = for
      y <- rows.indices.toVector
      row = rows(y)
      x <- row.indices
      if row(x) == '#'
    yield (x, y)
    if cells.isEmpty then throw new IllegalArgumentException(s"Shape $idx contains no filled cells")
    Shape(idx, generateOrientations(cells))

  private def generateOrientations(points: Vector[(Int, Int)]): Vector[Orientation] =
    val seen = mutable.Set.empty[Vector[(Int, Int)]]
    val orientations = mutable.ListBuffer.empty[Orientation]

    def normalize(pts: Vector[(Int, Int)]): Vector[(Int, Int)] =
      val minX = pts.map(_._1).min
      val minY = pts.map(_._2).min
      pts.map { case (x, y) => (x - minX, y - minY) }
        .sortBy((x, y) => (y, x))

    def rotate90(pts: Vector[(Int, Int)]): Vector[(Int, Int)] =
      pts.map { case (x, y) => (-y, x) }

    def flipX(pts: Vector[(Int, Int)]): Vector[(Int, Int)] =
      pts.map { case (x, y) => (-x, y) }

    val seeds = List(points, flipX(points))
    for seed <- seeds do
      var rotated = seed
      for _ <- 0 until 4 do
        val norm = normalize(rotated)
        if seen.add(norm) then
          val width = norm.map(_._1).max + 1
          val height = norm.map(_._2).max + 1
          orientations += Orientation(norm, width, height)
        rotated = rotate90(rotated)
    orientations.toVector

  private def canFit(region: Region): Boolean =
    val shapesToPlace = region.counts.zipWithIndex.flatMap { case (count, idx) =>
      if count <= 0 then Nil
      else
        val shape = shapes.lift(idx).getOrElse(throw new IllegalArgumentException(s"Missing shape $idx for region"))
        List.fill(count)(shape)
    }.sortBy(shape => (-shape.area, -shape.orientations.length))

    val totalArea = shapesToPlace.map(_.area).sum
    if totalArea > region.width * region.height then return false

    val suffixArea = Array.ofDim[Int](shapesToPlace.length + 1)
    for i <- shapesToPlace.indices.reverse do
      suffixArea(i) = suffixArea(i + 1) + shapesToPlace(i).area

    val board = Array.fill(region.width * region.height)(false)

    def firstEmptyCell(): Int =
      var idx = 0
      while idx < board.length && board(idx) do idx += 1
      if idx == board.length then -1 else idx

    def canPlace(orient: Orientation, originX: Int, originY: Int): Boolean =
      orient.cells.forall { case (dx, dy) =>
        val x = originX + dx
        val y = originY + dy
        val pos = y * region.width + x
        !board(pos)
      }

    def setCells(orient: Orientation, originX: Int, originY: Int, value: Boolean): Unit =
      orient.cells.foreach { case (dx, dy) =>
        val pos = (originY + dy) * region.width + (originX + dx)
        board(pos) = value
      }

    def backtrack(idx: Int, filled: Int): Boolean =
      if idx == shapesToPlace.length then true
      else if suffixArea(idx) > region.width * region.height - filled then false
      else
        val anchor = firstEmptyCell()
        if anchor == -1 then false
        else
          val anchorX = anchor % region.width
          val anchorY = anchor / region.width
          val shape = shapesToPlace(idx)
          var success = false
          var orientIdx = 0
          while orientIdx < shape.orientations.length && !success do
            val orient = shape.orientations(orientIdx)
            val seenOrigins = mutable.HashSet.empty[(Int, Int)]
            var cellIdx = 0
            while cellIdx < orient.cells.length && !success do
              val (dx, dy) = orient.cells(cellIdx)
              val originX = anchorX - dx
              val originY = anchorY - dy
              cellIdx += 1
              if originX >= 0 && originY >= 0 &&
                originX + orient.width <= region.width &&
                originY + orient.height <= region.height &&
                seenOrigins.add((originX, originY)) &&
                canPlace(orient, originX, originY) then
                  setCells(orient, originX, originY, value = true)
                  success = backtrack(idx + 1, filled + orient.area)
                  setCells(orient, originX, originY, value = false)
            orientIdx += 1
          if !success then
            board(anchor) = true
            success = backtrack(idx, filled + 1)
            board(anchor) = false
          success

    backtrack(0, 0)

  val part1 = regions.count(canFit)
  println(s"part1: $part1")
