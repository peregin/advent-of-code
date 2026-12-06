package aoc.aoc2026

import scala.collection.mutable

object Day6 extends aoc.Aoc("aoc2026/input6.txt", identity):

  def connections(lines: List[String]): Map[Int, Set[Int]] = {
    val edges = lines.flatMap {
      case s"$id-$neighbors" =>
        neighbors.split(",").toList.flatMap { neighbor =>
          List(id.toInt -> neighbor.toInt, neighbor.toInt -> id.toInt)
        }
    }
    edges.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap
  }

  def middle(lines: List[String]): Int = {
    val graph = connections(lines)
    val side = math.sqrt(graph.size).toInt
    require(side * side == graph.size && side % 2 == 1, "expected an odd square grid")

    // BFS from the boundary to reach center last.
    val boundary = graph.keys.filter(id => graph(id).size < 4).toList
    val queue = mutable.Queue.from(boundary)
    val visited = mutable.HashSet.from(boundary)
    var center = queue.head
    while (queue.nonEmpty) {
      center = queue.dequeue()
      graph(center).foreach { neighbor =>
        if (visited.add(neighbor)) queue.enqueue(neighbor)
      }
    }
    center
  }

  def position(lines: List[String], target: Int, anchors: Map[Int, (Int, Int)]): (Int, Int) = {
    val graph = connections(lines)
    def distances(start: Int): Map[Int, Int] = {
      val result = mutable.Map(start -> 0)
      val queue = mutable.Queue(start)
      while (queue.nonEmpty) {
        val id = queue.dequeue()
        graph(id).foreach { neighbor =>
          if (!result.contains(neighbor)) {
            result(neighbor) = result(id) + 1
            queue.enqueue(neighbor)
          }
        }
      }
      result.toMap
    }

    val corners = graph.keys.filter(id => graph(id).size == 2).toList
    require(corners.size == 4, "expected four grid corners")
    val fromFirst = distances(corners.head)
    val adjacent = corners.tail.minBy(fromFirst)
    val width = fromFirst(adjacent)
    val fromAdjacent = distances(adjacent)
    // distances from adjacent corners determine coordinates up to rotation and reflection.
    val coordinates = graph.keys.map { id =>
      val x = (fromFirst(id) - fromAdjacent(id) + width) / 2
      id -> (x, fromFirst(id) - x)
    }.toMap

    val (anchor, (anchorX, anchorY)) = anchors.head
    val candidates = for {
      swap <- List(false, true)
      signX <- List(-1, 1)
      signY <- List(-1, 1)
      transform = (id: Int) => {
        val (x, y) = coordinates(id)
        if (swap) (signX * y, signY * x) else (signX * x, signY * y)
      }
      (baseX, baseY) = transform(anchor)
      translate = (id: Int) => {
        val (x, y) = transform(id)
        (x + anchorX - baseX, y + anchorY - baseY)
      }
      if anchors.forall { case (id, expected) => translate(id) == expected }
    } yield translate(target)
    require(candidates.distinct.size == 1, "anchors must determine a unique target position")
    candidates.head
  }

  println(s"part 1: ${middle(input)}") // 51x
  val (x, y) = position(input, 2026, Map(1 -> (47, 30), 2 -> (29, 59), 3 -> (56, 35)))
  println(s"part 2: $x,$y") // 45,36
