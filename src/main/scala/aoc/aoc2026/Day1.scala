package aoc.aoc2026

object Day1 extends aoc.Aoc("aoc2026/input1.txt", _.toInt):
  val freq = input.groupMapReduce(identity)(_ => 1)(_ + _)
  val sorted = freq.toList.sortBy(_._2).map(_._1)
  val top = sorted.takeRight(3)
  println(s"top: $top -> ${top.product}") // 261880080
  val bottom = sorted.take(3)
  println(s"bottom: $bottom -> ${bottom.product}") // 80366627
