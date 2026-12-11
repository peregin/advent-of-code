package aoc.aoc2026

object Day11 extends aoc.Aoc("aoc2026/input11.txt", identity):

  abstract sealed class Condition(val c: BigInt):
    def ok(acc: BigInt): Boolean
  case class Less(override val c: BigInt) extends Condition(c):
    def ok(acc: BigInt): Boolean = acc < c
  case class Greater(override val c: BigInt) extends Condition(c):
    def ok(acc: BigInt): Boolean = acc > c

  abstract sealed class Input(val n: BigInt, val cond: Option[Condition]):
    def calc(acc: BigInt): BigInt
    def inverse(acc: BigInt): BigInt
  case class Plus(override val n: BigInt, override val cond: Option[Condition]) extends Input(n, cond):
    def calc(acc: BigInt): BigInt = acc + n
    def inverse(acc: BigInt): BigInt = acc - n
  case class Minus(override val n: BigInt, override val cond: Option[Condition]) extends Input(n, cond):
    def calc(acc: BigInt): BigInt = n - acc
    def inverse(acc: BigInt): BigInt = calc(acc)

  val tokens = input.map{
    case s"acc = acc + $num if acc < $check" => Plus(n = BigInt(num), Some(Less(BigInt(check))))
    case s"acc = acc + $num if acc > $check" => Plus(n = BigInt(num), Some(Greater(BigInt(check))))
    case s"acc = $num - acc if acc > $check" => Minus(n = BigInt(num), Some(Greater(BigInt(check))))
    case s"acc = $num - acc if acc < $check" => Minus(n = BigInt(num), Some(Less(BigInt(check))))
    case s"acc = $num - acc" => Minus(n = BigInt(num), None)
    case s"acc = acc + $num" => Plus(n = BigInt(num), None)
  }

  val part1 = tokens.foldLeft(BigInt(2026))((acc, in) =>
    if in.cond.exists(check => !check.ok(acc)) then acc
    else in.calc(acc)
  )
  println(s"part1: $part1")

  // attempt 1:
  // calculate backwards and collect, doesn't work - "never" ends
  // attempt 2:
  // work backward from 2026 using inclusive ranges so each operation handles many IDs at once
  // count ids by summing range lengths
  val locations = tokens.reverse.foldLeft(List(BigInt(2026) -> BigInt(2026))) { (results, in) =>
    val candidates = results.flatMap { case (low, high) =>
      val a = in.inverse(low)
      val b = in.inverse(high)
      val first = a.min(b)
      val last = a.max(b)
      in.cond match
        case Some(Less(c)) => List(first -> last.min(c - 1), low.max(c) -> high)
        case Some(Greater(c)) => List(first.max(c + 1) -> last, low -> high.min(c))
        case None => List(first -> last)
    }
    candidates.filter { case (low, high) => low <= high }.sortBy(_._1)
      .foldLeft(List.empty[(BigInt, BigInt)]) {
        case ((first, last) :: rest, (low, high)) if low <= last + 1 =>
          (first -> last.max(high)) :: rest
        case (merged, range) => range :: merged
      }
  }
  val part2 = locations.map { case (low, high) => high - low + 1 }.sum
  println(s"part2: $part2")
