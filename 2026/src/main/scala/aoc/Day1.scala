package aoc

import aoc.Common.timed
import zio.prelude.ZSet

object Day1:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 1)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    def solve(lines: List[String], ord: Ordering[Int]): Long =
        val multiset = ZSet.fromIterable(lines.map(_.toInt))
        multiset.toMap.toSeq.map((a, b) => (a, b.toInt)).sortBy(_._2)(using ord).take(3).map(_._1).product

    def part1(lines: List[String]): Long =
        solve(lines, Ordering.Int.reverse)

    def part2(lines: List[String]): Long =
        solve(lines, Ordering.Int)
