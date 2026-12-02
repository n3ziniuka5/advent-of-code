package aoc

import aoc.Common.timed

object Day2:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 2)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    val waypoints       = "roygbv"
    val waypointIndices = waypoints.zipWithIndex.toMap

    def distance(from: Char, to: Char): Int =
        val a = waypointIndices(from)
        val b = waypointIndices(to)
        if b > a then b - a
        else if b == a then waypointIndices.size
        else waypointIndices.size - a + b

    def solve(program: String): Long =
        program
            .foldLeft(('r', 0)): (state, nextWaypoint) =>
                (nextWaypoint, state._2 + distance(state._1, nextWaypoint))
            ._2

    def part1(lines: List[String]): Long =
        solve(lines.head)

    def part2(lines: List[String]): Long =
        val longestWay = ("r" + waypoints.tail.reverse).zipWithIndex.toMap
        solve(lines.head.sortBy(longestWay(_)))
