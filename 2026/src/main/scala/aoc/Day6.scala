package aoc

import aoc.Common.timed
import aoc.Common.middle
import scala.collection.immutable.Queue
import scala.annotation.tailrec

object Day6:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 6)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines, 2026, Point(47, 30), Point(29, 59), Point(56, 35)))

    def part1(lines: List[String]): Long =
        val paths = parse(lines)
        middleLight(paths)

    def part2(lines: List[String], targetLight: Int, p1: Point, p2: Point, p3: Point): String =
        val paths  = parse(lines)
        val answer = triangulate(targetLight, List((1, p1), (2, p2), (3, p3)), paths)
        s"${answer.x},${answer.y}"

    def parse(lines: List[String]): Map[Int, Set[Int]] =
        val init = Map.empty[Int, Set[Int]].withDefaultValue(Set.empty)
        lines.foldLeft(init): (state, line) =>
            val Array(from, toString) = line.split('-')
            val fromInt               = from.toInt
            val to                    = toString.split(',').toList.map(_.toInt)
            to.foldLeft(state): (newMap, to) =>
                newMap
                    + (fromInt -> (newMap(fromInt) + to))
                    + (to      -> (newMap(to) + fromInt))

    def middleLight(paths: Map[Int, Set[Int]]): Int =
        val distanceLimit = math.sqrt(paths.size).toInt - 1
        paths
            .find: (from, to) =>
                to.size == 4 && distances(from, paths).values.max == distanceLimit
            .get
            ._1

    def triangulate(target: Int, points: List[(Int, Point)], paths: Map[Int, Set[Int]]): Point =
        val distancesFromTarget = distances(target, paths)
        val candidatePoints     = points
            .map: (number, coords) =>
                val distance = distancesFromTarget(number)
                (0 to distance).toSet.flatMap: dx =>
                    val dy = distance - dx
                    Set(
                      coords + Point(dx, dy),
                      coords + Point(dx, -dy),
                      coords + Point(-dx, dy),
                      coords + Point(-dx, -dy)
                    )
            .reduce(_.intersect(_))

        candidatePoints.toVector
            .sortBy(_.x)
            .middle

    def distances(from: Int, paths: Map[Int, Set[Int]]): Map[Int, Int] =
        @tailrec
        def loop(searches: Queue[(Int, Int)], result: Map[Int, Int]): Map[Int, Int] =
            searches.dequeueOption match
                case Some((from, steps), remaining) =>
                    if result.contains(from) then loop(remaining, result)
                    else
                        val newSearches = paths(from).filterNot(result.contains)
                        loop(remaining.enqueueAll(newSearches.map((_, steps + 1))), result + (from -> steps))
                case None => result
        loop(Queue((from, 0)), Map.empty)
