package aoc

import aoc.Common.timed

object Day3:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 3)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    def part1(lines: List[String]): Long =
        val map    = Map2d.fromLines(lines)
        val answer = map.underlying
            .map: (p, c) =>
                if c == '.' then 0
                else
                    val maxSquare = math.min(map.maxX - p.x, map.maxY - p.y)
                    (1 to maxSquare.toInt).count: delta =>
                        List(p + Point(delta, 0), p + Point(delta, delta), p + Point(0, delta)).forall(map(_) == '#')
            .sum
        answer

    def part2(lines: List[String]): Long =
        val map        = Map2d.fromLines(lines)
        val allSquares = map.underlying
            .filter(_._2 == '#')
            .keySet
            .flatMap: p =>
                val maxSquare = math.min(map.maxX - p.x, map.maxY - p.y)
                (1 to maxSquare.toInt).toSet
                    .flatMap: delta =>
                        val possibleRotations = 0 to delta
                        val clockwise         = possibleRotations
                            .map: rr =>
                                Set(
                                  p,
                                  p + Point(delta, rr),
                                  p + Point(delta - rr, delta + rr),
                                  p + Point(0 - rr, delta)
                                )
                            .filter: points =>
                                points.forall(map.get(_) == Some('#'))
                        val antiClockwise = possibleRotations
                            .map: rr =>
                                Set(
                                  p,
                                  p + Point(delta, 0 - rr),
                                  p + Point(delta + rr, delta - rr),
                                  p + Point(0 + rr, delta)
                                )
                            .filter: points =>
                                points.forall(map.get(_) == Some('#'))
                        clockwise ++ antiClockwise
        allSquares.size
