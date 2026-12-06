package aoc

import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object Day6Test extends ZIOSpecDefault:
    override def spec = suite("Day 6")(
      test("Part 1")(assertTrue(Day6.part1(InputUtils.fetchSample(2026, 6)) == 6)),
      test("Part 2")(
        assertTrue(
          Day6.part2(InputUtils.fetchSample(2026, 6), 7, Point(11, 20), Point(10, 22), Point(12, 20)) == "12,22"
        )
      ),
    )
