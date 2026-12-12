package aoc

import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object Day9Test extends ZIOSpecDefault:
    override def spec = suite("Day 9")(
      test("Part 1")(assertTrue(Day9.part1(InputUtils.fetchSample(2026, 9, 6)) == 50104)),
      test("Part 1-2")(assertTrue(Day9.part1(InputUtils.fetchSample(2026, 9, 7)) == 1853455)),
      test("Part 2")(assertTrue(Day9.part2(InputUtils.fetchSample(2026, 9, 7)) == 2663193)),
    )
