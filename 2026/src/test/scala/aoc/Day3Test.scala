package aoc

import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object Day3Test extends ZIOSpecDefault:
    override def spec = suite("Day 3")(
      test("Part 1-1")(assertTrue(Day3.part1(InputUtils.fetchSample(2026, 3, 1)) == 1)),
      test("Part 1-2")(assertTrue(Day3.part1(InputUtils.fetchSample(2026, 3, 7)) == 2)),
      test("Part 1-3")(assertTrue(Day3.part1(InputUtils.fetchSample(2026, 3, 9)) == 5)),
      test("Part 1-4")(assertTrue(Day3.part1(InputUtils.fetchSample(2026, 3, 10)) == 30)),
      test("Part 2-1")(assertTrue(Day3.part2(InputUtils.fetchSample(2026, 3, 12)) == 1)),
      test("Part 2-2")(assertTrue(Day3.part2(InputUtils.fetchSample(2026, 3, 14)) == 1)),
      test("Part 2-3")(assertTrue(Day3.part2(InputUtils.fetchSample(2026, 3, 16)) == 6)),
      test("Part 2-4")(assertTrue(Day3.part2(InputUtils.fetchSample(2026, 3, 18)) == 196)),
    )
