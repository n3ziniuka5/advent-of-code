package aoc

import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object Day8Test extends ZIOSpecDefault:
    override def spec = suite("Day 8")(
      test("Part 1")(assertTrue(Day8.part1(InputUtils.fetchSample(2026, 8)) == "dceacbed")),
      test("Part 2")(assertTrue(Day8.part2(InputUtils.fetchSample(2026, 8)) == "edebcaac")),
      // test("Part 2")(assertTrue(Day8.part2(InputUtils.fetchSample(2026, 8)) == 0)),
      // test("earliest position 6")(assertTrue(Day8.earliestPosition("abcde", 6) == 1)),
      // test("earliest position 7")(assertTrue(Day8.earliestPosition("abcde", 7) == 2)),
      // test("earliest position 8")(assertTrue(Day8.earliestPosition("abcde", 8) == 3)),
      // test("earliest position 9")(assertTrue(Day8.earliestPosition("abcde", 9) == 3)),
      // test("earliest position 10")(assertTrue(Day8.earliestPosition("abcde", 10) == 4)),
      // test("earliest position 11")(assertTrue(Day8.earliestPosition("abcde", 11) == 5)),
      // test("earliest position 12")(assertTrue(Day8.earliestPosition("abcde", 12) == 4)),
    )
