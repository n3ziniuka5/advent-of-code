package aoc

import zio.test.ZIOSpecDefault
import zio.test.assertTrue

object Day2Test extends ZIOSpecDefault:
    override def spec = suite("Day 2")(
      test("Part 1-1")(assertTrue(Day2.part1(List("roygbv")) == 11)),
      test("Part 1-2")(assertTrue(Day2.part1(List("vbgyor")) == 30)),
      test("Part 1-3")(assertTrue(Day2.part1(List("vvvvvv")) == 35)),
      test("Part 2-1")(assertTrue(Day2.part2(List("vrvbvg")) == 33)),
      test("Part 2-2")(assertTrue(Day2.part2(List("groovyyoyo")) == 55)),
      test("Part 2-3")(assertTrue(Day2.part2(List("roygbvroygbvroygbv")) == 103)),
    )
