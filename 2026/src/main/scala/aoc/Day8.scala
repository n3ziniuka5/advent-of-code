package aoc

import aoc.Common.timed

object Day8:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 8)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    case class Input(seed: String, passwordStart: Long, passwordLength: Long)

    def part1(lines: List[String]): String =
        val input = parse(lines)
        solve(input)

    def part2(lines: List[String]): String =
        val input        = parse(lines)
        val furtherStart = input.copy(passwordStart = input.passwordStart + 100000000000000L)
        solve(furtherStart)

    def parse(lines: List[String]): Input =
        val seed   = lines(0).drop("Seed: ".length())
        val start  = lines(1).drop("Password start: ".length()).toInt
        val length = lines(2).drop("Password length: ".length()).toInt
        Input(seed, start, length)

    def solve(input: Input): String =
        (input.passwordStart until input.passwordStart + input.passwordLength)
            .map: n =>
                charAtPosition(input.seed, n)
            .mkString

    def charAtPosition(seed: String, pos: Long): Char =
        if pos <= seed.length() then seed.charAt(pos.toInt - 1)
        else
            val copyFrom = earlierPosition(seed, pos)
            charAtPosition(seed, copyFrom)

    def earlierPosition(seed: String, pos: Long): Long =
        if pos <= seed.length() then pos - 1
        else
            val missingCharacters = pos - seed.length()
            val steps             = ((-1 + math.sqrt((missingCharacters * 8 + 1).toDouble)) / 2).ceil.toLong
            val oneStepLowerProducedCharacters = (steps - 1) * steps / 2

            val lowestRangeI     = steps
            val earlierPositionI = steps + (missingCharacters - oneStepLowerProducedCharacters - 1)
            val highestRangeI    = lowestRangeI + steps - 1

            val reversedI = highestRangeI - (earlierPositionI - lowestRangeI)
            reversedI
