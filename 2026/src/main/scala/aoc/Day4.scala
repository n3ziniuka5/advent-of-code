package aoc

import aoc.Common.timed
import scala.annotation.tailrec

object Day4:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 4)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    def part1(lines: List[String]): Long =
        lines.map(minInstructions).sum

    def part2(lines: List[String]): Long =
        minInstructions(lines.mkString)

    def minInstructions(barcode: String): Int =
        @tailrec
        def loop(current: String): Int =
            if fitsBarcode(current, barcode) then current.length()
            else loop(barcode.take(current.length() + 1))
        loop(barcode.take(1))

    def fitsBarcode(instructions: String, barcode: String): Boolean =
        @tailrec
        def loop(checkI: Int, fixedLetters: Map[Int, Char]): Boolean =
            if checkI >= barcode.length() then true
            else
                val barChar                    = barcode.charAt(checkI)
                val instructionCharI           = checkI % instructions.length()
                val instructionsChar           = instructions.charAt(instructionCharI)
                val (matches, newFixedLetters) =
                    if barChar == '?' then (true, fixedLetters)
                    else if barChar == instructionsChar then (true, fixedLetters)
                    else if fixedLetters.get(instructionCharI).contains(barChar) then (true, fixedLetters)
                    else if instructionsChar == '?' && !fixedLetters.contains(instructionCharI) then
                        (true, fixedLetters + ((instructionCharI, barChar)))
                    else (false, fixedLetters)
                if matches then loop(checkI + 1, newFixedLetters) else false

        loop(0, Map.empty)
