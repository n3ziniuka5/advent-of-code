package aoc

import aoc.Common.timed
import Day11.Instruction.*
import Day11.Condition.*

object Day11:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 11)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    enum Condition:
        case More(number: Long)
        case Less(number: Long)

        def apply(acc: Long): Boolean =
            this match
                case More(value) => acc > value
                case Less(value) => acc < value

    case class Range(from: Long, to: Long):
        def validate: Option[Range] = if from <= to then Some(this) else None
        def fixup: Range            = Range(math.min(from, to), math.max(from, to))
        def size: Long              = to - from + 1

        def condition(condition: Condition): Option[Range] = condition match
            case More(number) => Range(math.max(from, number + 1), to).validate
            case Less(number) => Range(from, math.min(to, number - 1)).validate

        def inverseCondition(condition: Condition): Option[Range] = condition match
            case More(number) => Range(from, math.min(to, number)).validate
            case Less(number) => Range(math.max(from, number), to).validate

    sealed trait Instruction:
        def number: Long
        def condition: Option[Condition]

        def withoutCondition: Instruction = this match
            case Plus(number, _)  => Plus(number, None)
            case Minus(number, _) => Minus(number, None)

        def apply(acc: Long): Long = this match
            case Plus(number, None)  => acc + number
            case Minus(number, None) => number - acc
            case withCondition => if withCondition.condition.get(acc) then withCondition.withoutCondition(acc) else acc

        def applyReverse(neededOutput: Range): List[Range] = this match
            case Plus(number, None) =>
                val from = neededOutput.from - number
                val to   = neededOutput.to - number
                List(Range(from, to).fixup)
            case Minus(number, None) =>
                val from = number - neededOutput.from
                val to   = number - neededOutput.to
                List(Range(from, to).fixup)
            case withCondition =>
                val unchanged = neededOutput.inverseCondition(withCondition.condition.get).toList
                val applied   = this.withoutCondition.applyReverse(neededOutput)
                applied.flatMap(_.condition(condition.get)) ++ unchanged

    case object Instruction:
        case class Plus(number: Long, condition: Option[Condition])  extends Instruction
        case class Minus(number: Long, condition: Option[Condition]) extends Instruction

    def part1(lines: List[String]): Long =
        solve(parse(lines))

    def part2(lines: List[String]): Long =
        solveReverse(parse(lines))

    def parse(lines: List[String]): List[Instruction] =
        def parseCondition(instructionString: String): Option[Condition] =
            val numberLength = instructionString.takeWhile(c => !c.isWhitespace).length()
            val remaining    = instructionString.drop(numberLength + 1)
            remaining match
                case s"if acc > $number" => Some(More(number.toLong))
                case s"if acc < $number" => Some(Less(number.toLong))
                case _                   => None

        lines.map:
            case s"acc = $number - $instructionString" =>
                Minus(number.toLong, parseCondition(instructionString))
            case s"acc = acc + $instructionString" =>
                val number = instructionString.takeWhile(c => !c.isWhitespace).toLong
                Plus(number, parseCondition(instructionString))

    def solve(instructions: List[Instruction]): Long =
        instructions.foldLeft(2026L): (acc, instruction) =>
            instruction(acc)

    def solveReverse(instructions: List[Instruction]): Long =
        def loop(remaining: List[Instruction], requiredNumbers: List[Range]): Long =
            remaining match
                case head :: tail =>
                    val newRanges = requiredNumbers.flatMap(range => head.applyReverse(range))
                    loop(tail, joinRanges(newRanges))
                case Nil => requiredNumbers.map(_.size).sum

        loop(instructions.reverse, List(Range(2026, 2026)))

    def evaluate(condition: Option[Condition], acc: Long): Boolean =
        condition match
            case Some(More(value)) => acc > value
            case Some(Less(value)) => acc < value
            case None              => true

    def joinRanges(ranges: List[Range]): List[Range] =
        def loop(remaining: List[Range], current: Range, result: List[Range]): List[Range] =
            remaining match
                case head :: tail =>
                    if head.from - 1 <= current.to then
                        val newCurrent = current.copy(to = math.max(current.to, head.to))
                        loop(tail, newCurrent, result)
                    else loop(tail, head, current +: result)
                case Nil => (current +: result).reverse

        val sorted = ranges.sortBy(_.from)
        loop(sorted.tail, sorted.head, Nil)
