package aoc

import aoc.Common.timed
import scala.annotation.tailrec
import scala.collection.immutable.Queue

object Day5:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 5)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    enum Button:
        case Append(value: Int)
        case Multiply(value: Int)
        case Divide(value: Int)
        case Replace(from: Int, to: Int)
        case Oct
        case Backspace

        def apply(n: Long): Long = this match
            case Append(value)     => n * 10 + value
            case Multiply(value)   => n * value
            case Divide(value)     => n / value
            case Replace(from, to) => n.toString().replaceAll(from.toString(), to.toString()).toLong
            case Oct               => n.toOctalString.toLong
            case Backspace         => n / 10

    def part1(lines: List[String]): Long =
        possibleNumbers(parseButtons(lines), 3)

    def part2(lines: List[String]): Long =
        possibleNumbers(parseButtons(lines), Int.MaxValue)

    def parseButtons(lines: List[String]): List[Button] =
        lines.head
            .split(' ')
            .map:
                case s"[bksp]"   => Button.Backspace
                case s"[oct]"    => Button.Oct
                case s"[$f->$t]" => Button.Replace(f.toInt, t.toInt)
                case s"[/$i]"    => Button.Divide(i.toInt)
                case s"[*$i]"    => Button.Multiply(i.toInt)
                case s"[$i]"     => Button.Append(i.toInt)
            .toList

    def possibleNumbers(buttons: List[Button], pressLimit: Int): Long =
        @tailrec
        def loop(searches: Queue[(Long, Int)], visited: Set[Long]): Set[Long] =
            searches.dequeueOption match
                case None                                 => visited
                case Some((currentNumber, pressed), tail) =>
                    if visited.contains(currentNumber) then loop(tail, visited)
                    else if pressed == pressLimit then loop(tail, visited + currentNumber)
                    else
                        val newNumbers = buttons.map(_(currentNumber)).filterNot(visited.contains).filter(_ < 10000)
                        val newSearch  = tail.enqueueAll(newNumbers.map((_, pressed + 1)))
                        loop(newSearch, visited + currentNumber)

        loop(Queue((0, 0)), Set.empty).sum
