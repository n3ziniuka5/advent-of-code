package aoc

import aoc.Common.timed
import scala.collection.immutable.Queue
import scala.collection.mutable.PriorityQueue

object Day10:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 10)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    def part1(lines: List[String]): Long =
        val problems = parse(lines)
        problems.map(solveSerial).product

    def part2(lines: List[String]): Long =
        val problems = parse(lines)
        problems.map(solveParallel).product

    def parse(lines: List[String]): List[Map2d[Char]] =
        def loop(lines: List[String], problems: List[Map2d[Char]]): List[Map2d[Char]] =
            val problemStrings = lines.takeWhile(_.nonEmpty)
            if problemStrings.isEmpty then problems.reverse
            else
                val problem = Map2d.fromLines(problemStrings)
                loop(lines.drop(problemStrings.size + 1), problem +: problems)

        loop(lines, Nil)

    def solveSerial(map: Map2d[Char]): Long =
        val robots = map.filter(_._2 == '@').underlying.keySet.toList
        robots.map(p => pathLength(p, map)).sum

    def solveParallel(map: Map2d[Char]): Long =
        val robots = map.filter(_._2 == '@').underlying.keySet.toList
        broadcastLength(robots, map)

    def broadcastLength(robots: List[Point], map: Map2d[Char]): Long =
        case class Search(robotPositions: List[Point], steps: Long)
        def loop(searches: PriorityQueue[Search], visited: Set[List[Point]]): Long =
            val search = searches.dequeue()
            if search.robotPositions.forall(p => map(p) == 'S') then search.steps
            else if visited.contains(search.robotPositions) then loop(searches, visited)
            else
                val moves: List[Point => Point] = List(_.up, _.down, _.left, _.right)
                val newSearches                 = moves
                    .map: move =>
                        search.robotPositions.map: r =>
                            val newPos = move(r)
                            if map(newPos) != '#' then newPos else r
                    .filterNot(visited.contains)
                    .map(robotPositions => Search(robotPositions, search.steps + 1))
                searches.enqueue(newSearches*)
                loop(searches, visited + search.robotPositions)

        val searches =
            new PriorityQueue[Search](
              using Ordering
                  .by[Search, Long](s =>
                      val sum = s.robotPositions.map(r => pathLength(r, map)).max
                      s.steps + sum
                  )
                  .reverse
            )
        searches.enqueue(Search(robots, 0))
        loop(searches, Set.empty)

    val cache = scala.collection.mutable.HashMap.empty[(Point, Long, Long), Long]
    def pathLength(from: Point, map: Map2d[Char]): Long =
        def loop(searches: Queue[(Point, Long)], visited: Set[Point]): Long =
            val ((current, steps), tail) = searches.dequeue
            if map(current) == 'S' then steps
            else if visited.contains(current) then loop(tail, visited)
            else
                val newPaths = current.adjacent
                    .filter(p => !map.get(p).contains('#'))
                    .filterNot(visited.contains)
                val newSearches = newPaths.map(p => (p, steps + 1))
                loop(tail.enqueueAll(newSearches), visited + current)

        cache.getOrElseUpdate((from, map.maxX, map.maxY), loop(Queue((from, 0)), Set.empty))
