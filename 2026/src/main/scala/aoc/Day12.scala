package aoc

import aoc.Common.timed
import scala.collection.mutable.PriorityQueue

object Day12:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 12)
        timed("Part 1", part1(lines))

    case class Maps(recursive: Map2d[Char], mundane: Map2d[Char])

    def part1(lines: List[String]): Long =
        val maps = parse(lines)
        solve(maps('T').recursive, maps, 8)

    def solve(map: Map2d[Char], maps: Map[Char, Maps], rounds: Int): Long =
        def loop(searches: PriorityQueue[(Point, Direction, Long)], visited: Set[(Point, Direction)]): Long =
            val (point, direction, steps) = searches.dequeue()

            if visited.contains((point, direction)) then loop(searches, visited)
            else if point.x == map.maxX + 1 then steps - 1
            else
                val options     = edges(direction, map(point), maps, rounds).toList
                val newSearches = options
                    .map: o =>
                        (point.move(o._1), o._1.opposite, steps + o._2)
                    .filter(a => a._1.inBounds(map) || a._1.x == map.maxX + 1)
                    .filterNot(a => visited.contains((a._1, a._2)))
                searches.enqueue(newSearches*)
                loop(searches, visited + ((point, direction)))

        val pq =
            new PriorityQueue[(Point, Direction, Long)](using Ordering.by[(Point, Direction, Long), Long](_._3).reverse)
        val startSearches = (0L to map.maxY).map(y => (Point(0, y), Direction.Left, 0L))
        pq.enqueue(startSearches*)
        loop(pq, Set.empty)

    private val edgesCache = scala.collection.mutable.HashMap.empty[(Direction, Char, Int), Map[Direction, Long]]
    def edges(enteredFrom: Direction, letter: Char, maps: Map[Char, Maps], rounds: Int): Map[Direction, Long] =
        val mapWidth = maps.head._2.mundane.maxX + 1

        def loop(
            searches: PriorityQueue[(Point, Direction, Long)],
            visited: Set[(Point, Direction)],
            result: Map[Direction, Long]
        ): Map[Direction, Long] =
            if searches.nonEmpty then
                val (head, enteredFrom, steps) = searches.dequeue()
                if visited.contains((head, enteredFrom)) then loop(searches, visited, result)
                else if head.x == -1 then
                    loop(searches, visited + ((head, enteredFrom)), result + (Direction.Left -> steps))
                else if head.y == -1 then
                    loop(searches, visited + ((head, enteredFrom)), result + (Direction.Up -> steps))
                else if head.x == mapWidth then
                    loop(searches, visited + ((head, enteredFrom)), result + (Direction.Right -> steps))
                else if head.y == mapWidth then
                    loop(searches, visited + ((head, enteredFrom)), result + (Direction.Down -> steps))
                else if rounds == 0 then
                    val newSearches = head.adjacent
                        .filter: p =>
                            (p.x == -1) || (p.y == -1) ||
                                (p.x == mapWidth) ||
                                (p.y == mapWidth) ||
                                p.inBounds(maps(letter).mundane) && maps(letter).mundane(p) == '.'
                        .map(p => (p, enteredFrom))
                        .filterNot(visited.contains)
                        .map(p => (p._1, p._2, steps + 1))

                    searches.enqueue(newSearches*)
                    loop(searches, visited + ((head, enteredFrom)), result)
                else
                    val possibleDirections = edges(enteredFrom, maps(letter).recursive(head), maps, rounds - 1)
                    val newSearches        = possibleDirections.toList
                        .map((d, addedSteps) => (head.move(d), d.opposite, steps + addedSteps))
                        .filterNot(d => visited.contains(d._1, d._2))
                    searches.enqueue(newSearches*)
                    loop(searches, visited + ((head, enteredFrom)), result)

            else result

        edgesCache.getOrElseUpdate(
          (enteredFrom, letter, rounds), {
              val startPoint = enteredFrom match
                  case Direction.Up    => Point(mapWidth / 2, 0)
                  case Direction.Down  => Point(mapWidth / 2, mapWidth - 1)
                  case Direction.Left  => Point(0, mapWidth / 2)
                  case Direction.Right => Point(mapWidth - 1, mapWidth / 2)
              val pq =
                  new PriorityQueue[(Point, Direction, Long)](
                    using Ordering.by[(Point, Direction, Long), Long](p => p._3).reverse
                  )
              pq.enqueue((startPoint, enteredFrom, 0))
              loop(pq, Set.empty, Map.empty)
          }
        )

    def parse(lines: List[String]): Map[Char, Maps] =
        def loop(remaining: List[String], result: Map[Char, Maps]): Map[Char, Maps] =
            remaining match
                case head :: tail =>
                    val room         = head.dropRight(2).takeRight(1).toCharArray().head
                    val recursive    = tail.drop(1).takeWhile(_.nonEmpty)
                    val mundane      = tail.drop(1).drop(recursive.size).drop(1).takeWhile(_.nonEmpty)
                    val maps         = Maps(Map2d.fromLines(recursive), Map2d.fromLines(mundane))
                    val newRemaining = tail.drop(recursive.size).drop(mundane.size).drop(4)
                    loop(newRemaining, result + (room -> maps))

                case Nil => result

        loop(lines, Map.empty)
