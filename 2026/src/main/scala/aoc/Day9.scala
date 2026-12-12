package aoc

import aoc.Common.timed

object Day9:
    def main(args: Array[String]): Unit =
        val lines = InputUtils.fetchInput(2026, 9)
        timed("Part 1", part1(lines))
        timed("Part 2", part2(lines))

    def part1(lines: List[String]): Long =
        val map = solvePartial(parseMap(lines))
        printTime(map)

    def part2(lines: List[String]): Long =
        val partialSolve = solvePartial(parseMap(lines))
        val map          = solve(partialSolve)
        printTime(map)

    def parseMap(lines: List[String]): Map2d[Char] =
        val initial = Map2d.fromLines(lines)
        val corners = initial
            .updatedWith(Point(initial.minX, initial.minY)):
                case Some('.') => Some('F')
                case other     => other
            .updatedWith(Point(initial.maxX, initial.minY)):
                case Some('.') => Some('7')
                case other     => other
            .updatedWith(Point(initial.minX, initial.maxY)):
                case Some('.') => Some('L')
                case other     => other
            .updatedWith(Point(initial.maxX, initial.maxY)):
                case Some('.') => Some('J')
                case other     => other
        corners.filter(_._2 != '.')

    def solvePartial(map: Map2d[Char]): Map2d[Char] =
        def loop(map: Map2d[Char], pointsUpdatedLastRound: List[Point]): Map2d[Char] =
            val pointsToScan = pointsUpdatedLastRound
                .flatMap(
                  _.adjacent.filter(_.inBounds(map)).filterNot(map.underlying.contains)
                )
                .distinct
            val (newMap, pointsUpdated) =
                pointsToScan.foldLeft((map, List.empty[Point])): (state, p) =>
                    val (map, pointsUpdated) = state
                    val possibilities        = List('|', '-', 'F', '7', 'L', 'J').filter(c => canBeAtPoint(p, map, c))
                    if possibilities.sizeIs == 1 then (map.updated(p, possibilities.head), p +: pointsUpdated)
                    else state
            if pointsUpdated.isEmpty then newMap else loop(newMap, pointsUpdated)

        loop(map, map.underlying.keySet.toList)

    def solve(map: Map2d[Char]): Map2d[Char] =
        val holes = findHoles(map).sortBy(_.size)

        def loop(searches: List[Map2d[Char]]): Map2d[Char] =
            val search      = searches.head
            val emptyPoints = (for
                y <- search.minY to search.maxY
                x <- search.minX to search.maxX
            yield Point(x, y)).filterNot(search.underlying.contains)

            if emptyPoints.isEmpty then search
            else
                val firstEmptyHole = holes.find(h => h.exists(p => !search.underlying.contains(p))).get

                val (point, possibilities) = emptyPoints
                    .filter(firstEmptyHole.contains)
                    .map: p =>
                        val possibilities = List('|', '-', 'F', '7', 'L', 'J').filter(c => canBeAtPoint(p, search, c))
                        (p, possibilities)
                    .sortBy(_._2.size)
                    .head
                if possibilities.sizeIs == 0 then loop(searches.tail)
                else
                    val newSearches = possibilities
                        .map: c =>
                            search.updated(point, c)
                        .filter(m => emptyPoints.size == 1 || !isLooping(m, point))
                    loop(newSearches ++ searches.tail)

        loop(List(map))

    def findHoles(map: Map2d[Char]): List[Set[Point]] =
        def findHole(search: List[Point], visited: Set[Point]): Set[Point] =
            search match
                case head :: tail =>
                    val newSearches = head.adjacent.filter: p =>
                        p.inBounds(map) && !map.underlying.contains(p) && !visited.contains(p)
                    findHole(newSearches ++ tail, visited + head)
                case Nil =>
                    visited

        def loop(map: Map2d[Char], visited: Set[Point], result: List[Set[Point]]): List[Set[Point]] =
            val emptyPoint = (for
                y <- map.minY to map.maxY
                x <- map.minX to map.maxX
            yield Point(x, y)).find(p => p.inBounds(map) && !map.underlying.contains(p) && !visited.contains(p))
            emptyPoint match
                case Some(value) =>
                    val hole = findHole(List(value), Set.empty)
                    loop(map, visited ++ hole, hole +: result)
                case None => result

        loop(map, Set.empty, Nil)

    def isLooping(map: Map2d[Char], from: Point): Boolean =
        def loop(point: Point, visited: Set[Point]): Boolean =
            if visited.contains(point) then true
            else if map.get(point).isEmpty then false
            else
                val nextPoints = map(point) match
                    case '|' => List(point.down, point.up)
                    case '-' => List(point.left, point.right)
                    case 'F' => List(point.down, point.right)
                    case '7' => List(point.left, point.down)
                    case 'L' => List(point.up, point.right)
                    case 'J' => List(point.up, point.left)
                val nonVisited = nextPoints.filterNot(visited.contains)
                nonVisited.headOption match
                    case Some(value) => loop(value, visited + point)
                    case None        => true

        loop(from, Set.empty)

    def canBeAtPoint(point: Point, map: Map2d[Char], char: Char): Boolean =
        char match
            case '|' =>
                connectionFromUp(point, map) &&
                connectionFromDown(point, map) &&
                noConnectionFromLeft(point, map) &&
                noConnectionFromRight(point, map)
            case '-' =>
                connectionFromLeft(point, map) &&
                connectionFromRight(point, map) &&
                noConnectionFromUp(point, map) &&
                noConnectionFromDown(point, map)
            case 'F' =>
                connectionFromRight(point, map) &&
                connectionFromDown(point, map) &&
                noConnectionFromUp(point, map) &&
                noConnectionFromLeft(point, map)
            case '7' =>
                connectionFromLeft(point, map) &&
                connectionFromDown(point, map) &&
                noConnectionFromUp(point, map) &&
                noConnectionFromRight(point, map)
            case 'L' =>
                connectionFromUp(point, map) &&
                connectionFromRight(point, map) &&
                noConnectionFromLeft(point, map) &&
                noConnectionFromDown(point, map)
            case 'J' =>
                connectionFromUp(point, map) &&
                connectionFromLeft(point, map) &&
                noConnectionFromRight(point, map) &&
                noConnectionFromDown(point, map)

    def connectionFromUp(point: Point, map: Map2d[Char]): Boolean =
        point.up.inBounds(map) && map.get(point.up).map(c => List('|', '7', 'F').contains(c)).getOrElse(true)

    def noConnectionFromUp(point: Point, map: Map2d[Char]): Boolean =
        map.get(point.up).map(c => !List('|', '7', 'F').contains(c)).getOrElse(true)

    def connectionFromDown(point: Point, map: Map2d[Char]): Boolean =
        point.down.inBounds(map) && map.get(point.down).map(c => List('|', 'L', 'J').contains(c)).getOrElse(true)

    def noConnectionFromDown(point: Point, map: Map2d[Char]): Boolean =
        map.get(point.down).map(c => !List('|', 'L', 'J').contains(c)).getOrElse(true)

    def connectionFromLeft(point: Point, map: Map2d[Char]): Boolean =
        point.left.inBounds(map) && map.get(point.left).map(c => List('-', 'F', 'L').contains(c)).getOrElse(true)

    def noConnectionFromLeft(point: Point, map: Map2d[Char]): Boolean =
        map.get(point.left).map(c => !List('-', 'F', 'L').contains(c)).getOrElse(true)

    def connectionFromRight(point: Point, map: Map2d[Char]): Boolean =
        point.right.inBounds(map) && map.get(point.right).map(c => List('-', '7', 'J').contains(c)).getOrElse(true)

    def noConnectionFromRight(point: Point, map: Map2d[Char]): Boolean =
        map.get(point.right).map(c => !List('-', '7', 'J').contains(c)).getOrElse(true)

    def printTime(map: Map2d[Char]): Long =
        map.underlying
            .map: (p, c) =>
                val base = c match
                    case '|' => 2
                    case '-' => 3
                    case 'F' => 5
                    case '7' => 7
                    case 'L' => 11
                    case 'J' => 13
                    case _   => 0
                base.toLong * (p.x * 1000 + p.y + 1)
            .sum
