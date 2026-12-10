package org.example.solution

import java.util.PriorityQueue
import kotlin.math.sqrt

class Day10: Solution {
    data class Point(val x: Int, val y: Int) {
        fun neighbours() = listOf(
            Point(x, y - 1),
            Point(x + 1, y),
            Point(x, y + 1),
            Point(x - 1, y),
        )

        fun addVector(vector: Pair<Int, Int>) = Point(x + vector.first, y + vector.second)
        override fun toString(): String {
            return "$x,$y"
        }
    }

    class Graph(points: Set<Point>, val robotPoints: List<Point>, val shelterPoints: List<Point>) {
        val neighbours = points.associateWith { point -> point.neighbours().filter { points.contains(it) }.toSet() }

        init {
            require(robotPoints.all { points.contains(it) })
            require(shelterPoints.all { points.contains(it) })
            require(robotPoints.size == shelterPoints.size)
        }

        override fun toString(): String {
            return "robots -> $robotPoints, shelter -> $shelterPoints\n$neighbours"
        }

        fun steps() = robotPoints.indices.map { i -> robotToShelter(robotPoints[i], shelterPoints[i]) }.sum()

        fun robotToShelter(robot: Point, shelter: Point): Int {
            require(shelter in shelterPoints) { "Shelter isn't inside graph" }
            require(robot in robotPoints) { "Robot isn't inside graph"}
            val distance = neighbours.keys.associateWith { Int.MAX_VALUE }.toMutableMap()
            distance[robot] = 0

            val pq = PriorityQueue<Point>(compareBy { distance[it] })
            pq.add(robot)

            while (pq.isNotEmpty()) {
                val p = pq.poll()

                for (n in neighbours.getValue(p)) {
                    if (distance.getValue(n) > distance.getValue(p) + 1) {
                        distance[n] = distance.getValue(p) + 1
                        pq.add(n)
                    }
                }
            }

            return distance.getValue(shelter)
        }

        fun heuristics(points: List<Point>): Int =
            points.indices.maxOfOrNull { i ->
                val point = points[i]
                val goal = shelterPoints[i]
                kotlin.math.abs(point.x - goal.x) +
                        kotlin.math.abs(point.y - goal.y)
            } ?: 0

        private fun toString(list: List<Point>): String {
            return list.joinToString(";")
        }

        data class Step(val priority: Int, val costSoFar: Int, val state: List<Point>)

        fun combinedAStar(): Int {
            val directions = listOf(
                -1 to 0,
                1 to 0,
                0 to 1,
                0 to -1
            )

            val bestWay = mutableMapOf<String, Int>()
            val pq = PriorityQueue(
                compareBy<Step> { it.priority }
                    .thenByDescending { it.costSoFar }
            )

            bestWay[toString(robotPoints)] = 0
            pq.add(Step(heuristics(robotPoints), 0, robotPoints))

            while (pq.isNotEmpty()) {
                val step = pq.poll()

                if (step.costSoFar != bestWay[toString(step.state)]) continue
                if (step.state == shelterPoints) return step.costSoFar

                // val seenSuccessors = mutableSetOf<List<Point>>()

                for (delta in directions) {
                    val newState = step.state.map { point ->
                        val newPoint = point.addVector(delta)
                        if (neighbours.getValue(point).contains(newPoint)) newPoint else point
                    }

                    // if (newState == step.state || !seenSuccessors.add(newState)) continue
                    if (newState == step.state) continue

                    val nextCost = step.costSoFar + 1
                    if (nextCost < bestWay.getOrDefault(toString(newState), Int.MAX_VALUE)) {
                        bestWay[toString(newState)] = nextCost
                        pq.add(
                            Step(
                                priority = nextCost + heuristics(newState),
                                costSoFar = nextCost,
                                state = newState
                            )
                        )
                    }
                }
            }

            return 0
        }
    }

    override fun partOne(lines: List<String>): String {
        return parse(lines).map { graph -> graph.steps().toLong() }.reduce { acc, lng -> acc * lng }.toString()
    }

    override fun partTwo(lines: List<String>): String {
        return parse(lines).map { graph -> graph.combinedAStar().toLong() }.reduce { acc, lng -> acc * lng }.toString()
    }

    fun parse(lines: List<String>): List<Graph> {
        var points = mutableListOf<Point>()
        val graphs = mutableListOf<Graph>()
        var robotPoints = mutableListOf<Point>()
        var shelterPoints = mutableListOf<Point>()

        for (lineIndex in lines.indices) {
            if (lines[lineIndex].isEmpty()) {
                graphs.add(Graph(points.toSet(), robotPoints, shelterPoints))
                points = mutableListOf()
                robotPoints = mutableListOf()
                shelterPoints = mutableListOf()
                continue
            }

            for (charIndex in lines[lineIndex].indices) {
                if (lines[lineIndex][charIndex] == '#') {
                    continue
                }

                if (lines[lineIndex][charIndex] == '@') {
                    robotPoints.add(Point(charIndex, lineIndex))
                }

                if (lines[lineIndex][charIndex] == 'S') {
                    shelterPoints.add(Point(charIndex, lineIndex))
                }

                points.add(Point(charIndex, lineIndex))
            }
        }

        graphs.add(Graph(points.toSet(), robotPoints, shelterPoints))

        return graphs
    }
}