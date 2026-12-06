package org.example.solution

import kotlin.collections.component1
import kotlin.collections.component2

class Day6: Solution {
    private fun parse(lines: List<String>): MutableMap<Int, MutableSet<Int>> {
        val result = mutableMapOf<Int, MutableSet<Int>>()
        for (line in lines) {
            val split = line.split("-")
            val node = split[0].toInt()
            if (!result.containsKey(node)) {
                result[node] = mutableSetOf()
            }
            split[1].split(",").forEach { neighbour ->
                result[node]!!.add(neighbour.toInt())
                if (!result.containsKey(neighbour.toInt())) {
                    result[neighbour.toInt()] = mutableSetOf()
                }
                result[neighbour.toInt()]!!.add(node)
            }
        }

        return result
    }

    override fun partOne(lines: List<String>): String {
        val graph = parse(lines)
        while (graph.size > 1) {
            val toRemove = graph.filter { (_, neighbours) ->
                neighbours.size <= 2
            }.keys

            for (neighbors in graph.values) {
                neighbors.removeAll(toRemove)
            }
            toRemove.forEach {  graph.remove(it) }
        }

        return graph.keys.first().toString()
    }

    override fun partTwo(lines: List<String>): String {
        val graph = parse(lines)
        val coordinates = mutableMapOf<Int, Pair<Int, Int>>()
        val visited = mutableSetOf<Int>()
        var row = 0
        var prevStart: Int? = null
        var prevBorder: Set<Int>? = null

        while(visited.size < graph.keys.size) {
            val lastCorners = graph.filter { (node, neighbours) ->
                !visited.contains(node) && neighbours.filter { !visited.contains(it) }.size == 1
            }.keys
            val corners = lastCorners.ifEmpty {
                graph.filter { (node, neighbours) ->
                    !visited.contains(node) && neighbours.filter { !visited.contains(it) }.size <= 2
                }.keys
            }

            val borders = corners + graph.filter { (node, neighbours) ->
                !visited.contains(node) && neighbours.filter { !visited.contains(it) }.size <= 3
            }.keys

            val start = graph[prevStart]?.first { neighbour -> !visited.contains(neighbour)} ?: corners.first()
            var next = start
            val border = mutableListOf(next)
            val remainingCorners = corners.filter { it != start }.toSet()
            visited.add(start)

            while (!remainingCorners.contains(next)) {
                next = graph.getValue(next).first { node -> borders.contains(node) && !visited.contains(node) && prevBorder?.let { graph.getValue(node).any { n -> prevBorder.contains(n)}} ?: true }
                visited.add(next)
                border.add(next)
            }

            for (index in border.indices) {
                coordinates[border[index]] = row to index
            }

            row++
            prevStart = start
            prevBorder = border.toSet()
        }

        val d12 = (47 to 30).minus(29 to 59)
        val d13 = (47 to 30).minus(56 to 35)
        val d23 = (29 to 59).minus(56 to 35)

        var mutable = coordinates.toMutableMap()
        while (
            mutable.getValue(1).minus(mutable.getValue(2)) != d12
            || mutable.getValue(1).minus(mutable.getValue(3)) != d13
            || mutable.getValue(2).minus(mutable.getValue(3)) != d23
        ) {
            mutable = mutable.turnRight().toMutableMap()
        }

        return mutable.getValue(2026).plus((47 to 30).minus(mutable.getValue(1))).toString()
    }

    private fun Map<Int, Pair<Int, Int>>.turnRight(): Map<Int, Pair<Int, Int>> {
        val max = this.values.maxWith { pair, pair1 ->  pair.first - pair1.first}.first
        val matrix = Array(max + 1) { Array(max + 1) { 0 } }
        this.forEach { (i, pair) ->  matrix[pair.first][pair.second] = i }
        val turned = matrix.turnRight()

        val result = mutableMapOf<Int, Pair<Int, Int>>()
        for (i in turned.indices) {
            for (j in turned[i].indices) {
                result[turned[i][j]] = i to j
            }
        }

        return result
    }

    private fun Array<Array<Int>>.turnRight(): Array<Array<Int>> {
        for (i in indices) {
            for (j in i + 1 until size) {
                val temp = this[i][j]
                this[i][j] = this[j][i]
                this[j][i] = temp
            }
        }

        for (i in indices) {
            this[i] = this[i].reversedArray()
        }

        return this
    }

    private fun Pair<Int, Int>.minus(pair: Pair<Int, Int>) = this.first - pair.first to this.second - pair.second
    private fun Pair<Int, Int>.plus(pair: Pair<Int, Int>) = this.first + pair.first to this.second + pair.second
}