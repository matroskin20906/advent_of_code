package org.example.solution

class Day1: Solution {
    private fun readInput(lines: List<String>) = lines
            .filterNot { it.isBlank() }
            .map { it.toInt() }
            .groupBy { it }
            .map { it.key to it.value.size }

    override fun partOne(lines: List<String>) = readInput(lines)
            .sortedBy { (_, value) -> -value }
            .take(3).map { (k, _) -> k }
            .reduce { a, b -> a * b }
            .toString()

    override fun partTwo(lines: List<String>) = readInput(lines)
            .sortedBy { (_, value) -> value }
            .take(3).map { (k, _) -> k }
            .reduce { a, b -> a * b }
            .toString()
}