package org.example.solution

import kotlin.math.max
import kotlin.math.min

class Day11: Solution {
    enum class StatementType {
        GRT,
        LSR,
    }

    data class Statement(val type: StatementType, val value: Long) {
        fun matches(number: Long) = when (type) {
            StatementType.LSR -> number < value
            StatementType.GRT -> number > value
        }
    }

    enum class Operator {
        PLUS,
        MINUS;

        companion object {
            fun of(char: Char) = when (char) {
                '-' -> MINUS
                '+' -> PLUS
                else -> throw IllegalArgumentException()
            }
        }
    }

    data class Operation(val number: Long, val operator: Operator, val statement: Statement? =  null) {
        private fun applyOperation(acc: Long) = when (operator) {
            Operator.MINUS -> number - acc
            Operator.PLUS -> acc + number
        }

        private fun reverseOperation(acc: Long) = when (operator) {
            Operator.MINUS -> number - acc
            Operator.PLUS -> acc - number
        }

        fun apply(acc: Long) = when (true) {
            (statement == null) -> applyOperation(acc)
            statement.matches(acc) -> applyOperation(acc)
            else -> acc
        }

        fun reverse(acc: Long) = when (statement) {
            null -> setOf(reverseOperation(acc))
            else -> buildSet {
                val reversed = reverseOperation(acc)
                if (statement.matches(reversed)) {
                    add(reverseOperation(acc))
                }
                if (!statement.matches(acc)) {
                    add(acc)
                }
            }
        }
    }

    private fun parse(lines: List<String>) = lines.map { line ->
        val split = line.split(" ")
        when (true) {
            (line.contains('<') && split[2] == "acc") -> Operation(split[4].toLong(), Operator.of(split[3][0]), Statement(StatementType.LSR, split[8].toLong()))
            (line.contains('<') && split[4] == "acc") -> Operation(split[2].toLong(), Operator.of(split[3][0]), Statement(StatementType.LSR, split[8].toLong()))
            (line.contains('>') && split[2] == "acc") -> Operation(split[4].toLong(), Operator.of(split[3][0]), Statement(StatementType.GRT, split[8].toLong()))
            (line.contains('>') && split[4] == "acc") -> Operation(split[2].toLong(), Operator.of(split[3][0]), Statement(StatementType.GRT, split[8].toLong()))
            (split[4] == "acc") -> Operation(split[2].toLong(), Operator.MINUS)
            (split[2] == "acc") -> Operation(split[4].toLong(), Operator.PLUS)
            else -> throw RuntimeException("KABOOM")
        }
    }

    override fun partOne(lines: List<String>): String {
        var acc: Long = 2026
        for (operation in parse(lines)) {
            acc = operation.apply(acc)
        }

        return acc.toString()
    }

    // [from, to)
    data class Interval(val from: Long, val to: Long) {
        init {
            require(from < to) { "from must be < to: $from" }
        }

        fun length() = to - from

        fun intersects(other: Interval) =
            from < other.to && other.from <= to

        fun merge(interval: Interval): Interval {
            require(this.intersects(interval))

            return Interval(min(from, interval.from), max(to, interval.to))
        }

        fun move(operator: Operator, number: Long) = when (operator) {
            Operator.PLUS -> Interval(from - number, to - number)
            Operator.MINUS -> Interval(number - to + 1, number - from + 1)
        }

        fun contains(number: Long) = number in from..<to

        fun greater(number: Long): Interval? {
            val newFrom = maxOf(from, number + 1)
            return if (newFrom < to) Interval(newFrom, to) else null
        }

        fun lesser(number: Long): Interval? {
            val newTo = minOf(to, number)
            return if (from < newTo) Interval(from, newTo) else null
        }

        fun atMost(number: Long): Interval? {
            val newTo = minOf(to, number + 1)
            return if (from < newTo) Interval(from, newTo) else null
        }

        fun atLeast(number: Long): Interval? {
            val newFrom = maxOf(from, number)
            return if (newFrom < to) Interval(newFrom, to) else null
        }
    }
    override fun partTwo(lines: List<String>): String {
        var availableIntervals = setOf(Interval(2026, 2027))
        for (operation in parse(lines).reversed()) {
            val newIntervals = mutableSetOf<Interval>()
            for (availableInterval in availableIntervals) {
                val movedInterval = availableInterval.move(operation.operator, operation.number)
                when (operation.statement) {
                    null -> newIntervals.add(movedInterval)
                    else -> when (operation.statement.type) {
                        StatementType.GRT -> {
                            movedInterval.greater(operation.statement.value)?.let {
                                newIntervals.add(it)
                            }
                            availableInterval.atMost(operation.statement.value)?.let {
                                newIntervals.add(it)
                            }
                        }
                        StatementType.LSR -> {
                            movedInterval.lesser(operation.statement.value)?.let {
                                newIntervals.add(it)
                            }
                            availableInterval.atLeast(operation.statement.value)?.let {
                                newIntervals.add(it)
                            }
                        }
                    }
                }
            }
            val sorted = newIntervals.sortedBy { it.from }.toMutableList()
            var i = 0
            while (i < sorted.size - 1) {
                if (sorted[i].intersects(sorted[i + 1])) {
                    sorted[i] = sorted[i].merge(sorted[i + 1])
                    sorted.removeAt(i + 1)
                } else {
                    i++
                }
            }
            availableIntervals = sorted.toSet()
        }

        return availableIntervals.sumOf { it.length() }.toString()
    }
}