package org.example.solution

class Day9: Solution {
    private fun up(char: Char) = char == 'L' || char == 'J' || char == '|'
    private fun down(char: Char) = char == 'F' || char == '7' || char == '|'
    private fun left(char: Char) = char == '7' || char == 'J' || char == '-'
    private fun right(char: Char) = char == 'L' || char == 'F' || char == '-'
    private fun any(char: Char) = char == '.'

    private fun rawPrintTime(char: Char) = when (char) {
        '|' -> 2
        '-' -> 3
        'F' -> 5
        '7' -> 7
        'L' -> 11
        'J' -> 13
        else -> 0
    }

    private fun printTime(char: Char, i: Int, j: Int) = rawPrintTime(char) * (1 + i + j * 1000)

    private fun parse(lines: List<String>): Array<Array<Char>> {
        val result = Array(lines.size) { Array(lines[0].length) { '.' } }
        for (i in lines.indices) {
            for (j in lines.get(i).indices) {
                result[i][j] = lines[i][j]
            }
        }

        return result
    }

    private fun <T>Array<Array<T>>.width() = this[0].size
    private fun <T>Array<Array<T>>.height() = this.size
    private fun <T> Array<Array<T>>.inside(i: Int, j: Int) = i < height() && j < width() && i >= 0 && j >= 0

    private fun <T> Array<Array<T>>.print() {
        this.forEach { row ->
            row.forEach { char -> print(char) }
            println()
        }
    }

    private fun Array<Array<Char>>.neighbours(i: Int, j: Int) =
        listOf(i to j - 1, i to j + 1, i - 1 to j, i + 1 to j)
            .map { if (inside(it.first, it.second)) this[it.first][it.second] else '#' }

    private fun tileValue(neighbours: List<Char>): Char {
        if (neighbours.filter { any(it) }.size >= 3) {
            return '.'
        }

        buildSet {
            if (right(neighbours[0]) && left(neighbours[1]) && !down(neighbours[2]) && !up(neighbours[3])) {
                add('-')
            }

            if (any(neighbours[0]) && any(neighbours[1]) && !down(neighbours[2]) && !up(neighbours[3])) {
                add('-')
            }

            if (right(neighbours[0]) && any(neighbours[1]) && !down(neighbours[2]) && !up(neighbours[3])) {
                add('-')
            }

            if (any(neighbours[0]) && left(neighbours[1]) && !down(neighbours[2]) && !up(neighbours[3])) {
                add('-')
            }

            if (!right(neighbours[0]) && !left(neighbours[1]) && down(neighbours[2]) && up(neighbours[3])) {
                add('|')
            }

            if (!right(neighbours[0]) && !left(neighbours[1]) && any(neighbours[2]) && any(neighbours[3])) {
                add('|')
            }

            if (!right(neighbours[0]) && !left(neighbours[1]) && any(neighbours[2]) && up(neighbours[3])) {
                add('|')
            }

            if (!right(neighbours[0]) && !left(neighbours[1]) && down(neighbours[2]) && any(neighbours[3])) {
                add('|')
            }

            if (right(neighbours[0]) && down(neighbours[2]) && !left(neighbours[1]) && !up(neighbours[3])) {
                add('J')
            }

            if (any(neighbours[0]) && any(neighbours[2]) && !left(neighbours[1]) && !up(neighbours[3])) {
                add('J')
            }

            if (right(neighbours[0]) && any(neighbours[2]) && !left(neighbours[1]) && !up(neighbours[3])) {
                add('J')
            }

            if (any(neighbours[0]) && down(neighbours[2]) && !left(neighbours[1]) && !up(neighbours[3])) {
                add('J')
            }

            if (down(neighbours[2]) && left(neighbours[1]) && !right(neighbours[0]) && !up(neighbours[3])) {
                add('L')
            }

            if (any(neighbours[2]) && any(neighbours[1]) && !right(neighbours[0]) && !up(neighbours[3])) {
                add('L')
            }

            if (any(neighbours[2]) && left(neighbours[1]) && !right(neighbours[0]) && !up(neighbours[3])) {
                add('L')
            }

            if (down(neighbours[2]) && any(neighbours[1]) && !right(neighbours[0]) && !up(neighbours[3])) {
                add('L')
            }

            if (up(neighbours[3]) && left(neighbours[1]) && !right(neighbours[0]) && !down(neighbours[2])) {
                add('F')
            }

            if (any(neighbours[3]) && any(neighbours[1]) && !right(neighbours[0]) && !down(neighbours[2])) {
                add('F')
            }

            if (any(neighbours[3]) && left(neighbours[1]) && !right(neighbours[0]) && !down(neighbours[2])) {
                add('F')
            }

            if (up(neighbours[3]) && any(neighbours[1]) && !right(neighbours[0]) && !down(neighbours[2])) {
                add('F')
            }

            if (right(neighbours[0]) && up(neighbours[3]) && !down(neighbours[2]) && !left(neighbours[1])) {
                add('7')
            }

            if (any(neighbours[0]) && any(neighbours[3]) && !down(neighbours[2]) && !left(neighbours[1])) {
                add('7')
            }

            if (any(neighbours[0]) && up(neighbours[3]) && !down(neighbours[2]) && !left(neighbours[1])) {
                add('7')
            }

            if (right(neighbours[0]) && any(neighbours[3]) && !down(neighbours[2]) && !left(neighbours[1])) {
                add('7')
            }
        }.let {
            return if (it.size == 1) it.first() else '.'
        }
    }

    private fun Array<Array<Char>>.tile(i: Int, j: Int): Char {
        require(inside(i, j))

        if (this[i][j] != '.') return this[i][j]

        return tileValue(neighbours(i, j))
    }

    private fun Array<Array<Char>>.count(): Long {
        var sum: Long = 0

        for (i in 0 until this.height()) {
            for (j in 0 until this.width()) {
                if (this[i][j] == '.' || this[i][j] == '#') continue

                sum += printTime(this[i][j], i, j)
            }
        }

        return sum
    }

    private fun firstFix(mainboard: Array<Array<Char>>): Pair<Array<Array<Char>>, Long> {
        var microseconds = mainboard.count()
        var prevMicroseconds: Long = -1
        while (microseconds > prevMicroseconds) {
            prevMicroseconds = microseconds
            for (i in 0 until mainboard.height()) {
                for (j in 0 until mainboard.width()) {
                    if (mainboard[i][j] != '.') continue

                    val tile = mainboard.tile(i, j)

                    if (tile == '.') continue
                    mainboard[i][j] = tile
                    microseconds += printTime(tile, i, j)
                }
            }
        }

        return mainboard to microseconds
    }

    override fun partOne(lines: List<String>) = firstFix(parse(lines)).second.toString()

    override fun partTwo(lines: List<String>): String {
        val solved = solvePartTwo(lines)
        var sum = 0L

        for (i in solved.indices) {
            for (j in solved[i].indices) {
                val char = solved[i][j]
                if (char != '#' && char != '.') {
                    sum += printTime(char, i, j)
                }
            }
        }

        return sum.toString()
    }

    private val pipeShapes = setOf('|', '-', 'F', '7', 'L', 'J')

    private val di = intArrayOf(0, 0, -1, 1)
    private val dj = intArrayOf(-1, 1, 0, 0)

    private fun connects(char: Char, direction: Int): Boolean = when (direction) {
        0 -> left(char)
        1 -> right(char)
        2 -> up(char)
        3 -> down(char)
        else -> false
    }

    private fun solvePartTwo(lines: List<String>): Array<Array<Char>> {
        val board = parse(lines)
        val height = board.size
        val width = board[0].size

        val initial = Array(height) { i ->
            Array(width) { j ->
                when (val char = board[i][j]) {
                    '#' -> mutableSetOf('#')
                    '.' -> pipeShapes.toMutableSet()
                    else -> mutableSetOf(char)
                }
            }
        }

        fun propagate(candidates: Array<Array<MutableSet<Char>>>): Boolean {
            var changed: Boolean

            do {
                changed = false

                for (i in 0 until height) {
                    for (j in 0 until width) {
                        val current = candidates[i][j]
                        val valid = current.filter { shape ->
                            (0..3).all { direction ->
                                val ni = i + di[direction]
                                val nj = j + dj[direction]
                                val hasNeighbor = ni in 0 until height && nj in 0 until width
                                val pointsToNeighbor = connects(shape, direction)

                                if (!hasNeighbor) {
                                    !pointsToNeighbor
                                } else {
                                    candidates[ni][nj].any { neighbor ->
                                        connects(neighbor, (direction xor 1)) == pointsToNeighbor
                                    }
                                }
                            }
                        }

                        if (valid.isEmpty()) return false
                        if (valid.size != current.size) {
                            candidates[i][j] = valid.toMutableSet()
                            changed = true
                        }
                    }
                }
            } while (changed)

            return true
        }

        fun isOneLoop(candidates: Array<Array<MutableSet<Char>>>): Boolean {
            val pipes = mutableSetOf<Pair<Int, Int>>()
            for (i in 0 until height) {
                for (j in 0 until width) {
                    if (candidates[i][j].single() != '#') pipes.add(i to j)
                }
            }
            if (pipes.isEmpty()) return false

            val start = pipes.first()
            val visited = mutableSetOf<Pair<Int, Int>>()
            val stack = ArrayDeque<Pair<Int, Int>>()
            stack.add(start)

            while (stack.isNotEmpty()) {
                val (i, j) = stack.removeLast()
                if (!visited.add(i to j)) continue

                for (direction in 0..3) {
                    val ni = i + di[direction]
                    val nj = j + dj[direction]
                    if (ni !in 0 until height || nj !in 0 until width) continue
                    if (connects(candidates[i][j].single(), direction)) {
                        stack.add(ni to nj)
                    }
                }
            }

            return visited == pipes
        }

        fun search(input: Array<Array<MutableSet<Char>>>): Array<Array<MutableSet<Char>>>? {
            val candidates = Array(height) { i ->
                Array(width) { j -> input[i][j].toMutableSet() }
            }

            if (!propagate(candidates)) return null

            var branchI = -1
            var branchJ = -1
            var smallest = Int.MAX_VALUE

            for (i in 0 until height) {
                for (j in 0 until width) {
                    val size = candidates[i][j].size
                    if (size in 2..<smallest) {
                        smallest = size
                        branchI = i
                        branchJ = j
                    }
                }
            }

            if (branchI == -1) {
                return if (isOneLoop(candidates)) candidates else null
            }

            for (shape in candidates[branchI][branchJ]) {
                val next = Array(height) { i ->
                    Array(width) { j -> candidates[i][j].toMutableSet() }
                }
                next[branchI][branchJ] = mutableSetOf(shape)

                val result = search(next)
                if (result != null) return result
            }

            return null
        }

        val solution = search(initial)
            ?: error("No assignment forms one loop")

        return Array(height) { i ->
            Array(width) { j -> solution[i][j].single() }
        }
    }
}