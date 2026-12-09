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
        var mainboard = parse(lines)
        val firstFix = firstFix(mainboard)
        val loopLength = mainboard.sumOf { it -> it.count { char -> char != '#' } }

        mainboard = firstFix.first
        var microseconds = firstFix.second

        return microseconds.toString()
    }
}