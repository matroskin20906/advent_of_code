package org.example.solution

import java.awt.Point

class Day3: Solution {
    private fun parse(lines: List<String>): Map<Int, Map<Int, Int>> {
        val map = mutableMapOf<Int, MutableMap<Int, Int>>()

        for (lineNumber in lines.indices) {
            for (charNumber in lines[lineNumber].indices) {
                if (map[lineNumber] == null) {
                    map[lineNumber] = mutableMapOf()
                }
                map.getValue(lineNumber)[charNumber] = if (lines[lineNumber][charNumber] == '#') 1 else 0
            }
        }

        return map
    }

    override fun partOne(lines: List<String>): String {
        val field = parse(lines)
        val width = field.size
        val height = field.getValue(0).size

        var squares = 0
        for (i in 0 until height) {
            for (j in 0 until width) {
                if (field.getValue(i).getValue(j) != 1) {
                    continue
                }

                for (k in 1 until width) {
                    if (j + k >= width || i + k >= height) {
                        continue
                    }
                    if (field.getValue(i).getValue(k + j) + field.getValue(i + k).getValue(j) + field.getValue(k + i).getValue(k + j) == 3) {
                        squares++
                    }
                }
            }
        }

        return squares.toString()
    }

    override fun partTwo(lines: List<String>): String {
        val height = lines.size
        val width = lines[0].length

        val points = HashSet<Point>()
        for (y in 0 until height) {
            for (x in 0 until width) {
                if (lines[y][x] == '#') points += Point(x, y)
            }
        }

        val cells = points.toList()
        var diagonalMatches = 0

        for (i in cells.indices) {
            val a = cells[i]

            for (j in i + 1 until cells.size) {
                val c = cells[j]
                val sx = a.x + c.x
                val sy = a.y + c.y
                val dx = c.x - a.x
                val dy = c.y - a.y

                if ((sx - dy) % 2 != 0 || (sy + dx) % 2 != 0) {
                    continue
                }

                val b = Point((sx - dy) / 2, (sy + dx) / 2)
                val d = Point((sx + dy) / 2, (sy - dx) / 2)

                if (b in points && d in points) {
                    diagonalMatches++
                }
            }
        }

        return (diagonalMatches / 2).toString()
    }
}