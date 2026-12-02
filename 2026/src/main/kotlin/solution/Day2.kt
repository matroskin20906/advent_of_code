package org.example.solution

class Day2: Solution {
    private fun parse(lines: List<String>) = lines.first()

    private val weights = mapOf(
        'r' to mapOf('r' to 6, 'o' to 1, 'y' to 2, 'g' to 3, 'b' to 4, 'v' to 5),
        'o' to mapOf('r' to 5, 'o' to 6, 'y' to 1, 'g' to 2, 'b' to 3, 'v' to 4),
        'y' to mapOf('r' to 4, 'o' to 5, 'y' to 6, 'g' to 1, 'b' to 2, 'v' to 3),
        'g' to mapOf('r' to 3, 'o' to 4, 'y' to 5, 'g' to 6, 'b' to 1, 'v' to 2),
        'b' to mapOf('r' to 2, 'o' to 3, 'y' to 4, 'g' to 5, 'b' to 6, 'v' to 1),
        'v' to mapOf('r' to 1, 'o' to 2, 'y' to 3, 'g' to 4, 'b' to 5, 'v' to 6),
    )

    private fun Char.nextStep(next: Char) = weights.getValue(this).getValue(next)

    private fun String.calculateDistance() = this
        .fold('r' to 0) { (prev, sum), char ->
            char to (sum + prev.nextStep(char))
        }
        .second

    override fun partOne(lines: List<String>) = parse(lines)
        .calculateDistance()
        .toString()

    override fun partTwo(lines: List<String>) = parse(lines)
        .toList()
        .sortedByDescending { 'r'.nextStep(it) }
        .joinToString("")
        .calculateDistance()
        .toString()
}