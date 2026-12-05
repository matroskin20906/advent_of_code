package org.example.solution

class Day4: Solution {
    private fun match(line: String): Int {
        val uniqueChars = line.toSet().toMutableSet()
        uniqueChars.remove('?')
        var length = uniqueChars.size

        if (length == 0) {
            return 1
        }

        outer@while (length < line.length) {
            val chunks = line.chunked(length)
            if (chunks.size == 1) {
                return length
            }

            for (i in 0 until chunks.get(0).length) {
                val chars = mutableSetOf<Char>()
                for (chunk in chunks) {
                    chars.add(chunk.getOrElse(i) { '?' })
                }
                chars.remove('?')

                if (chars.size > 1) {
                    length++
                    continue@outer
                }
            }

            break
        }

        return length
    }

    override fun partOne(lines: List<String>) = lines.sumOf { match(it) }.toString()

    override fun partTwo(lines: List<String>) = match(lines.joinToString("")).toString()
}