package org.example.solution

import kotlin.math.sqrt

class Day8: Solution {
    class Password(seed: String, val start: Long, val length: Long) {
        var seed: String = seed
            private set

        fun appendSeed(toAppend: String) {
            seed += toAppend
        }
    }

    private fun parse(lines: List<String>) = Password(
        lines[0].substringAfter("Seed:").trim(),
        lines[1].substringAfter("Password start:").trim().toLong(),
        lines[2].substringAfter("Password length:").trim().toLong(),
    )

    private fun build(password: Password, length: Long): String {
        var n = 0
        while (password.seed.length < length) {
            val substr = password.seed.substring(n, n + n + 1)
            password.appendSeed(substr.reversed())
            n++
        }

        return password.seed
    }

    override fun partOne(lines: List<String>): String {
        val password = parse(lines)

        var n = 0
        while (password.seed.length < password.start + password.length) {
            val substr = password.seed.substring(n, n + n + 1)
            password.appendSeed(substr.reversed())
            n++
        }

        return password.seed.substring((password.start - 1).toInt(), (password.start + password.length - 1).toInt())
    }

    override fun partTwo(lines: List<String>): String {
        val password = parse(lines).let { Password(it.seed, it.start + 100000000000000, it.length) }

        val pass: StringBuilder = StringBuilder()
        for (j in 0 until password.length) {
            var i = password.start - 1 + j
            while (i >= password.seed.length) {
                val n = (1 + sqrt(8 * (i - password.seed.length.toDouble()) + 1).toLong()) / 2
                val k = i - password.seed.length - n * (n - 1) / 2
                i = 2 * n - 2 - k
            }
            pass.append(password.seed[i.toInt()])
        }

        return pass.toString()
    }
}