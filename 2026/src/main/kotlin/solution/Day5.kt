package org.example.solution

class Day5: Solution {
    enum class ActionType {
        CONCATENATION,
        MULTIPLICATION,
        DIVISION,
        REPLACEMENT,
        OCT,
        BKSP,
    }

    data class Action(val type: ActionType, val value1: Int? = null, val value2: Int? = null) {
        init {
             when (type) {
                 ActionType.CONCATENATION, ActionType.MULTIPLICATION, ActionType.DIVISION -> require(value1 != null && value2 == null)
                 ActionType.REPLACEMENT -> require(value1 != null && value2 != null)
                 ActionType.OCT, ActionType.BKSP -> require(value1 == null && value2 == null)
             }
        }
    }

    private fun Int.check(value: Int) = if (value > 9999) this else value

    private fun Int.apply(action: Action) = when (action.type) {
        ActionType.CONCATENATION -> this.check(this * 10 + action.value1!!)
        ActionType.MULTIPLICATION -> this.check(this * action.value1!!)
        ActionType.DIVISION -> this.check(this / action.value1!!)
        ActionType.REPLACEMENT -> this.check(this.toString().replace(action.value1.toString(), action.value2.toString()).toInt())
        ActionType.OCT -> this.check(this.toString(8).toInt())
        ActionType.BKSP -> this.check(this / 10)
    }

    private fun parse(lines: List<String>)= lines.first().split(" ").map { action ->
            val normalized = action.drop(1).dropLast(1)
            when (true) {
                (normalized == "bksp") -> Action(ActionType.BKSP)
                (normalized == "oct") -> Action(ActionType.OCT)
                (normalized.contains("*")) -> Action(ActionType.MULTIPLICATION, value1 = normalized.drop(1).toInt())
                (normalized.contains("/")) -> Action(ActionType.DIVISION, value1 = normalized.drop(1).toInt())
                (normalized.contains("->")) -> {
                    normalized.split("->").let {
                        Action(ActionType.REPLACEMENT, value1 = it.get(0).toInt(), value2 = it.get(1).toInt())
                    }
                }
                else -> Action(ActionType.CONCATENATION, normalized.toInt())
            }
        }

    override fun partOne(lines: List<String>): String {
        val result = mutableSetOf<Int>()
        val actions = parse(lines)
        for (action1 in actions) {
            for (action2 in actions) {
                for (action3 in actions) {
                    result.add(0.apply(action1).apply(action2).apply(action3))
                }
            }
        }

        return result.sum().toString()
    }

    override fun partTwo(lines: List<String>): String {
        val actions = parse(lines)
        val numbers = mutableSetOf(0)
        while (true) {
            val lengthBefore = numbers.size
            for (action in actions) {
                val newNumbers = mutableSetOf<Int>()
                for (number in numbers) {
                    newNumbers.add(number.apply(action))
                }
                numbers.addAll(newNumbers)
            }
            if (lengthBefore == numbers.size) {
                break
            }
        }

        return numbers.sum().toString()
    }
}