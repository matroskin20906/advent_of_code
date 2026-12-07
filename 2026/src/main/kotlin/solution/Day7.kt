package org.example.solution

class Day7: Solution {
    data class Location(val type: LocationType, val direction: Direction? = null, val vector: Vector? = null, val between: Between? = null) {
        init {
            require(
                (type == LocationType.DIRECT && direction != null && vector == null && between == null)
                        || (type == LocationType.VECTOR && direction == null && vector != null && between == null)
                        || (type == LocationType.BETWEEN && direction == null && vector == null && between != null)
            )
        }
    }

    enum class LocationType {
        DIRECT,
        VECTOR,
        BETWEEN,
    }

    data class Direction(val x: Int, val y: Int) {
        fun between(direction: Direction) = Direction((x + direction.x) / 2, (y + direction.y) / 2)
    }
    data class Vector(val from: String, val dx: Int, val dy: Int) {
        fun sum(direction: Direction) = Direction(direction.x + dx, direction.y + dy)
    }
    data class Between(val from: String, val to: String)

    private fun parseLine(line: String): Pair<String, Location> {
        val split = line.split(" ")
        return split[0] to if (split.any { "at" == it }) {
            val coords = split[3].split(",")
            Location(LocationType.DIRECT, direction = Direction(coords[0].toInt(), coords[1].toInt()))
        } else if (split.any { "from" == it }) {
            val vector = split[2].split(",")
            Location(LocationType.VECTOR, vector = Vector(from = split[4], dx = vector[0].toInt(), dy = vector[1].toInt()))
        } else {
            Location(LocationType.BETWEEN, between = Between(split[3], split[5]))
        }
    }

    private fun parse(lines: List<String>) = lines.associate { line -> parseLine(line) }

    private fun findDirection(name: String, map: MutableMap<String, Location>): Direction {
        val location = map.getValue(name)
        if (location.type == LocationType.DIRECT) {
            return location.direction!!
        }

        if (location.type == LocationType.VECTOR) {
            map[name] = Location(type = LocationType.DIRECT, location.vector!!.sum(findDirection(location.vector.from, map)))
            return map.getValue(name).direction!!
        }

        map[name] = Location(type = LocationType.DIRECT, findDirection(location.between!!.from, map).between(findDirection(location.between.to, map)))
        return map.getValue(name).direction!!
    }

    override fun partOne(lines: List<String>) = findDirection("SHOVEL", map = parse(lines).toMutableMap()).toString()

    override fun partTwo(lines: List<String>): String {
        val map = mutableMapOf<String, MutableList<Location>>()
        for (line in lines) {
            val value = parseLine(line)
            if (!map.containsKey(value.first)) {
                map[value.first] = mutableListOf()
            }
            map.getValue(value.first).add(value.second)
        }

        return map.getValue("VH").toString()
    }
}
