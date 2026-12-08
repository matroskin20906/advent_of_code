package org.example.solution

import com.microsoft.z3.Context
import com.microsoft.z3.RealExpr
import com.microsoft.z3.Status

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
        Context().use { ctx ->
            val variables = mutableMapOf<String, RealExpr>()
            val solver = ctx.mkSolver()

            for (line in lines) {
                val value = parseLine(line)
                val xCoordVarName = "${value.first}_X"
                val yCoordVarName = "${value.first}_Y"
                if (!variables.contains(xCoordVarName)) {
                    variables[xCoordVarName] = ctx.mkRealConst(xCoordVarName)
                    variables[yCoordVarName] = ctx.mkRealConst(yCoordVarName)
                }

                val location = value.second
                when (location.type) {
                    LocationType.VECTOR -> {
                        requireNotNull(location.vector)
                        val xCoordVarVectorName = "${location.vector.from}_X"
                        val yCoordVarVectorName = "${location.vector.from}_Y"
                        if (!variables.contains(xCoordVarVectorName)) {
                            variables[xCoordVarVectorName] = ctx.mkRealConst(xCoordVarVectorName)
                            variables[yCoordVarVectorName] = ctx.mkRealConst(yCoordVarVectorName)
                        }
                        solver.add(
                            ctx.mkEq(
                                ctx.mkAdd(variables.getValue(xCoordVarVectorName), ctx.mkReal(location.vector.dx)),
                                variables.getValue(xCoordVarName),
                            )
                        )
                        solver.add(
                            ctx.mkEq(
                                ctx.mkAdd(variables.getValue(yCoordVarVectorName), ctx.mkReal(location.vector.dy)),
                                variables.getValue(yCoordVarName),
                            )
                        )
                    }
                    LocationType.DIRECT -> {
                        requireNotNull(location.direction)
                        solver.add(ctx.mkEq(variables.getValue(xCoordVarName), ctx.mkReal(location.direction.x)))
                        solver.add(ctx.mkEq(variables.getValue(yCoordVarName), ctx.mkReal(location.direction.y)))
                    }
                    LocationType.BETWEEN -> {
                        requireNotNull(location.between)
                        val xCoordVarNameBetween1 = "${location.between.from}_X"
                        val yCoordVarNameBetween1 = "${location.between.from}_Y"
                        if (!variables.contains(xCoordVarNameBetween1)) {
                            variables[xCoordVarNameBetween1] = ctx.mkRealConst(xCoordVarNameBetween1)
                            variables[yCoordVarNameBetween1] = ctx.mkRealConst(yCoordVarNameBetween1)
                        }
                        val xCoordVarNameBetween2 = "${location.between.to}_X"
                        val yCoordVarNameBetween2 = "${location.between.to}_Y"
                        if (!variables.contains(xCoordVarNameBetween2)) {
                            variables[xCoordVarNameBetween2] = ctx.mkRealConst(xCoordVarNameBetween2)
                            variables[yCoordVarNameBetween2] = ctx.mkRealConst(yCoordVarNameBetween2)
                        }

                        solver.add(
                            ctx.mkEq(
                                ctx.mkDiv(ctx.mkAdd(variables.getValue(xCoordVarNameBetween1), variables.getValue(xCoordVarNameBetween2)), ctx.mkReal("2")),
                                variables.getValue(xCoordVarName),
                            )
                        )

                        solver.add(
                            ctx.mkEq(
                                ctx.mkDiv(ctx.mkAdd(variables.getValue(yCoordVarNameBetween1), variables.getValue(yCoordVarNameBetween2)), ctx.mkReal("2")),
                                variables.getValue(yCoordVarName),
                            )
                        )
                    }
                }

            }

            return when (solver.check()) {
                Status.SATISFIABLE -> {
                    val model = solver.model
                    "${model.eval(variables.getValue("X_X"), true)}, ${model.eval(variables.getValue("X_Y"), true)}"
                }
                Status.UNSATISFIABLE -> "No solution"
                Status.UNKNOWN -> "Z3 could not determine a result"
            }
        }
    }
}
