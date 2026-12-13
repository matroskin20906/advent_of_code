package org.example.solution

import java.util.PriorityQueue
import kotlin.collections.indices
import kotlin.collections.set

class Day12: Solution {
    data class Point(val x: Int, val y: Int) {
        fun neighbours() = listOf(
            Point(x, y - 1),
            Point(x + 1, y),
            Point(x, y + 1),
            Point(x - 1, y),
        )
    }

    data class Way(val weight: Long)

    class Graph(val neighbours: Map<Point, Set<Point>>, weights: Map<Pair<Point, Point>, Int>? = null) {
        constructor(points: Set<Point>) : this(points.associateWith { point -> point.neighbours().filter { points.contains(it) }.toSet() })

        val weights = weights ?: neighbours.flatMap { (point, neighbours) -> neighbours.map { Pair(point, it) to 1 } }.toMap()

        val points = neighbours.keys
        val width = points.maxOf { it.x }
        val height = points.maxOf { it.y }

        val leftCornerStart = points.first { p -> p.x == 0 }
        val rightCornerStart = points.first { p -> p.x == width }
        val upCornerStart = points.first { p -> p.y == 0 }
        val downCornerStart = points.first { p -> p.y == height }

        val leftDijkstra = dijkstra(start = leftCornerStart)
        val upDijkstra = dijkstra(upCornerStart)

        val lr = leftDijkstra[rightCornerStart]?.let {
            if (it != Int.MAX_VALUE) Way(it.toLong()) else null
        }
        val lu = leftDijkstra[upCornerStart]?.let {
            if (it != Int.MAX_VALUE) Way(it.toLong()) else null
        }
        val ld = leftDijkstra[downCornerStart]?.let {
            if (it != Int.MAX_VALUE) Way(it.toLong()) else null
        }
        val dr = dijkstra(downCornerStart).let {
            distances -> distances[rightCornerStart]?.let {
                if (it != Int.MAX_VALUE) Way(it.toLong()) else null
            }
        }
        val ud = upDijkstra[downCornerStart]?.let {
            if (it != Int.MAX_VALUE) Way(it.toLong()) else null
        }
        val ur = upDijkstra[rightCornerStart]?.let {
            if (it != Int.MAX_VALUE) Way(it.toLong()) else null
        }

        override fun toString(): String {
            return neighbours.toString()
        }

        fun dijkstra(start: Point): Map<Point, Int> {
            require(neighbours.keys.contains(start))

            val distance = neighbours.keys.associateWith { Int.MAX_VALUE }.toMutableMap()
            distance[start] = 0

            val pq = PriorityQueue<Point>(compareBy { distance[it] })
            pq.add(start)

            while (pq.isNotEmpty()) {
                val p = pq.poll()

                for (n in neighbours.getValue(p)) {
                    val weight = weights.getValue(p to n)
                    if (distance.getValue(n) > distance.getValue(p) + weight) {
                        distance[n] = distance.getValue(p) + weight
                        pq.add(n)
                    }
                }
            }

            return distance
        }
    }

    data class Room(val name: String, val doors: List<List<Char>>, val inside: Graph) {
        val width = doors[0].size

        val wayLr = inside.lr
        val wayLd = inside.ld
        val wayLu = inside.lu
        val wayUd = inside.ud
        val wayUr = inside.ur
        val wayDr = inside.dr
    }

    private fun parse(lines: List<String>): Map<String, Room> {
        val result = mutableMapOf<String, Room>()

        var nextRoom = ""
        var points = mutableSetOf<Point>()
        var doors = mutableListOf<MutableList<Char>>()
        var height = 0
        for (line in lines) {
            if (line.isEmpty()) continue

            if (line.contains("Room")) {
                if (nextRoom.isNotEmpty()) {
                    result[nextRoom] = Room(nextRoom, doors, Graph(points))
                }
                nextRoom = line.substringAfter("Room").trim().drop(1).dropLast(2)
                doors = mutableListOf()
                points = mutableSetOf()
                height = 0
                continue
            }

            if (!line.contains('#')) {
                doors.add(mutableListOf())
                for (char in line) {
                    doors.last().add(char)
                }
                continue
            }

            for (charIndex in line.indices) {
                if (line[charIndex] == '#') {
                    continue
                }

                points.add(Point(charIndex, height))
            }
            height++
        }
        result[nextRoom] = Room(nextRoom, doors, Graph(points))

        return result
    }

    val directions = listOf(
        0 to -1, // left
        0 to 1, // right
        -1 to 0, // up
        1 to 0, // down
    )

    data class RoomPoint(val name: String, val point: Point)

    data class RoomNeighbours(val left: RoomPoint?, val right: RoomPoint?, val up: RoomPoint?, val down: RoomPoint?)

    private fun roomNeighbours(roomName: String, rooms: Map<String, Room>, roomWays: Map<String, RoomWays>): Map<RoomPoint, RoomNeighbours> {
        val roomNeighbours = mutableMapOf<RoomPoint, RoomNeighbours>()
        val room = rooms.getValue(roomName)
        for (i in room.doors.indices) {
            for (j in room.doors[i].indices) {
                val currentRoom = rooms.getValue(room.doors[i][j].toString())
                val currentRoomWays = roomWays.getValue(room.doors[i][j].toString())
                if (currentRoomWays.deadEnd) {
                    continue
                }

                val neighbours = directions
                    .map { i + it.first to j + it.second }
                    .map { room.doors.getOrNull(it.first)?.getOrNull(it.second) }
                    .map { roomName -> roomName?.let { rooms.getValue(roomName.toString()) } }

                roomNeighbours[RoomPoint(currentRoom.name, Point(j, i))] = RoomNeighbours(
                    left = neighbours[0].let {
                        if (it == null) {
                            null
                        } else {
                            if (currentRoomWays.contactLeft(roomWays.getValue(it.name))) RoomPoint(it.name, Point(j - 1, i)) else null
                        }
                    },
                    right = neighbours[1].let {
                        if (it == null) {
                            null
                        } else {
                            if (currentRoomWays.contactRight(roomWays.getValue(it.name))) RoomPoint(it.name, Point(j + 1, i)) else null
                        }
                    },
                    up = neighbours[2].let {
                        if (it == null) {
                            null
                        } else {
                            if (currentRoomWays.contactUp(roomWays.getValue(it.name))) RoomPoint(it.name, Point(j, i - 1)) else null
                        }
                    },
                    down = neighbours[3].let {
                        if (it == null) {
                            null
                        } else {
                            if (currentRoomWays.contactDown(roomWays.getValue(it.name))) RoomPoint(it.name, Point(j, i + 1)) else null
                        }
                    },
                )
            }
        }

        return roomNeighbours
    }

    enum class Direction {
        LEFT,
        RIGHT,
        UP,
        DOWN,
    }

    data class EndRoomPoint(val point: RoomPoint, val endDirection: Direction)

    data class RoomWays(
        val lr: Way?,
        val ld: Way?,
        val lu: Way?,
        val ud: Way?,
        val ur: Way?,
        val dr: Way?,
    ) {
        val leftDoor = lr != null || ld != null || lu != null
        val rightDoor = lr != null || dr != null || ur != null
        val upDoor = lu != null || ud != null || ur != null
        val downDoor = ld != null || ud != null || dr != null
        val deadEnd = !leftDoor && !rightDoor && !upDoor && !downDoor

        fun contactLeft(room: RoomWays) = leftDoor && room.rightDoor

        fun contactRight(room: RoomWays) = rightDoor && room.leftDoor

        fun contactUp(room: RoomWays) = upDoor && room.downDoor

        fun contactDown(room: RoomWays) = downDoor && room.upDoor
    }

    private fun roomDijkstra(start: RoomPoint, end: EndRoomPoint, neighbours: Map<RoomPoint, RoomNeighbours>, rooms: Map<String, RoomWays>, startDirection: Direction): Long {
        val distance = neighbours.keys.associateWith { Long.MAX_VALUE }.toMutableMap()
        distance[start] = 0

        val pq = PriorityQueue<Pair<RoomPoint, Direction>>(compareBy { distance[it.first] })
        pq.add(start to startDirection)

        while (pq.isNotEmpty()) {
            val (room, enter) = pq.poll()
            val ns = neighbours.getValue(room)
            val r = rooms.getValue(room.name)

            if (ns.left != null && enter != Direction.LEFT) {
                if (r.lr != null && enter == Direction.RIGHT) {
                    if (distance.getValue(ns.left) > distance.getValue(room) + r.lr.weight) {
                        distance[ns.left] = distance.getValue(room) + r.lr.weight + 1
                        pq.add(ns.left to Direction.RIGHT)
                    }
                }
                if (r.lu != null && enter == Direction.UP)  {
                    if (distance.getValue(ns.left) > distance.getValue(room) + r.lu.weight) {
                        distance[ns.left] = distance.getValue(room) + r.lu.weight + 1
                        pq.add(ns.left to Direction.RIGHT)
                    }
                }
                if (r.ld != null && enter == Direction.DOWN) {
                    if (distance.getValue(ns.left) > distance.getValue(room) + r.ld.weight) {
                        distance[ns.left] = distance.getValue(room) + r.ld.weight + 1
                        pq.add(ns.left to Direction.RIGHT)
                    }
                }
                if (end.point == ns.left) {
                    val endRoom = rooms.getValue(end.point.name)
                    when (end.endDirection) {
                        Direction.LEFT -> {
                            if (endRoom.lr != null) {
                                return distance.getValue(ns.left) + endRoom.lr.weight
                            }
                        }
                        Direction.RIGHT -> error("KABOOM")
                        Direction.UP -> {
                            if (endRoom.ur != null) {
                                return distance.getValue(ns.left) + endRoom.ur.weight
                            }
                        }
                        Direction.DOWN -> {
                            if (endRoom.dr != null) {
                                return distance.getValue(ns.left) + endRoom.dr.weight
                            }
                        }
                    }
                }
            }

            if (ns.right != null && enter != Direction.RIGHT) {
                if (r.lr != null && enter == Direction.LEFT) {
                    if (distance.getValue(ns.right) > distance.getValue(room) + r.lr.weight) {
                        distance[ns.right] = distance.getValue(room) + r.lr.weight + 1
                        pq.add(ns.right to Direction.LEFT)
                    }
                }
                if (r.ur != null && enter == Direction.UP)  {
                    if (distance.getValue(ns.right) > distance.getValue(room) + r.ur.weight) {
                        distance[ns.right] = distance.getValue(room) + r.ur.weight + 1
                        pq.add(ns.right to Direction.LEFT)
                    }
                }
                if (r.dr != null && enter == Direction.DOWN) {
                    if (distance.getValue(ns.right) > distance.getValue(room) + r.dr.weight) {
                        distance[ns.right] = distance.getValue(room) + r.dr.weight + 1
                        pq.add(ns.right to Direction.LEFT)
                    }
                }
                if (end.point == ns.right) {
                    val endRoom = rooms.getValue(end.point.name)
                    when (end.endDirection) {
                        Direction.LEFT -> error("KABOOM")
                        Direction.RIGHT -> {
                            if (endRoom.lr != null) {
                                return distance.getValue(ns.right) + endRoom.lr.weight
                            }
                        }
                        Direction.UP -> {
                            if (endRoom.lu != null) {
                                return distance.getValue(ns.right) + endRoom.lu.weight
                            }
                        }
                        Direction.DOWN -> {
                            if (endRoom.ld != null) {
                                return distance.getValue(ns.right) + endRoom.ld.weight
                            }
                        }
                    }
                }
            }

            if (ns.up != null && enter != Direction.UP) {
                if (r.lu != null && enter == Direction.LEFT) {
                    if (distance.getValue(ns.up) > distance.getValue(room) + r.lu.weight) {
                        distance[ns.up] = distance.getValue(room) + r.lu.weight + 1
                        pq.add(ns.up to Direction.DOWN)
                    }
                }
                if (r.ur != null && enter == Direction.RIGHT)  {
                    if (distance.getValue(ns.up) > distance.getValue(room) + r.ur.weight) {
                        distance[ns.up] = distance.getValue(room) + r.ur.weight + 1
                        pq.add(ns.up to Direction.DOWN)
                    }
                }
                if (r.ud != null && enter == Direction.DOWN) {
                    if (distance.getValue(ns.up) > distance.getValue(room) + r.ud.weight) {
                        distance[ns.up] = distance.getValue(room) + r.ud.weight + 1
                        pq.add(ns.up to Direction.DOWN)
                    }
                }
                if (end.point == ns.up) {
                    val endRoom = rooms.getValue(end.point.name)
                    when (end.endDirection) {
                        Direction.LEFT -> {
                            if (endRoom.ld != null) {
                                return distance.getValue(ns.up) + endRoom.ld.weight
                            }
                        }
                        Direction.RIGHT -> {
                            if (endRoom.dr != null) {
                                return distance.getValue(ns.up) + endRoom.dr.weight
                            }
                        }
                        Direction.UP -> {
                            if (endRoom.ud != null) {
                                return distance.getValue(ns.up) + endRoom.ud.weight
                            }
                        }
                        Direction.DOWN -> error("KABOOM")
                    }
                }
            }

            if (ns.down != null && enter != Direction.DOWN) {
                if (r.ld != null && enter == Direction.LEFT) {
                    if (distance.getValue(ns.down) > distance.getValue(room) + r.ld.weight) {
                        distance[ns.down] = distance.getValue(room) + r.ld.weight + 1
                        pq.add(ns.down to Direction.UP)
                    }
                }
                if (r.dr != null && enter == Direction.RIGHT)  {
                    if (distance.getValue(ns.down) > distance.getValue(room) + r.dr.weight) {
                        distance[ns.down] = distance.getValue(room) + r.dr.weight + 1
                        pq.add(ns.down to Direction.UP)
                    }
                }
                if (r.ud != null && enter == Direction.UP) {
                    if (distance.getValue(ns.down) > distance.getValue(room) + r.ud.weight) {
                        distance[ns.down] = distance.getValue(room) + r.ud.weight + 1
                        pq.add(ns.down to Direction.UP)
                    }
                }
                if (end.point == ns.down) {
                    val endRoom = rooms.getValue(end.point.name)
                    when (end.endDirection) {
                        Direction.LEFT -> {
                            if (endRoom.lu != null) {
                                return distance.getValue(ns.down) + endRoom.lu.weight
                            }
                        }
                        Direction.RIGHT -> {
                            if (endRoom.ur != null) {
                                return distance.getValue(ns.down) + endRoom.ur.weight
                            }
                        }
                        Direction.UP -> error("KABOOM")
                        Direction.DOWN -> {
                            if (endRoom.ud != null) {
                                return distance.getValue(ns.down) + endRoom.ud.weight
                            }
                        }
                    }
                }
            }
        }

        return Long.MAX_VALUE
    }

    private fun endPointDirection(end: RoomPoint, roomsWidth: Int) = when (true) {
        (end.point.x == 0) -> Direction.LEFT
        (end.point.x == roomsWidth - 1) -> Direction.RIGHT
        (end.point.y == 0) -> Direction.UP
        (end.point.y == roomsWidth - 1) -> Direction.DOWN
        else -> error("KABOOM")
    }

    private fun oneDirectionDijkstra(starts: List<RoomPoint>, ends: List<RoomPoint>, roomNeighbours: Map<RoomPoint, RoomNeighbours>, rooms: Map<String, RoomWays>, roomsWidth: Int, startDirection: Direction): Way? {
        val distances = mutableListOf<Long>()
        for (start in starts) {
            for (end in ends) {
                distances.add(roomDijkstra(start, EndRoomPoint(end, endPointDirection(end, roomsWidth)), roomNeighbours, rooms, startDirection))
            }
        }

        val min = distances.filter { it > 0 }.minOf { it }
        if (min == Long.MAX_VALUE) {
            return null
        }
        return Way(min)
    }

    private fun roomFullDijkstra(roomNeighbours: Map<RoomPoint, RoomNeighbours>, rooms: Map<String, RoomWays>, roomsWidth: Int): RoomWays {
        val startsL = roomNeighbours.keys.filter { it.point.x == 0 }
        val startsR = roomNeighbours.keys.filter { it.point.x == roomsWidth - 1 }
        val startsU = roomNeighbours.keys.filter { it.point.y == 0 }
        val startsD = roomNeighbours.keys.filter { it.point.y == roomsWidth - 1 }

        return RoomWays(
            lr = oneDirectionDijkstra(startsL, startsR, roomNeighbours, rooms, roomsWidth, Direction.LEFT),
            ld = oneDirectionDijkstra(startsL, startsD, roomNeighbours, rooms, roomsWidth, Direction.LEFT),
            lu = oneDirectionDijkstra(startsL, startsU, roomNeighbours, rooms, roomsWidth, Direction.LEFT),
            ud = oneDirectionDijkstra(startsU, startsD, roomNeighbours, rooms, roomsWidth, Direction.UP),
            ur = oneDirectionDijkstra(startsU, startsR, roomNeighbours, rooms, roomsWidth, Direction.UP),
            dr = oneDirectionDijkstra(startsD, startsR, roomNeighbours, rooms, roomsWidth, Direction.DOWN),
        )
    }

    override fun partOne(lines: List<String>): String {
        val rooms = parse(lines)
        val roomsWidth = rooms.values.first().width
        var roomsWays = rooms.map { it.key to RoomWays(it.value.wayLr, it.value.wayLd, it.value.wayLu, it.value.wayUd, it.value.wayUr, it.value.wayDr) }.toMap()

        for (i in 0 until 9) {
            val roomsNeighbours = rooms.map { it.key to roomNeighbours(it.key, rooms, roomsWays) }.toMap()
            roomsWays = rooms.keys.associateWith { roomName -> roomFullDijkstra(roomsNeighbours.getValue(roomName), roomsWays, roomsWidth) }
        }

        return roomsWays.getValue("T").lr!!.weight.toString()
    }

    override fun partTwo(lines: List<String>): String {
        return "Merry christmas!"
    }
}