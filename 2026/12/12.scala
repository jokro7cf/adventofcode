package aoc2026.day12;

import scala.collection.mutable.PriorityQueue
import scala.annotation.nowarn

case class Room(name: Char, recForm: List[String], mundaneForm: List[String], mundaneCost: Map[Char, Long])

def doorConnection(a: Char, b: Char) : Char = 
    val sorted = if a < b then (a,b) else (b,a)
    sorted match
        case ('a', 'b') => '|'
        case ('a', 'l') => 'J'
        case ('a', 'r') => 'L'
        case ('b', 'l') => '7'
        case ('b', 'r') => 'F'
        case ('l', 'r') => '-'
        case _ => ???

type Node = (Int, Int, Char)

case class Edges(allEdges: Map[Set[Node], Long], byNode: Map[Node, List[(Node, Long)]])

object Edges:
    def fromAllEdges(edges: Map[Set[Node], Long]): Edges = 
        val byNode = edges.foldLeft(Map[Node, List[(Node, Long)]]())((map, edge) => 
            val (nodes, cost) = edge
            val a = nodes.head
            val b = nodes.iterator.drop(1).next()
            map + ((a, map.getOrElse(a, List()).appended((b, cost)))) + 
             ((b, map.getOrElse(b, List()).appended((a, cost))))
        )
        Edges(edges, byNode)

type Graph = (List[Node], Edges)

def asGraph(floor: List[String], cost: Function2[Char, Char, Option[Long]]): Graph = 
    val begin = System.nanoTime()
    val doors = Set('a', 'b', 'l', 'r')
    val twoDoorsSets = doors.subsets(2).toList
    val interestingEdge = Set((3,0, 'a'), (3,0,'r'))
    val vertices = 
        for (row, rowI) <- floor.zipWithIndex
            (room, colI) <- row.zipWithIndex
            door <- doors
        yield (rowI, colI, door)
    val edges = 
        ( for (row, rowI) <- floor.zipWithIndex
            (room, colI) <- row.zipWithIndex
            twoDoors <- twoDoorsSets
            conShape = doorConnection(twoDoors.head, twoDoors.tail.head)
            edge = Set((rowI, colI, twoDoors.head), (rowI, colI, twoDoors.tail.head))
            connectionCost <- cost(room, conShape)
        yield  edge -> connectionCost).toMap
    val roomConnections = 
        (for 
            rows <- Range(0, floor.length).sliding(2)
            col <- Range(0, floor.length)
        yield Set((rows.head, col, 'b'), (rows.tail.head, col, 'a')) -> 1L).toMap ++ 
        (for 
            cols <- Range(0, floor.length).sliding(2)
            row <- Range(0, floor.length)
        yield Set((row, cols.head, 'r'), (row, cols.tail.head, 'l')) -> 1L).toMap
    (vertices, Edges.fromAllEdges(edges ++ roomConnections))

def get_reachable_nodes(edges: Edges)(node: Node) = 
    edges.byNode.getOrElse(node, List())

def getDoor(pos: (Int, Int)): Char = 
     pos match
        case (a,b) if a == 0 => 'a'
        case (a,b) if b == 0 => 'l'
        case (a,b) if a < b => 'r'
        case (a,b) if a > b => 'b'
        case _ => ???

def manhattan_dist(a: (Int, Int), b: (Int, Int)): Long = 
    Math.abs(a._1 - b._1) + Math.abs(a._2 - b._2)

def dijkstra(start: (Int, Int), goal: (Int, Int), graph: Graph): Option[Long] = 
    val (nodes, edges) = graph
    val endNode = (goal._1, goal._2, getDoor(goal))

    def visit(queue : PriorityQueue[(Node, Long, Long)], distances: Map[Node, Long]): Option[Long] = 
        queue.headOption match
            case Some((node,dist,_)) => 
                if node == endNode then
                    Some(dist)
                else
                    val newDists = distances + (node -> dist)
                    val reachableNewNodes = get_reachable_nodes(edges)(node)
                    val newQueue = queue.tail ++ reachableNewNodes.filterNot((k,c) => distances.contains(k))
                        .map((oNode, c) => (oNode, dist + c, manhattan_dist((oNode._1, oNode._2), (endNode._1, endNode._2))))
                    visit(newQueue.filterNot(n => newDists.contains(n._1)), newDists)
            case None => 
                None

    val startNode = (start._1, start._2, getDoor(start))
    // We are using A* and add manhatten distance to prioritize close positions
    val queue = PriorityQueue((startNode, 0L, manhattan_dist(start, goal)))(using Ordering.by[(Node, Long, Long), Long](entry => entry._2 + entry._3).reverse)
    visit(queue, Map())


def getCostOfPassing(floor: List[String], roomPassingCost: Function2[Char, Char, Option[Long]]) : Map[Char, Long] =
    val graph = asGraph(floor, roomPassingCost)
    val middle = floor.length / 2
    val allDoors = Set((0, middle), (middle, 0), (floor.length -1, middle), (middle, floor.length -1))

    (for 
        twoDoors <- allDoors.subsets(2)
        asConChar = doorConnection(getDoor(twoDoors.head), getDoor(twoDoors.tail.head))
        cost <- dijkstra(twoDoors.head, twoDoors.tail.head, graph)
    yield (asConChar -> cost)).toMap

def getMundanceCost(mundaneForm: List[String]) : Map[Char, Long] =
    getCostOfPassing(mundaneForm, (floor, movement) => if floor != '#' then Some(0) else None)

def read_next_rom(lines: List[String]): List[Room] = 
    val recModeStart = 2
    val recModeEnd = lines.indexOf("", recModeStart) - 1
    val mundModeStart = lines.indexOf("", recModeEnd) + 1
    val mundModeEnd = lines.indexOf("", mundModeStart) - 1
    lines.head match
        case s"Room \"$name\":" => 
            val recMode = lines.slice(recModeStart, recModeEnd + 1)
            val mundMode = lines.slice(mundModeStart, mundModeEnd + 1)
            val rest = lines.slice(Math.min(lines.length, mundModeEnd + 3), lines.length)
            List(Room(name.charAt(0), recMode, mundMode, getMundanceCost(mundMode))) ++ (if !rest.isEmpty then read_next_rom(rest) else List())
        
    

def read_rooms(path: String): List[Room] = 
    read_next_rom(scala.io.Source.fromFile(path).getLines().toList)

def nextRecursionLevel(rooms: List[Room], cost: Map[Char, Map[Char, Long]]): Map[Char, Map[Char, Long]] = 
    rooms.map(room => room.name -> getCostOfPassing(room.recForm, (rName, mov) => cost(rName).get(mov))).toMap

def expandRec(rooms: List[Room], cost: Map[Char, Map[Char, Long]], count: Int): Map[Char, Map[Char, Long]] =
    println(count)
    if count == 0 then
        cost
    else
        expandRec(rooms, nextRecursionLevel(rooms, cost), count - 1)

@main def AOC2026(args: String*): Unit =
    val rooms = read_rooms("2026/12/input")
    val room = rooms(0)
    //println(rooms.map(r => r.mundaneCost))

    val costs = expandRec(rooms, rooms.map(r => r.name -> r.mundaneCost).toMap, 9)
    println(costs)
    println(costs('T')('-'))
