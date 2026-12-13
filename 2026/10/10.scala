package aoc2026.day10;

import scala.collection.immutable.Nil
import scala.collection.mutable.PriorityQueue
import scala.math.Ordered.orderingToOrdered
import aoc2026.{day10 => dists}
def parse(line: String, rowNum: Int) = 
    line.zipWithIndex.map((c,i) => (rowNum, i) -> c)
type Board = Map[(Int,Int), Char]

type Neighbours = (left: Char, right: Char, above: Char, below: Char)

def getNeighbourPos(row: Int, col : Int) =
    Set((row, col - 1),
    (row, col + 1),
    (row-1, col),
    (row+1, col))

def getNeighbours(board: Board, row: Int, col: Int): Neighbours =
    val left = board((row, col - 1))
    val right = board((row, col + 1))
    val above = board((row-1, col))
    val below = board((row+1, col))
    (left = left, right = right, above = above, below = below)

def bfs(board: Board)(start: (Int, Int)) : Map[(Int, Int), Int] = 
    def not_visited(levels: Map[(Int, Int), Int])(pos: (Int, Int)): Boolean = !levels.contains(pos)

    def visit(stack: List[(Int, Int)], levels: Map[(Int, Int), Int]): Map[(Int, Int), Int] =
        stack match
            case top :: restOfStack => 
                val next = getNeighbourPos(top._1, top._2).filter(pos => board(pos) != '#').filter(not_visited(levels))
                visit(restOfStack ++ next, levels ++ next.map(c => (c, levels(top) + 1)))
            case Nil => levels
    visit(List(start), Map((start, 0)))

type MultiPos = List[(Int, Int)]

def maxDist(board: Board, distCache: Map[(Int, Int), Int])(pos: MultiPos) = 
    val shelters = board.filter((p,s) => s == 'S').keys
    def get_distance(pos: (Int, Int)) = 
        val dists = bfs(board)(pos)
        shelters.map(shelter => dists.getOrElse(shelter, Int.MaxValue)).min
    val d = pos.map(p => p -> distCache.getOrElse(p, get_distance(p)))
    (d.map(_._2).max, distCache ++ d)

def multiDijkstra(board: Board) = 
    printBoard(board)
    def dijkstra(heap: PriorityQueue[(Int, MultiPos, Int)], levels: Map[MultiPos, Int], distCache: Map[(Int, Int), Int]): Map[MultiPos, Int] =
        def getMove(dir: (Int, Int)) = 
            val pos = heap.head._2
            pos.map(p => 
                val movedPos = (p._1 + dir._1, p._2 + dir._2)
                val shape = board(movedPos)
                if shape != '#' then
                    movedPos
                else
                    p
                )
        val newLevels = levels + ((heap.head._2 -> heap.head._1))
        if getMove((0,0)).find(p => board(p) != 'S').isEmpty then
            println("Found solution")
            newLevels
        else
            val moves = List(getMove((1, 0)), getMove((0, 1)), getMove((-1, 0)), getMove((0, -1)))
            val filteredMoves = moves.filter(move => !newLevels.contains(move))
            val headLevel = heap.head._1
            val (distances, newDistCache) = filteredMoves.foldLeft((List[Int](), distCache))((acc, move) => 
                val (dist, newCache) = maxDist(board, acc._2)(move)
                (acc._1.appended(dist), newCache)
                )

            //val headDist = heap.head._3
            val newMoves = filteredMoves.zip(distances)//.filter((m, d) => d <= headDist + 1)
            val newHeap = (heap.tail ++ newMoves.map(move => (headLevel + 1, move._1, move._2))).filter(t => !newLevels.contains(t._2))
            //val newLevels = levels ++ newMoves.map(move => move._1 -> (headLevel + 1))
            dijkstra(newHeap, newLevels, newDistCache)

    val starts = board.filter((p, shape) => shape == '@').keys.toList
    val heap = PriorityQueue((0, starts, Int.MaxValue-50))(using Ordering.by[(Int, MultiPos, Int), Int](tup => tup._1 + tup._3).reverse)
    dijkstra(heap, Map(starts -> 0), Map())
def read_next_boards(lines: List[String]): List[Board] = 
    val split = lines.indexOf("")
    split match
        case -1 => List(lines.zipWithIndex.flatMap(parse.tupled).toMap[(Int,Int), Char])
        case _ => 
            val (here, next) = lines.splitAt(split) 
            List(here.zipWithIndex.flatMap(parse.tupled).toMap[(Int,Int), Char]) ++ read_next_boards(next.tail)
        
    


def read_boards(path: String): List[Board] = 
    read_next_boards(scala.io.Source.fromFile(path).getLines().toList)

def formatBoard(board: Board) = 
    val rows = board.keys.map(_._1).max + 1
    val cols = board.keys.map(_._2).max + 1
    Range(0, rows).map(row => Range(0, cols).map(col => board((row, col))).mkString).mkString("\n")
def printBoard(board: Board) =
    println(formatBoard(board))

def find_shelter_distance(board: Board)(robot: (Int, Int)): Long = 
    val distances = bfs(board)(robot)
    board.filter((pos, shape) => shape == 'S').keys.map((pos) => distances.getOrElse(pos, Int.MaxValue)).min

def getCost(board: Board): Long =
    val robots = board.filter((pos, shape) => shape == '@').keys.toList
    robots.map(find_shelter_distance(board)).sum

def getMultiCost(board: Board): Long =
    multiDijkstra(board).filter((k,v) => k.find(p => board(p) !='S').isEmpty).head._2.toLong
@main def AOC2026(args: String*): Unit =
    val boards = read_boards("2026/10/input")
    val costs = boards.map(getCost)
    println(costs.product)

    val costsMul = boards.map(getMultiCost)
    println(costsMul)
    println(costsMul.product)
