package aoc2026.day10;

import scala.collection.immutable.Nil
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

def read_next_boards(lines: List[String]): List[Board] = 
    val split = lines.indexOf("")
    split match
        case -1 => List(lines.zipWithIndex.flatMap(parse.tupled).toMap[(Int,Int), Char])
        case _ => 
            val (here, next) = lines.splitAt(split) 
            List(here.zipWithIndex.flatMap(parse.tupled).toMap[(Int,Int), Char]) ++ read_next_boards(next.tail)
        
    


def read_boards(path: String): List[Board] = 
    read_next_boards(scala.io.Source.fromFile(path).getLines().toList)
    //.getLines().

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
@main def AOC2026(args: String*): Unit =
    val boards = read_boards("2026/10/input")
    val costs = boards.map(getCost)
    println(costs.product)
