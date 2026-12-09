package aoc2026.day09;

import scala.collection.immutable.Nil
def parse(line: String, rowNum: Int) = 
    line.zipWithIndex.map((c,i) => (rowNum, i) -> c)
type Board = Map[(Int,Int), Char]

type Neighbours = (left: Char, right: Char, above: Char, below: Char)

def getNeighbours(board: Board, row: Int, col: Int): Neighbours =
    val left = board((row, col - 1))
    val right = board((row, col + 1))
    val above = board((row-1, col))
    val below = board((row+1, col))
    (left = left, right = right, above = above, below = below)

def neighborCanConnect(nghb: Neighbours) = 
    def is_one_of(c: Char)(a: Char, b: Char, d: Char, e: Char) = c == a || c == b || c == d || c == e
    val (left = left, right = right, above = above, below = below) = nghb
    val leftConnected = is_one_of(left)('-', 'F', 'L', '.')
    val rightConnected = is_one_of(right)('-', '7', 'J', '.')
    val aboveConnected = is_one_of(above)('|', '7', 'F', '.')
    val belowConnected = is_one_of(below)('|', 'L', 'J', '.')
    (left = leftConnected, right = rightConnected, above = aboveConnected, below = belowConnected)

def neighborAreConnected(nghb: Neighbours) = 
    def is_one_of(c: Char)(a: Char, b: Char, d: Char) = c == a || c == b || c == d
    val (left = left, right = right, above = above, below = below) = nghb
    val leftConnected = is_one_of(left)('-', 'F', 'L')
    val rightConnected = is_one_of(right)('-', '7', 'J')
    val aboveConnected = is_one_of(above)('|', '7', 'F')
    val belowConnected = is_one_of(below)('|', 'L', 'J')
    (left = leftConnected, right = rightConnected, above = aboveConnected, below = belowConnected)
def infer(board: Board)(pos: (Int,Int), current: Char): Char = 
    if current != '.' then
        current
    else
        val (row, col) = pos
        val nghbO = getNeighbours(board, row, col)
        val canConnect = neighborCanConnect(nghbO)
        val conSum: Int = List(canConnect.above, canConnect.below, canConnect.left, canConnect.right).count(a => a)
        //val nghbList = List(nghb.above, nghb.below, nghb.left, nghb.right)
        if conSum == 2 then
            canConnect match
                case (left = true, right = true) => '-'
                case (left = true, above = true) => 'J'
                case (right = true, above = true) => 'L'
                case (below = true, above = true) => '|'
                case (below = true, right = true) => 'F'
                case (below = true, left = true) => '7'
                case _ => throw new RuntimeException("Two should be connected")
        else
            neighborAreConnected(nghbO) match
                case (left = true, right = true) => '-'
                case (left = true, above = true) => 'J'
                case (right = true, above = true) => 'L'
                case (below = true, above = true) => '|'
                case (below = true, right = true) => 'F'
                case (below = true, left = true) => '7'
                case _ => current

def fitting_shapes(neigbords: Neighbours) = 
    val canConnect = neighborCanConnect(neigbords)
    
    (if canConnect.left && canConnect.right then Set('-') else Set() )++
    (if canConnect.left && canConnect.above then Set('J') else Set() )++ 
    (if canConnect.right && canConnect.above then Set('L') else Set()) ++ 
    (if canConnect.below && canConnect.above then Set('|') else Set()) ++ 
    (if canConnect.below && canConnect.right then Set('F') else Set()) ++
    (if canConnect.below && canConnect.left then Set('7') else Set())




def infer_until_stable(board: Board) : Board =
    val newBoard = board.map((k,v) => k -> infer(board)(k, v)).toMap.withDefaultValue('#')
    if newBoard != board then
        infer_until_stable(newBoard)
    else
        newBoard

def isClosed(board: Board): Boolean = false

def fill_arbitrary(board: Board): Option[Board]

def cost_of_shape(char: Char) =
    char match
        case '|' => 2
        case '-' => 3
        case 'F' => 5
        case '7' => 7
        case 'L' => 11
        case 'J' => 13
        case '#' | '.' => 0

def print_cost(pos: (Int, Int), shape: Char): Long =
    cost_of_shape(shape) * (1 + pos._1 + pos._2 * 1000)

def read_board(path: String): Board = scala.io.Source.fromFile(path).getLines().zipWithIndex.flatMap(parse.tupled).toMap[(Int,Int), Char].withDefaultValue('#')

def printBoard(board: Board) =
    val rows = board.keys.map(_._1).max + 1
    val cols = board.keys.map(_._2).max + 1
    val str = Range(0, rows).map(row => Range(0, cols).map(col => board((row, col))).mkString).mkString("\n")
    println(str)
@main def AOC2026(args: String*): Unit =
    val board = read_board("2026/09/input")
    infer(board)((0,0), board((0,0)))
    val filledBoard = infer_until_stable(board)
    //println(filledBoard)
    val filledExampleBoard = read_board("2026/09/example_result")
    println(filledBoard == filledExampleBoard)
    printBoard(filledBoard)
    println(filledBoard.map(print_cost).sum)