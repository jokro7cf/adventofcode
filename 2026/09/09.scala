package aoc2026.day09;

import scala.collection.immutable.Nil
import scala.util.Random
import java.nio.file.Files
import java.nio.file.Path
def parse(line: String, rowNum: Int) = 
    line.zipWithIndex.map((c,i) => (rowNum, i) -> c)
type Board = Map[(Int,Int), Char]

type Neighbours = (left: Char, right: Char, above: Char, below: Char)
type NeighbourConnections = (left : Boolean, right : Boolean, above : Boolean, below : Boolean)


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

def neighborCanConnect(nghb: Neighbours): NeighbourConnections = 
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

def compute_possible_shapes(): Array[Set[Char]] = 
    def possible_shapes(canConnect: NeighbourConnections): Set[Char] =
        (if canConnect.left && canConnect.right then Set('-') else Set() )++
        (if canConnect.left && canConnect.above then Set('J') else Set() )++ 
        (if canConnect.right && canConnect.above then Set('L') else Set()) ++ 
        (if canConnect.below && canConnect.above then Set('|') else Set()) ++ 
        (if canConnect.below && canConnect.right then Set('F') else Set()) ++
        (if canConnect.below && canConnect.left then Set('7') else Set())
    val array = Array.fill[Set[Char]](16)(Set())
    Set("left", "right", "above", "below").subsets(2).map(s =>
        val cons = (left = s.contains("left"), right = s.contains("right") , above = s.contains("above"), below = s.contains("below"))
        val shapes = possible_shapes(cons)
        val index = connection_index(cons)
        (index, shapes)
    ).foreach((i, s) => array(i) = s)
    println(array)
    array
def connection_index(canConnect: NeighbourConnections): Int = 
    def asInt(bool: Boolean): Int = if bool then 1 else 0
    asInt(canConnect.left) << 0 | asInt(canConnect.left) << 0 | asInt(canConnect.above) << 2 | asInt(canConnect.below) << 3 

val shape_combinations: Array[Set[Char]] = compute_possible_shapes()

// Statically compute this in advance
def fitting_shapes(neigbords: Neighbours) = 
    /*val canConnect = neighborCanConnect(neigbords)
    val (a,b,c,d) = canConnect
    // Need exactly two
    if a && b && c && d || (a^b^c^d) then Set()*/
    shape_combinations(connection_index(neighborCanConnect(neigbords)))




def infer_until_stable(board: Board) : Board =
    val newBoard = board.map((k,v) => k -> infer(board)(k, v)).toMap.withDefaultValue('#')
    if newBoard != board then
        infer_until_stable(newBoard)
    else
        newBoard

def connectionOffsets(shape: Char): ((Int, Int), (Int, Int)) = 
    shape match
        case '-' => ((0, -1), (0, 1))
         case   'J' => ((-1, 0), (0, -1))
         case   'L' => ((-1, 0), (0, 1))
         case   '|' => ((-1, 0), (1, 0))
         case   'F' => ((0, 1), (1, 0))
        case '7'  => ((1, 0), (0, -1))



// Asumming connections are correct
def find_component(board: Board, row: Int, col: Int, in_component: Set[(Int, Int)] = Set()) : Set[(Int, Int)] = 
    val shape = board((row, col))
    //println(s"Getting neigbors of $shape at $row, $col")
    val ((a_row, a_col), (b_row, b_col)) = connectionOffsets(shape)
    val (a_pos,b_pos) = ((row + a_row, col + a_col), (row + b_row, col + b_col))
    if !in_component.contains(a_pos) then
        find_component(board, a_pos._1, a_pos._2, in_component ++ Set(a_pos))
    else if !in_component.contains(b_pos) then
        find_component(board, b_pos._1, b_pos._2, in_component ++ Set(b_pos))
    else
        in_component

def isClosed(board: Board, positions: Set[(Int, Int)]): Boolean =
    //println("is closed = ?") 
    find_component(board, positions.head._1, positions.head._2).equals(positions)
    

def fill_arbitrary(board: Board, open_pos: List[(Int, Int)], all_positions: Set[(Int, Int)]): Either[Board, Option[Set[(Int, Int)]]] = 
    if Math.random() < 0.01 then println(open_pos.size)
    if open_pos.isEmpty then
        if isClosed(board, all_positions) then Left(board) else Right(None)
    else if board(open_pos.head) != '.' then
        fill_arbitrary(board, open_pos.tail, all_positions)
    else
        val pivot = 0 // Random().between(0, open_pos.size)
        val head = open_pos(pivot)
        val next = open_pos.slice(0, pivot) ++ open_pos.slice(pivot + 1, open_pos.size)
        //val split = open_pos.splitAt(pivot-1)
        //val next = split._1.dropRight(1) ++ split._2.tail
        if (1 + next.size) != open_pos.size then throw new RuntimeException("Split not right")
        val neighbors = getNeighbours(board, head._1, head._2)
        val possible_shapes = fitting_shapes(neighbors)
        if possible_shapes.isEmpty then
            //Right(Some(getNeighbourPos(head._1, head._2)))
            Right(None)
        else
            def find_first_working(shapes: Set[Char]): Either[Board, Option[Set[(Int, Int)]]] = 
                if shapes.isEmpty then
                    //Right(Some(getNeighbourPos(head._1, head._2)))
                    Right(None)
                else
                    fill_arbitrary(infer_until_stable(board + ((head, shapes.head))), next, all_positions) match 
                        case Right(None) => find_first_working(shapes.tail)
                        case Right(Some(blame)) => 
                            if blame.contains(head) then 
                                println(s"Our $head blame, testing next")
                                find_first_working(shapes.tail)
                            else
                                println(s"not our $head blame = $blame, bubbling up")
                                Right(Some(blame))
                        case Left(board) => Left(board)
            find_first_working(possible_shapes)

def find_closed_variant(board: Board): Option[Board] = 
    val res = fill_arbitrary(board, board.filter((k,v) => v == '.').keySet.toList.sorted, board.filter((k,v) => v != '#').keySet)
    res match
        case Left(closedBoard) => Some(closedBoard)
        case Right(_) => None
    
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

def formatBoard(board: Board) = 
    val rows = board.keys.map(_._1).max + 1
    val cols = board.keys.map(_._2).max + 1
    Range(0, rows).map(row => Range(0, cols).map(col => board((row, col))).mkString).mkString("\n")
def printBoard(board: Board) =
    println(formatBoard(board))
def total_cost(board: Board): Long = board.map(print_cost).sum

def printCost(board: Board) =
    println(total_cost(board))

@main def AOC2026(args: String*): Unit =
    val board = read_board("2026/09/input")
    infer(board)((0,0), board((0,0)))
    val filledBoard = infer_until_stable(board)
    println(filledBoard)
    //val filledExampleBoard = read_board("2026/09/example_result")
    //println(filledBoard == filledExampleBoard)
    //printBoard(filledBoard)
    printCost(filledBoard)
    Files.writeString(Path.of("2026/09/input_filled"), formatBoard(filledBoard))

    val closedExBoard = read_board("2026/09/example_closed")
    println(isClosed(closedExBoard, closedExBoard.filter((k,v) => v != '#').keySet))
    printCost(closedExBoard)
    val closedBoard = find_closed_variant(filledBoard)
    println(s"Got a closed board? ${closedBoard.isDefined}")
    closedBoard.foreach(printBoard)
    closedBoard.foreach(printCost)
