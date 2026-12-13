package aoc2026.day03;

def parse(str: String): List[Boolean] =
    str.map(_ == '#').toList 

def anytree(l: List[Boolean]): Boolean =
    l.exists(_ == true)

type Trees = List[Boolean]

case class Grid(byrows: List[Trees], populated_cols: List[Boolean], populated_rows: List[Boolean])

def test_is_square(grid: Grid, a: (Int, Int), rotation: Int)(size: Int): Int =
    // For rotation we rotation as an offset from the usual corners
    var (row, col) = a
    col -= rotation // The coordinates passed of the top left corner do not have the tree at the usual corner but already rotated in. So we correct that here
    val square = for 
        corner_exists <- grid.byrows.lift(row + size).flatMap(_.lift((col + size -rotation)))
        right_top_exists <- grid.byrows.lift(row + rotation).flatMap(_.lift((col + size)))
        left_bot_exists <- grid.byrows.lift(row + size - rotation).flatMap(_.lift((col)))
    yield corner_exists && right_top_exists && left_bot_exists
    square match
        case Some(true) => {
            //println(s"Detected on coords ${row}${col+rotation} with rotation = $rotation   ${row + size},${col + size -rotation}   ${row + rotation}, ${col + size}       ${row + size - rotation},${col}")
            1
        }
        case _ => 0

def count_squares_with_corner(row: Int, col: Int, grid: Grid, rotation: Int): Int =
    val grid_size = Math.max(grid.populated_cols.length, grid.populated_rows.length)

    Seq.range(1, grid_size)
        .filter(_ > rotation)
        //.filter(dist => row + dist < grid.populated_rows.length && col + dist < grid.populated_cols.length)
        .map(test_is_square(grid, (row, col), rotation))
        .sum

def count_squares_in_row(row: Int, grid: Grid, with_rot: Boolean): Int=
    grid.byrows(row).zipWithIndex.filter((t,i) => t== true).map((tree, colInd) => {
        val maxRot = if with_rot == false then 1 else colInd +1
        //println(s"$maxRot")
        Seq.range(0, maxRot)
            .map(rot => count_squares_with_corner(row, colInd, grid, rot))
            .sum
    }).sum

def count_squares(grid: Grid, with_rot: Boolean): Int=
    grid.populated_rows.zipWithIndex.filter((populated,i) => populated== true).map((p,i) => count_squares_in_row(i, grid, with_rot)).sum

@main def AOC202601(args: String*): Unit =
    val lines = scala.io.Source.fromFile("2026/03/input").getLines().toList

    val byrows = lines.map(parse)
    val bycols = byrows.transpose
    
    val populated_rows = byrows.map(anytree)
    val populated_cols = bycols.map(anytree)

    println(count_squares(Grid(byrows, populated_cols, populated_rows), false))
    println(count_squares(Grid(byrows, populated_cols, populated_rows), true))
