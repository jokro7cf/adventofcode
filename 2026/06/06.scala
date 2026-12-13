package aoc2026.day06;

import scala.collection.immutable.Nil

type Connections = Map[Int, Set[Int]]
def connect(conns: Connections, a: Int, b: Int): Connections = 
    conns + ((a, conns.getOrElse(a, Set[Int]()) + b),(b, conns.getOrElse(b, Set[Int]()) + a))

def parse(connections: Connections, line: String) : Connections =
    line match
        case s"$a-$bs" => bs.split(',').foldLeft(connections)((cons, b) => connect(cons, a.toInt, b.toInt))


def bfs(connections: Connections)(start: Int) : Map[Int, Int] = 
    def not_visited(levels: Map[Int, Int])(lamp: Int): Boolean = !levels.contains(lamp)

    def visit(stack: List[Int], levels: Map[Int, Int]): Map[Int, Int] =
        stack match
            case top :: restOfStack => 
                val next = connections(top).filter(not_visited(levels))
                visit(restOfStack ++ next, levels ++ next.map(c => (c, levels(top) + 1)))
            case Nil => levels
    visit(List(start), Map((start, 0)))

def manhattan_dist(a: (Int, Int), b: (Int, Int)): Int = 
    Math.abs(a._1 - b._1) + Math.abs(a._2 - b._2)

def coords_around(point: (Int, Int), dist: Int): Set[(Int, Int)] = 
    val coors = for 
        a <- point._1 - dist to point._1 + dist
        // For fixed coordinate, there are two spots on the circle around point
        d = dist - Math.abs(point._1 - a)
        b <- List(point._2 + d, point._2 - d)
    yield (a,b)
    coors.toSet

def getCorners(conns: Map[Int, Set[Int]]): Iterable[Int] =  conns.filter((k, v) => v.size == 2).keys

def assign_coordinates(connections: Connections): (x: Map[Int, Int], y: Map[Int, Int]) = 
    val corners = getCorners(connections)
    val distances = corners.map(corner => corner -> bfs(connections)(corner)).toMap
    val dists = for 
        cornerA <- corners
        cornerB <- corners
        if cornerA != cornerB
    yield distances(cornerA)(cornerB)
    
    val sideLength = dists.min
    val topLeft = corners.head
    val nextCorners = for 
        corner <- corners
        if corner != topLeft
        if distances(topLeft)(corner) == sideLength
    yield corner
    val topRight = nextCorners.head
    val botLeft = nextCorners.tail.head
    // val botRight = (corners.toSet -- Set(topLeft, topRight, botLeft)).head

    val yCoords = connections.keys.map(id => id -> (distances(topLeft)(id) - distances(topRight)(id) + sideLength) / 2).toMap
    val xCoords = connections.keys.map(id => id -> (distances(topLeft)(id) - distances(botLeft)(id) + sideLength) / 2).toMap
    
    (xCoords, yCoords)

def remove_outer_layer(connections: Connections): Connections =
    val outer_layer = connections.filter((id, cons) => cons.size < 4).keySet
    for 
        (id, cons) <- connections
        if cons.size == 4
    yield (id, cons -- outer_layer)

def all_layers(connections: Connections): List[Connections] = 
    if connections.isEmpty then
        List()
    else
        List(connections) ++ all_layers(remove_outer_layer(connections))

@main def AOC2026(args: String*): Unit =
    val init: Connections = Map[Int, Set[Int]]().withDefaultValue(Set[Int]())
    val connections = scala.io.Source.fromFile("2026/06/input").getLines().foldLeft(init)(parse)

    // Part 1 - Idea: Use BFS to find a point that has equal distance to all corners
    val corners = getCorners(connections)
    println(corners)
    val depths = corners.map(bfs(connections))
    val center = connections.keys.filter(a => depths.map(m => m(a)).toSet.size == 1)
    println(center)

    // Part 2 - Idea: BFS gives the manhattan distance. Determine manhattan distance to the three coords we know. 
    // In my input there was one with small distance to Id 2. We enumerate all coords around ID 2 and test if any of them have the right distance to the other coords.
    val distances = bfs(connections)(2026)
    val distTo1 = distances(1)
    val distTo2 = distances(2)
    val distTo3 = distances(3)
    println(s"1 = $distTo1,   2 = $distTo2,  3 = $distTo3")
    println(
        for 
            coords <- coords_around((29, 59), distTo2)
            if manhattan_dist(coords, (47, 30)) == distTo1
            if manhattan_dist(coords, (56, 35)) == distTo3
        yield coords
    )

    val coordinates = assign_coordinates(connections)
    val matrix: Map[(Int, Int), Int] = coordinates.x.map((id, x) => x -> coordinates.y(id) -> id)
    val grid_size = matrix.keys.max._1 + 1
    val header = "|" + " |"* grid_size + "\n|" + "-|"*grid_size + "\n"
    val body = Range(0, grid_size).map(x => Range(0, grid_size).map(y => matrix((x,y)).toString()).mkString("|", "|", "|")).mkString(
        "\n"
    )
    // Markdown table
    println(header + body)

    val layers = all_layers(connections)
    val layerWithAllThree = layers.filter(l => l.contains(1) && l.contains(2) && l.contains(3)).last
    println(layerWithAllThree)