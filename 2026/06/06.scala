package aoc2026.day06;

type Coords = (Int, Int)
type Connections = (Set[Coords], Map[Int, Set[Int]])
def smallerFirst(a: Int, b: Int): Coords = if a <= b then (a,b) else (b,a)
def connect(connections: Connections, a: Int, b: Int): Connections = 
    val (set, map) = connections
    val newMap = map + ((a, map.lift(a).getOrElse(Set[Int]()) + b),(b, map.lift(b).getOrElse(Set[Int]()) + a))
    (set + smallerFirst(a,b), newMap)
def isConnected(connections: Connections, a: Int, b: Int): Boolean = connections._1.contains(smallerFirst(a,b))

def parse(connections: Connections, line: String) : Connections =
    line match
        case s"$a-$bs" => bs.split(',').foldLeft(connections)((cons, b) => connect(cons, a.toInt, b.toInt))


def bfs(connections: Connections)(start: Int) : Map[Int, Int] = 
    def not_visited(levels: Map[Int, Int])(lamp: Int): Boolean =
        !levels.contains(lamp)

    def visit(stack: List[Int], levels: Map[Int, Int]): Map[Int, Int] =
        stack match
            case top :: restOfStack => 
                val level = levels(top)
                val next = connections._2(top).filter(not_visited(levels))
                val nextStack = restOfStack ++ next
                val nextLevels = levels ++ next.map(c => (c, level + 1))
                visit(nextStack, nextLevels)
            case scala.collection.immutable.Nil => levels
    visit(List(start), Map((start, 0)))

def manhattan_dist(a: (Int, Int), b: (Int, Int)): Int = 
    Math.abs(a._1 - b._1) + Math.abs(a._2 - b._2)

def diff(a: (Int, Int), b: (Int, Int)): (Int, Int) = (a._1 - b._1, a._2 - b._2)

// Brute force coordinates around point with manhattan distance. 
// Actually we could be smarter, for a given first coord there are only two second coordinates 
// on the circle around point
def coords_around(point: (Int, Int), dist: Int): Set[(Int, Int)] = 
    Range(0, dist * 2).map(_ - dist).flatMap(a => Range(0, dist * 2).map(_ - dist).map(b => diff(point, (a,b))).filter(tup => manhattan_dist(point, tup) == dist)).toSet

@main def AOC2026(args: String*): Unit =
    val init: Connections = (Set[Coords](), Map[Int, Set[Int]]().withDefaultValue(Set[Int]()))
    val connections = scala.io.Source.fromFile("2026/06/input").getLines().foldLeft(init)(parse)

    // Part 1 - Idea: Use BFS to find a point that has equal distance to all corners
    val corners = connections._2.filter((k, v) => v.size == 2).keys
    println(corners)
    val depths = corners.map(bfs(connections))
    val center = connections._2.keys.filter(a => depths.map(m => m(a)).toSet.size == 1)
    println(center)

    // Part 2 - Idea: BFS gives the manhattan distance. Determine manhattan distance to the three coords we now. 
    // In my input there was one with small distance to Id 2. We enumerate all coords around ID 2 and test if any of them have the right distance to the other coords.
    val distances = bfs(connections)(2026)
    val distTo1 = distances(1)
    val distTo2 = distances(2)
    val distTo3 = distances(3)
    println(s"1 = $distTo1,   2 = $distTo2,  3 = $distTo3")
    //println(coords_around((29, 59), distTo2))
    println(coords_around((29, 59), distTo2)
                .filter(coords => manhattan_dist(coords, (47, 30)) == distTo1)
                .filter(coords => manhattan_dist(coords, (56, 35)) == distTo3))