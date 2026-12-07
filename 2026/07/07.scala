package aoc2026.day07;

import scala.collection.immutable.Nil
import java.nio.file.Path
import java.nio.file.Files
import java.nio.charset.Charset

def extract_vars(line: String): Set[String] = 
        line match
            case s"$a is at $_" => Set(a)
            case s"$a is between $b and $c" => Set(a,b,c)
            case s"$a is $_ from $b" => Set(a,b)

def parse(str: String): (String, String) = str match
    case s"$name is $inst" => (name, inst)

def resolve(instr: Map[String, String]): Map[String, Option[(Int, Int)]] = 
    def get(v: String, cache: Map[String, Option[(Int, Int)]]): (Option[(Int, Int)], Map[String, Option[(Int, Int)]]) = 
        if cache.contains(v) then
            (cache(v), cache)
        else if !instr.contains(v) then
            (None, cache)
        else
            val (value, newCache) = instr(v) match
                case s"at $x,$y" => (Some((x.toInt,y.toInt)), cache)
                case s"$x,$y from $other" => 
                    val (option, nCache) = get(other, cache)
                    (option.map((oX, oY) => (oX + x.toInt, oY + y.toInt)), nCache)
                case s"between $a and $b" => 
                    val (optionA, nCache) = get(a, cache)
                    val (optionB, nCache2) = get(b, nCache)
                    val coords = for
                        (aX, aY) <- optionA
                        (bX, bY) <- optionB
                    yield ((aX + bX)/2, (aY + bY)/2)
                    (coords, nCache2)
            (value, newCache + ((v, value)))
        
    instr.keys.foldLeft(Map())((m, k) => get(k, m)._2)

/*def count_neighboorhood(coords: Set[(Int, Int)])(coord: (Int, Int)) : Int = 
    val (centerX, centerY) = coord
    val range = 3
    val hits = for
        x <- centerX - range to centerX + range
        y <- centerY - range to centerY + range
        if coords.contains((x,y))
    yield 1
    hits.sum
*/
def resolve_next(known: Map[String, (Int, Int)], instructs: List[String]): Map[String, (Int, Int)] = 
    instructs.flatMap[(String, (Int, Int))](line =>
        val hasX = line.contains('X')
        line match
            case s"$a is at $x,$y" => List((a, (x.toInt,y.toInt)))
            case s"$a is $x,$y from $b" => 
                val aCoords = known.get(b).map((bX, bY) => (a, (bX + x.toInt, bY + y.toInt)))
                val bCoords = known.get(a).map((aX, aY) => (b, (aX - x.toInt, aY - y.toInt)))
                aCoords ++ bCoords
            case s"$a is between $b and $c" =>
                val aCoords = for 
                    (bX, bY) <- known.get(b)
                    (cX, cY) <- known.get(c)
                yield (a, ((bX + cX) / 2, (bY + cY) / 2))
                val bCoords = for 
                    (aX, aY) <- known.get(a)
                    (cX, cY) <- known.get(c)
                yield (b, (aX - cX + aX, aY - cY + aY))
                val cCoords = for 
                    (bX, bY) <- known.get(b)
                    (aX, aY) <- known.get(a)
                yield (c, (2*aX - bX, 2*aY - bY))
                aCoords ++ bCoords ++ cCoords
    ).toMap

def correlation(instructs: List[String]): List[(String, String)] = 
    instructs.flatMap[(String, String)](line =>
        line match
            case s"$a is at $x,$y" => List()
            case s"$a is $x,$y from $b" => List((a, b))
            case s"$a is between $b and $c" =>
                List((a,b), (b,c), (a,c))
    )

def resolve_until_stable(known: Map[String, (Int, Int)], instructs: List[String]): Map[String, (Int, Int)] = 
    val next = resolve_next(known, instructs)
    println(s"infered ${next.size - known.size}")
    if (next != known)
        resolve_until_stable(next, instructs)
    else
        next


def find_related(name: String, corr: List[(String, String)], maxDepth: Int): Set[String] =
    def resolve(curr: List[String], depth: Int): Set[String]=
        if depth <= 0 then
            Set(curr.mkString("<-"))
        else
            val nexts = for
                (a,b) <- corr
                hasA = curr.contains(a)
                hasB = curr.contains(b)
                if java.lang.Boolean.logicalXor(hasA, hasB)
            yield if hasA then b else a
            nexts.toSet.flatMap(next => resolve(curr ++ List(next), depth - 1))
    resolve(List(name), maxDepth)

def find_triple_relations(instr: List[String]): Set[(String, Set[String])] = 
    instr.flatMap(line => 
        line match
            case s"$a is between $b and $c" => Set((a,Set(b,c)))
            case _ => Set()
        )
    .toSet


def merge(a: String, b: String, instr: List[String], toMerge: Set[(String, String)]): (List[String], Set[(String, String)]) = 
    val l = instr.map(line => 
        val newLine = line match
            case s"$c is $x,$y from $d" if c == b => s"$a is $x,$y from $d"
            case s"$c is $x,$y from $d" if d == b => s"$c is $x,$y from $a"
            case orig @ s"$c is $x,$y from $d" => orig
            case s"$c is at $x,$y" if c == b => s"$a is at $x,$y"
            case orig@ s"$c is at $x,$y" => orig
            case s"$c is between $d and $e" if b == c => s"$a is between $d and $e"
            case s"$c is between $d and $e" if b == d => s"$c is between $a and $e"
            case s"$c is between $d and $e" if b == e => s"$c is between $d and $a"
            case orig @ s"$c is between $d and $e" => orig
        //if newLine != line then println(s"To merge $b -> $a rewrote \"$line\" as \"$newLine\"")
        newLine
    ).filter(
        _ match
            case s"$a is between $b and $c" if a == b && b == c => false
            case _ => true
    )
    
    val s = toMerge.filter(_ != (a,b)).map((c,d) => 
        if c == b then
            (a,d)
        else if d == b then
            (c, a)
        else
            (c,d)
        ).filter((a,b) => a != b)
    (l,s)
def set_to_tuple(set: Set[String]): (String, String) = 
    if set.size == 2 then
        (set.head, set.tail.head)
    else
        throw IllegalArgumentException(s"set not size 2, given ${set}")

def unique_count(tup : (String, String, String)): Int = 
    val (a,b,c) = tup
    Set(a,b,c).size

def find_merges(instr: List[String], preserve: String = "X"): Set[(String, String)] = 
    val triple_rel = find_triple_relations(instr)
    def is_circle(size: Int, lines: Set[(String, Set[String])]): Boolean = 
        val frontVars = lines.map(_._1)
        if frontVars.size == size then
            val backVars = lines.flatMap(_._2)
            if backVars.size == size + 1 && (frontVars ++ backVars).size == size + 1 then
                println(s"Found $size circle")
                true
            else
                false
        else
            false
    def find_circle(size: Int): Unit = 
        triple_rel.subsets(size).filter(set => is_circle(size, set)).foreach(_ => ())
    val twos = triple_rel.subsets(2).flatMap(pair => 
        val (a, back) = pair.head
        val (b, oBack) = pair.tail.head
        if a != b then
            if back == oBack then
                Some((a,b))
            else
                None
        else 
            val intersec = back.intersect(oBack)
            if intersec.size == 1 then
                Some(set_to_tuple((oBack ++ back) -- intersec))
            else
                None
        )
    val triples = triple_rel.subsets(2).flatMap(pair => 
        val (a, back) = pair.head
        val (b, oBack) = pair.tail.head
        if a != b then
            val allVars = (Set(a,b) ++ back ++ oBack)
            if allVars.size == 3 then
                println("Found triple")
                allVars.subsets(2).map(set_to_tuple)
            else
                None
        else 
            None
        )
    Range(2, 5).map(find_circle).foreach(_ => ())
    (twos ++ triples).map((a,b) => if b == preserve then (b,a) else (a,b)).toSet
def merge_until_done(instr: List[String], repeat: Int = 5): List[String] = 
    def merge_until(instr: List[String], toMerge: Set[(String, String)]): (List[String], Set[(String, String)]) = 
        if toMerge.nonEmpty then
            val (a,b) = toMerge.head
            val res = merge(a,b, instr, toMerge.tail)
            merge_until(res._1, res._2)
        else
            (instr, toMerge)
    val instr2 = filter_leaves(instr)
    val toMerge = find_merges(instr2)
    println(s"Found ${toMerge.size} merges")
    if repeat > 0 then
        merge_until_done(merge_until(instr2, toMerge)._1, repeat - 1)
    else
        instr2

def infer_zeros(instr: List[String]): List[String] =
    instr ++ find_triple_relations(instr).flatMap(rel => 
        val (a,back) = rel
        val b = back.head
        val c = back.tail.head
        if a == b || a == c then
            Some(s"$a is at 0,0")
        else
            None
    ).toList

def filter_leaves(instr: List[String]): List[String] = 
    def used_elsewhere(l: String, v: String): Boolean =
        instr.exists(l2 => 
                    if l2 != l then
                        extract_vars(l2).contains(v)
                    else
                        false
                    )
    instr.filter(line => 
        val names = extract_vars(line).toList
        val needs = names.map(n => used_elsewhere(line, n))
        val uneeded = needs.exists(!_)
        //if uneeded then println(s"Unneeded = $uneeded of leaf \"$line\" because $names $needs")
        !uneeded || line.contains('X')
        )

@main def AOC2026(args: String*): Unit =
    val instructions = scala.io.Source.fromFile("2026/07/input").getLines().map(parse).toMap
    val coordinates = resolve(instructions)
    println(coordinates("SHOVEL"))

    val instructs = scala.io.Source.fromFile("2026/07/input").getLines().toList
    val mergedInstrcuts = infer_zeros(merge_until_done(instructs)).toSet.toList
    Files.writeString(Path.of("2026/07/merged_input"), mergedInstrcuts.mkString("\n"))
    val all = resolve_until_stable(Map(), mergedInstrcuts)
    println(s"X = ${all.get("X")}")
    val coors = correlation(mergedInstrcuts)
    //println(find_related("X", coors, 8).map(n => (n, all.get(n))))
    /*println(find_related("X", coors, 8).map(chain => 
        chain.split("<-").map(name => all.get(name).map(n => "*" + name + "************").getOrElse(name)).mkString("<-")
        ).mkString("\n"))
*/
    val csv = "x,y,name\n" + all.map((k,v) => v._1 + "," + v._2 + "," + k).mkString("\n")
    java.nio.file.Files.writeString(Path.of("2026/07/coords.csv"), csv)

    /*
    //println(coordinates.keys)

    /*val maxCount = coordinates.filter((k,v) => v.isDefined).map(_._2).foldLeft(Map[(Int, Int), Int]())((map, coord) => map + ((coord.get, map.getOrElse(coord.get, 0) + 1)))
    println(maxCount.filter((k, v) => v > 1))*/
    //println(coordinates.filter((k,v) => v.isEmpty).map((k, v) => k))
    //println(coordinates.filter((k,v) => v.isDefined).map((k, v) => k))
    println(coordinates.filter((k,v) => v.isDefined).map((k, v) => k).filter(name => name.contains('Q')))
    val matrix: Map[(Int, Int), String] = coordinates.filter((k,v) => v.isDefined).map((id, xy) => xy.get -> id)
    println(matrix((15512,14274)))
    val xRange = (matrix.keys.map(_._1).min, matrix.keys.map(_._1).max)
    val yRange = (matrix.keys.map(_._2).min, matrix.keys.map(_._2).max)
    println(s"$xRange, $yRange")

    val coords = matrix.keySet
    val xs = for 
        (aX, aY) <- coords
        (bX, bY) <- coords
        if (aX + bX) % 2 == 0 && (aY + bY) % 2 == 0 
        (cX, cY) <- coords
        (dX, dY) <- coords
        if (aX + bX) == (cX + dX) && (aY + bY) == (cY + dY)
        if Set(aX, bX, cX, dX).size == 4 && Set(aY, bY, cY, dY).size == 4
        center = ((aX + bX) / 2, (aY + bY) / 2)
        size = Math.abs(aX - center._1) + Math.abs(aY - center._2)
    yield (size, center)
    println("Cross")
    println(xs.toList.sortBy(_._1).reverse)
    val maxHits = coords.map(c => c -> count_neighboorhood(coords)(c)).toList.sortBy((k, v) => v).reverse
    println(maxHits.slice(0, 10))
    
    val csv = "x,y,name\n" + coordinates.filter((k,v) => v.isDefined).map((k,v) => v.get._1 + "," + v.get._2 + "," + k).mkString("\n")
    java.nio.file.Files.writeString(Path.of("2026/07/coords.csv"), csv)
    /*
    val width = grid_size._1 + 1 - min._1
    //val height = grid_size._1 + 1 - min._1
    val header = "|" + " |"* width + "\n|" + "-|"*width + "\n"
    val body = Range(min._1, grid_size._1 + 1).map(x => Range(min._2, grid_size._2 + 1).map(y => matrix.getOrElse((x,y), "").toString()).mkString("|", "|", "|")).mkString(
        "\n"
    )
    val table = header + body
    // Markdown table
    println(table)
    java.nio.file.Files.writeString(Path.of("2026/07/table"), table)*/*/