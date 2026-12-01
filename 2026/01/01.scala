package aoc2026.day01;
object MyInt:
  def unapply(s: String): Option[Int] = s.toIntOption

def parse(str: String): Int = 
    str match 
        case s"${MyInt(id)}" => id

def collectMax(map: Map[Int, Int], c: Int) :Set[Int]=
    if c > 0 then
        val (key, _) = map.maxBy(_._2)
        Set[Int](key) ++ collectMax(map - key, c - 1)
    else
        Set()

def collectMin(map: Map[Int, Int], c: Int) :Set[Int]=
    collectMax(map.map((k,v) => k -> -v), c)

@main def AOC202601(args: String*): Unit =
    val lines = scala.io.Source.fromFile("2026/01/input").getLines().toList

    val ids = lines.map(parse)
    val r = ids.foldLeft(Map[Int, Int]().withDefaultValue(0)) {
        case (map, id) => map.updated(id, map(id) + 1)
    }
    val max = collectMax(r, 3)
    val min = collectMin(r, 3)
    //.product is short for max.foldLeft(1)(_ * _))
    println(s"Max ids $max with product ${max.product}")
    println(s"Min ids $min with product ${min.product}")
    
