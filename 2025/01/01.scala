package aoc2025.day02;
type Instr = (dir: Int, count: Int)
object MyInt:
  def unapply(s: String): Option[Int] = s.toIntOption

def parse(str: String): Instr = 
    str match 
        case s"R${MyInt(count)}" => (1, count)
        case s"L${MyInt(count)}" => (-1, count)

def countFullRotations(n: Int) : Int = n / 100
def isZero(n: Int): Int = if n == 0 then 1 else 0
def isTrue(b: Boolean): Int = if b then 1 else 0
@main def AOC01(args: String*): Unit =
    val lines = scala.io.Source.fromFile("2025/01/input").getLines().toList

    val instrucs = lines.map(parse)
    val r = instrucs.foldLeft((50,0)) {
        case ((sum, count), instr) => 
            val next = Math.floorMod(sum + instr.count * instr.dir, 100)
            val passedZero = instr.dir match
                case 1 => next < sum
                case -1 => next > sum
            val nextC = count +  countFullRotations(instr.count) + isTrue(sum != 0 && passedZero || next == 0)
            println((next, nextC))
            (next, nextC)
    }
    println(r)
    // println("Hello World!")