package aoc2026.day05;
import scala.collection.mutable.{Set as MutableSet}

@main def AOC2026(args: String*): Unit =
    val buttons = scala.io.Source.fromFile("2026/05/input").mkString.split(' ').map(parseButton).toList
    // Part 1
    println(applyAll("0", buttons, 3))
    println(applyAll("0", buttons, 3).map(_.toInt).sum)

    // Part 2
    val all = applyUntilStable(MutableSet("0"), buttons)
    println(all.map(_.toInt).sum)

def applyUntilStable(curr: MutableSet[String], buttons: List[Button]): MutableSet[String] = 
    val prevSize = curr.size
    curr ++= curr.flatMap(str => buttons.map(applyButton(str)))
    if prevSize != curr.size then
        applyUntilStable(curr, buttons)
    else
        curr

def applyAll(curr: String, buttons: List[Button], depth: Int): Set[String] = 
    if depth == 0 then
        Set(curr)
    else
        applyAll(curr, buttons, depth - 1)
            .flatMap(str => buttons.map(applyButton(str)))

object MyInt:
    def unapply(str: String):Option[Int] = str.toIntOption

enum Button:
    case Digit(number: Int)
    case Mul(number: Int)
    case Div(number: Int)
    case Subst(a: Int, b: Int)
    case Oct()
    case Bksp()
def parseButton(str: String): Button = str match
    case s"[${MyInt(n)}]" => Button.Digit(n)
    case s"[*${MyInt(n)}]" => Button.Mul(n)
    case s"[/${MyInt(n)}]" => Button.Div(n)
    case s"[${MyInt(a)}->${MyInt(b)}]" => Button.Subst(a,b)
    case "[oct]" => Button.Oct()
    case "[bksp]" => Button.Bksp()

def applyButton(curr: String)(button: Button): String =
    val res = button match
        case Button.Digit(number) if "0".equals(curr) => number.toString()
        case Button.Digit(number) => curr + number.toString()
        case Button.Mul(number) => (curr.toInt * number).toString()
        case Button.Div(number) => (curr.toInt / number).toString()
        case Button.Subst(a, b) => curr.replaceAllLiterally(a.toString(), b.toString())
        case Button.Oct() => curr.toInt.toOctalString
        case Button.Bksp() if curr.length() > 1 => curr.substring(0, curr.length()-1)
        case Button.Bksp() => "0"
    if res.length() < 5 then
        res
    else
        curr