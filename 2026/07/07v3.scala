package aoc2026.day07v3;

import scala.collection.immutable.Nil


type Equation = Map[String, Double]

def parse(str: String, wantsx : Boolean): Equation = str match
    case s"$a is at $x,$y" => Map(a -> 1, "constant" -> (if wantsx then x.toInt else y.toInt))
    case s"$a is $x,$y from $b" => Map(a -> 1, b -> -1, "constant" -> (if wantsx then x.toInt else y.toInt))
    case s"$a is between $b and $c" => Map(a -> -2, b-> 1, c -> 1)

def substitute(equations: List[Equation], equation: Equation, variable: String): List[Equation] =
   // println(s"substituting $variable with $equation")
    equations.map(equ => 
        if equ.getOrElse(variable, 0) != 0 then
            val factor = -(equ(variable) / equation(variable))
            if factor.doubleValue != -(equ(variable).doubleValue / equation(variable).doubleValue()) then throw RuntimeException("Lossy division")
            (equ.keySet ++ equation.keySet).map(v => v -> (equ.getOrElse(v, 0.0) + factor * equation.getOrElse(v, 0.0))).filter((k,v) => v != 0).toMap
        else
            equ
        ).filter(m => m.nonEmpty)

// Asume x is rewriten to be on the left side
/*def parsenaive(str: String, wantsx : Boolean): (String, String) = str match
    case s"$a is at $x,$y" => (a, (if wantsx then x else y))
    case s"$a is $x,$y from $b" => (a, s"{if wantsx then x else y} * $b")
    case s"$a is between $b and $c" => (a, s"$b * 0.5 + c * 0.5")

def replace(equations: List[(String, String)], substitute: (String, String)): List[(String, String)] = 
    equations.map(equ =>)*/

/*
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
*/

def substitute_all(equations: List[Equation], preserve: Set[String] = Set("X", "constant")): Equation = 
    /*val subst_candidate = equations.filter(equ => equ.keys.find(!preserve.contains(_)).isDefined).headOption
    subst_candidate match
        case Some(equation) => substitute_all(substitute(tail, equation, equation.keys.filterNot(preserve.contains).head), preserve)*/
    val l = if equations.head.keys.find(!preserve.contains(_)).isEmpty then
        equations.tail ++ List(equations.head)
    else
        equations
    l match
        case head :: Nil => head
        case equation :: tail => substitute_all(substitute(tail, equation, equation.keys.filterNot(preserve.contains).head), preserve)
        case Nil => throw IllegalArgumentException("Empty list given")

@main def AOC2026(args: String*): Unit =
    val equations = scala.io.Source.fromFile("2026/07/input").getLines().map(parse(_, true)).toList
    val equation = substitute_all(equations)
    println(equation)
    val equationsY = scala.io.Source.fromFile("2026/07/input").getLines().map(parse(_, false)).toList
    val equationY = substitute_all(equationsY)
    println(equationY)