package aoc2026.day07v3;

import scala.collection.immutable.Nil


type Equation = Map[String, Double]

def parse(str: String, wantsx : Boolean): Equation = str match
    case s"$a is at $x,$y" => Map(a -> 1, "constant" -> (if wantsx then x.toInt else y.toInt))
    case s"$a is $x,$y from $b" => Map(a -> 1, b -> -1, "constant" -> (if wantsx then x.toInt else y.toInt))
    case s"$a is between $b and $c" => Map(a -> -2, b-> 1, c -> 1)

def substitute(equations: List[Equation], equation: Equation, variable: String): List[Equation] =
    equations.map(equ => 
        if equ.getOrElse(variable, 0) != 0 then
            val factor = -(equ(variable) / equation(variable))
            if factor.doubleValue != -(equ(variable).doubleValue / equation(variable).doubleValue()) then throw RuntimeException("Lossy division")
            (equ.keySet ++ equation.keySet).map(v => v -> (equ.getOrElse(v, 0.0) + factor * equation.getOrElse(v, 0.0))).filter((k,v) => v != 0).toMap
        else
            equ
        ).filter(m => m.nonEmpty)


def substitute_all(equations: List[Equation], preserve: Set[String] = Set("X", "constant")): Equation = 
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