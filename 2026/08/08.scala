package aoc2026.day08;

import scala.collection.immutable.Nil
import aoc2026.{day08 => sum}

val log: Boolean = false

def parse(str: String): (String,String) = str match
    case s"$key: $value" => (key,value)

def extend_until(pw: String, wanted_length: Int, step: Int = 1): String = 
    if pw.length() >= wanted_length then
        pw
    else
        val extension = pw.substring(step -1, step -1 + step).reverse
        if log then println(s"\"$pw\" + \"$extension\"")
        extend_until(pw + extension, wanted_length, step + 1)

def steps_for_pos(seed: String, pos: Long): (Long, Int) = 
    def increase(curr: (Long, Int)): (Long, Int) = 
        val (n,k) = curr
        if log then println(s"length n = $n after step k=$k")
        if n <= pos then
            increase((n + k + 1, k + 1))
        else
            curr
    increase((seed.length(), 0))

def find_lowest_step_for_pos(a: Long, k: Int, n: Long): (Int, Long) = 
    if n - k < a then
        (k, n)
    else
        find_lowest_step_for_pos(a, k - 1, n - k)

def poke_at_pos(seed: String, a: Long, k: Int, n: Long) : Char =
    if log then println(s"a = $a, k = $k")
    if a <= seed.length() then
        seed.charAt(a.toInt - 1)
    else
        val (newK, newN) = find_lowest_step_for_pos(a, k, n)
        val nMinusK = newN - newK
        val distOfA = a - nMinusK
        val sourceOfA = 2*newK - distOfA
        poke_at_pos(seed, sourceOfA, newK, newN)

@main def AOC2026(args: String*): Unit =
    val parameters = scala.io.Source.fromFile("2026/08/input").getLines().map(parse(_)).toMap
    val seed = parameters("Seed")
    val pwStart = parameters("Password start").toInt
    val len = parameters("Password length").toInt
    val pw = extend_until(seed, len + pwStart)
    println(pw.zipWithIndex.map((c,i) => (c, i+1)))
    println(pw.substring(pwStart - 1, pwStart - 1 + len))

    val start = 100000000000000L + pwStart
    val chars = Range(0, len).map(index => start + index)
        .map(pos => 
            println(s"Determining $pos ... ")
            val steps = steps_for_pos(seed, pos)
            println(s"Found step, looking up char...")
            val char = poke_at_pos(seed, pos, steps._2, steps._1)
            println(s"Got char $char")
            char
            )
    println(chars.mkString)