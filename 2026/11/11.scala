package aoc2026.day11;

import scala.compiletime.ops.int
import aoc2026.{day11 => _1}
import aoc2026.{day11 => _2}
import aoc2026.{day11 => _1}
import aoc2026.{day11 => _2}

def applyInstr(acc: Long, instr: String): Long =
    instr match
        case s"acc = acc + $num if acc > $bound" => if acc > bound.toLong then acc + num.toLong else acc
        case s"acc = acc + $num if acc < $bound" => if acc < bound.toLong then acc + num.toLong else acc
        case s"acc = acc + $num" => acc + num.toLong
        case s"acc = $num - acc if acc > $bound" => if acc > bound.toLong then num.toLong - acc else acc
        case s"acc = $num - acc if acc < $bound" => if acc < bound.toLong then num.toLong - acc else acc
        case s"acc = $num - acc" => num.toLong - acc

def reverseInstr(acc: Long, instr: String): Set[Long] =
    instr match
        case s"acc = acc + $num if acc > $bound" => (if acc - num.toLong > bound.toLong then Set(acc - num.toLong) else Set()) ++ Set(acc)
        case s"acc = acc + $num if acc < $bound" => (if acc - num.toLong < bound.toLong then Set(acc - num.toLong) else Set()) ++ Set(acc)
        case s"acc = acc + $num" => Set(acc - num.toLong)
        case s"acc = $num - acc if acc > $bound" => (if num.toLong - acc > bound.toLong then Set(num.toLong - acc) else Set()) ++ Set(acc)
        case s"acc = $num - acc if acc < $bound" => (if num.toLong - acc < bound.toLong then Set(num.toLong - acc) else Set()) ++ Set(acc)
        case s"acc = $num - acc" => Set(num.toLong - acc)


type Interval = (Double, Double)

enum IntervalBound extends Ordered[IntervalBound]:
    case Number(num: Long)
    case PlusInfty
    case NegInfity

    def compare(that: IntervalBound): Int = (this, that) match
        case (NegInfity, NegInfity) | (PlusInfty, PlusInfty) => 0
        case (NegInfity, _) | (_, PlusInfty) => -1
        case (_, NegInfity) | (PlusInfty, _) => 1
        case (Number(a), Number(b)) => if a < b then -1 else if a > b then 1 else 0

    
    def offset(o: Long) = this match
        case Number(num) => Number(o + num)
        case PlusInfty => PlusInfty
        case NegInfity => NegInfity
    def mirror(o: Long) = this match
        case Number(num) => Number(o - num)
        case PlusInfty => NegInfity
        case NegInfity => PlusInfty
    

case class MyInterval(l: IntervalBound, h: IntervalBound, lOpen: Boolean, hOpen: Boolean):
    def isEmpty: Boolean = l > h || (l == h && (lOpen || hOpen))

    def contains(xNum: Long): Boolean =
        val x = MyInterval(IntervalBound.Number(xNum), IntervalBound.Number(xNum), false, false)
        intersect(x).filter(_ == x).isDefined
        //a == x
        //(if lOpen then x > l else x >= l) && (if hOpen then x < h else x <= h)
    def intersect(o: MyInterval) = 
        val (newL, newLOpen) =
            if o.l > l then
                (o.l, o.lOpen)
            else if l == o.l then
                (l, o.lOpen || lOpen)
            else
                (l, lOpen)
        val (newH, newHOpen) =
            if o.h < h then
                (o.h, o.hOpen)
            else if h == o.h then
                (h, o.hOpen || hOpen)
            else
                (h, hOpen)
        val next = MyInterval(newL, newH, newLOpen, newHOpen)
        if next.isEmpty then
            None
        else
            Some(next)
object MyInterval:
    def R() = MyInterval(IntervalBound.NegInfity, IntervalBound.PlusInfty, true, true)

def constrainLt(interval: Interval, bound: Long) = 
    val inside =  if interval._1 < bound then 
        Some((interval._1, interval._2.min(bound)))
    else 
        None
    val outside = if interval._2 >= bound then 
        Some((interval._1.max(bound), interval._2))
    else 
        None
    (inside, outside)
def constrainGt(interval: Interval, bound: Long) = 
    val inside =  if interval._2 > bound then 
        Some((interval._1.max(bound), interval._2))
    else 
        None
    val outside = if interval._1 <= bound then 
        Some((interval._1, interval._2.min(bound)))
    else 
        None
    (inside, outside)

enum Operation:
    case Mirror(num: Long)
    case Offset(num: Long)
    def unApplyAt(interval: Interval) =
        this match
            case Mirror(num) => (num - interval._2, num - interval._1)
            case Offset(num) => (interval._1 - num, interval._2 - num)

    def applyAt(interval: Interval) =
        this match
            case Mirror(num) => (num - interval._2, num - interval._1)
            case Offset(num) => (interval._1 + num, interval._2 + num)
    
    def applyAt(interval: MyInterval) =
        this match
            case Mirror(num) => MyInterval(interval.h.mirror(num.toLong), interval.l.mirror(num.toLong), interval.hOpen, interval.lOpen) 
            case Offset(num) => MyInterval(interval.l.offset(num.toLong), interval.h.offset(num.toLong), interval.lOpen, interval.hOpen)

case class Trace(source: Interval, ops: List[Operation], cur_range: Interval):
    def project_onto_source(constrain: Interval): Option[Interval] = 
        val base = ops.foldRight(constrain)((op, interval) => op.unApplyAt(interval))
        val newInt = intervalIntersect(source, base)
        //println(s"$base intersect $source = $newInt ")
        if newInt._1 <= newInt._2 then 
            Some(newInt)
        else 
            None 
    
    def as_with_constrain(constrain: Interval) = 
        val newCurRange = intervalIntersect(cur_range, constrain)
        if nonEmpty(newCurRange) then
            project_onto_source(constrain).map(newSource => Trace(newSource, ops, newCurRange))
        else
            None
            

    def as_after_op(op: Operation) = Some(Trace(source, ops ++ List(op), op.applyAt(cur_range))).filter(trace => nonEmpty(trace.cur_range))

object Trace:
    def initial(): Trace =
        val all = (Double.NegativeInfinity, Double.PositiveInfinity)
        Trace(all, List.empty, all)
    

def nonEmpty(interval: Interval) = interval._1 <= interval._2
def intervalIntersect(a: Interval, b: Interval) = (Math.max(a._1, b._1), Math.min(a._2, b._2))

def trace_instruction(trace: Trace, instr: String): Set[Trace] =
    def gt(bound: String) = (bound.toDouble, Double.PositiveInfinity)
    def lt(bound: String) = (Double.NegativeInfinity, bound.toDouble)
    instr match
        case s"acc = acc + $num if acc > $bound" => 
            trace.as_with_constrain(gt(bound))
                .flatMap(_.as_after_op(Operation.Offset(num.toLong)))
                .toSet ++ 
            trace.as_with_constrain(lt(bound))
                .toSet
        case s"acc = acc + $num if acc < $bound" =>
            trace.as_with_constrain(lt(bound))
                .flatMap(_.as_after_op(Operation.Offset(num.toLong)))
                .toSet ++ 
            trace.as_with_constrain(gt(bound))
                .toSet
        case s"acc = acc + $num" => trace.as_after_op(Operation.Offset(num.toLong)).toSet
        case s"acc = $num - acc if acc > $bound" => 
            trace.as_with_constrain(gt(bound))
                .flatMap(_.as_after_op(Operation.Mirror(num.toLong)))
                .toSet ++ 
            trace.as_with_constrain(lt(bound))
                .toSet
        case s"acc = $num - acc if acc < $bound" =>
            trace.as_with_constrain(lt(bound))
                .flatMap(_.as_after_op(Operation.Mirror(num.toLong)))
                .toSet ++ 
            trace.as_with_constrain(gt(bound))
                .toSet
        case s"acc = $num - acc" => trace.as_after_op(Operation.Mirror(num.toLong)).toSet

def instrInterval(interval: Interval, instr: String): Set[Interval] =
    def opFirst(intervals: (Option[Interval], Option[Interval]))(fun: Function[Double, Double]) = 
        val (a,b) = intervals
        val newA = a.map((l,h) => (fun(l), fun(h))).map(correct)
        newA.toSet ++ b.toSet

    def correct(interval: Interval) = if interval._1 > interval._2 then (interval._2, interval._1) else interval

    instr match
        case s"acc = acc + $num if acc > $bound" => opFirst(constrainGt(interval, bound.toLong))(_ + num.toLong)
        case s"acc = acc + $num if acc < $bound" => opFirst(constrainLt(interval, bound.toLong))(_ + num.toLong)
        case s"acc = acc + $num" => Set((interval._1 + num.toLong, interval._2 + num.toLong))
        case s"acc = $num - acc if acc > $bound" => opFirst(constrainGt(interval, bound.toLong))(num.toLong - _)
        case s"acc = $num - acc if acc < $bound" => opFirst(constrainLt(interval, bound.toLong))(num.toLong - _)
        case s"acc = $num - acc" => Set(correct((num.toLong - interval._1, num.toLong - interval._2)))

def instrMyInterval(interval: MyInterval, instr: String): List[MyInterval] =
    def constrainslt(num: String) = (MyInterval(IntervalBound.NegInfity, IntervalBound.Number(num.toLong), true, true), MyInterval(IntervalBound.Number(num.toLong), IntervalBound.PlusInfty, false, true))
    def constrainsgt(num: String) = (MyInterval(IntervalBound.Number(num.toLong), IntervalBound.PlusInfty, true, true),MyInterval(IntervalBound.NegInfity, IntervalBound.Number(num.toLong), true, false))
    def opFirst(constrains: (MyInterval, MyInterval))(op: Operation) = 
        interval.intersect(constrains._1).map(op.applyAt).toList ++ interval.intersect(constrains._2).toList
        

    //def correct(interval: MyInterval) = if interval._1 > interval._2 then (interval._2, interval._1) else interval

    instr match
        case s"acc = acc + $num if acc > $bound" => opFirst(constrainsgt(bound))(Operation.Offset(num.toLong))
        case s"acc = acc + $num if acc < $bound" => opFirst(constrainslt(bound))(Operation.Offset(num.toLong))
        case s"acc = acc + $num" => List(Operation.Offset(num.toLong).applyAt(interval))
        case s"acc = $num - acc if acc > $bound" => opFirst(constrainsgt(bound))(Operation.Mirror(num.toLong))
        case s"acc = $num - acc if acc < $bound" => opFirst(constrainslt(bound))(Operation.Mirror(num.toLong))
        case s"acc = $num - acc" => List(Operation.Mirror(num.toLong).applyAt(interval))

def exec(instructs: List[String])(input: Long): Long = instructs.foldLeft(input)(applyInstr)

def unexec(instructs: List[String])(input: Long): Set[Long] = 
     Range(instructs.length - 1, -1, -1).foldLeft(Set(2026L))((options, instrucNum) =>
        val followingInstructs = instructs.slice(instrucNum, instructs.length)
        val reachableBy = options.flatMap(acc => reverseInstr(acc, instructs(instrucNum)))
        println(reachableBy.size)
        //val afterFiltering = reachableBy.filter(num => exec(followingInstructs)(num) == input)
        reachableBy
        )


//def merge_intervals()


def execInterval(instructs: List[String]): Map[Interval, Long] = 
    val initial = Map[Interval, Long]((Double.NegativeInfinity, Double.PositiveInfinity) -> 1L)
    instructs.foldLeft(initial)((invervalMapWithCount, inst) => 
        println(invervalMapWithCount.size)
        val newIntsWithCounts = invervalMapWithCount.keys.toList.flatMap(interval => instrInterval(interval, inst).map(newInt => newInt -> invervalMapWithCount(interval)))
        val res = newIntsWithCounts.foldLeft(Map[Interval, Long]())((map, intWithCount) => 
            val x = (intWithCount._1, (Math.addExact(map.getOrElse(intWithCount._1, 0L), intWithCount._2)))
            map + x
            )
        
        res
    )
        
def execMyInterval(instructs: List[String]): Map[MyInterval, Long] = 
    val initial = Map[MyInterval, Long](MyInterval.R() -> 1L)
    instructs.foldLeft(initial)((invervalMapWithCount, inst) => 
        println(invervalMapWithCount.size)
        val newIntsWithCounts = invervalMapWithCount.keys.toList.flatMap(interval => instrMyInterval(interval, inst).map(newInt => newInt -> invervalMapWithCount(interval)))
        val res = newIntsWithCounts.foldLeft(Map[MyInterval, Long]())((map, intWithCount) => 
            val x = (intWithCount._1, (Math.addExact(map.getOrElse(intWithCount._1, 0L), intWithCount._2)))
            map + x
            )
        
        res
    )

def trace(instructs: List[String]): Set[Trace] = instructs.foldLeft(Set(Trace.initial()))((traces, inst) => 
    println(s"${traces.size} with ${traces.map(_.cur_range).size} unique intervals")
    val newTraces = traces.flatMap(trace => 
        val n = trace_instruction(trace, inst)
        if inst == instructs(4) then
            println(s"1 became ${n.size} with instruct $inst")
        n)
    newTraces.map(t => (t.source, t.cur_range) -> t).toMap.values.toSet
)
def contains2026(int: Interval): Boolean =
    int._1 <= 2026 && int._2 >= 2026

@main def AOC2026(args: String*): Unit =
    val instructs = scala.io.Source.fromFile("2026/11/input").getLines().toList
    println(exec(instructs)(2026))

    val intervals = execInterval(instructs)
    println(intervals)

    println(intervals.filter(int => contains2026(int._1)).size)
    println(intervals.filter(int => contains2026(int._1)).map(_._2).sum)

    //println(execMyInterval(instructs))
    println(execMyInterval(instructs).filter((myInt, k) => myInt.contains(2026)).map(_._2).sum)

    //println(instructs.foldRight(Set(2026L))((instr, set) => set.flatMap(acc => reverseInstr(acc, instr))).map(exec(instructs)).filter(_ == 2026))
    //println(unexec(instructs)(2026))
    /*val traces = trace(instructs)
    println(traces.filter(trace => contains2026(trace.cur_range)).size)
    println(traces.filter(trace => contains2026(trace.cur_range)).map(_.source))*/