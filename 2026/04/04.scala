package aoc2026.day04;

def adjustInstrOrFail(instr: String, barcodePart: String): Option[String] = 
    instr.zip(barcodePart).foldLeft(Option("")) { (acc, pair) =>
        val (instr, barCode) = pair
        acc match
            case Some(newInstr) => 
                if barCode == '?' then
                    Some(newInstr + instr)
                else if instr == '?' || instr == barCode then
                    Some(newInstr + barCode)
                else
                    None
            case None => None
    }.map(prefix => prefix + instr.substring(prefix.length()))

def works(barcode: String, length: Int, initialInstr: Option[String] = None): Option[String] = 
    //println(s"barcode = $barcode, length = $length, initialInstr = $initialInstr")
    //Thread.sleep(100)
    val instructions: String = initialInstr.filter(_.nonEmpty).getOrElse("?"*length)
    val splitAt = if length > 1 then
        ((barcode.length() -1) / length ) * length
    else 
        barcode.length()-1
    val (prefix, suffix) = barcode.splitAt(splitAt)
    //println(s"Split $barcode into parts $prefix and $suffix for length = $length")
    adjustInstrOrFail(instructions, suffix) match
        case Some(newInstr) =>
            if prefix.isEmpty then
                Some(newInstr)
            else
                works(prefix, length, Some(newInstr))
        case None => None

def findLowest(barcode: String, currentLength: Int = 1): Int = 
    val attempt = works(barcode, currentLength)
    attempt match
        case Some(instr) => {
            //println(s"barcode = $barcode reproducible with ${instr}")
            currentLength
        }
        case None => findLowest(barcode, currentLength + 1)

@main def AOC2026(args: String*): Unit =
    val lines = scala.io.Source.fromFile("2026/04/input").getLines().toList
    // part one
    println(lines.map(findLowest(_)).sum)
    // part two
    println(findLowest(lines.fold("")(_ + _)))