package aoc2026.day02;
// object MyInt:
//   def unapply(s: String): Option[Int] = s.toIntOption

// def parse(str: String): Int = 
//     str match 
//         case s"${MyInt(id)}" => id

// def collectMax(map: Map[Int, Int], c: Int) :Set[Int]=
//     if c > 0 then
//         val (key, _) = map.maxBy(_._2)
//         Set[Int](key) ++ collectMax(map - key, c - 1)
//     else
//         Set()

// def collectMin(map: Map[Int, Int], c: Int) :Set[Int]=
//     collectMax(map.map((k,v) => k -> -v), c)


import aoc2026.{day02 => _1}
import aoc2026.{day02 => _2}
def colour_dist(colours: Map[Char, Int])(a: Char, b: Char): Int =
    val posa = colours(a)
    val posb = colours(b)
    if posa == posb then
        colours.size
    else
        (posb-posa + colours.size) % colours.size

def compute_length(colours: Map[Char, Int])(start: Char, program: String) : Int =
    // First option
    //val X = "r" + program
    //X.zip(program).foldLeft(0)((sum, chars) => sum + colour_dist(colours)(chars._1, chars._2))
    // Second option
    //("r" + program).sliding(2).foldLeft(0)((sum, chars) => sum + colour_dist(colours)(chars(0), chars(1)))
    // Third
    ("r" + program).sliding(2).map(chars => colour_dist(colours)(chars(0), chars(1))).sum
@main def AOC(args: String*): Unit =
    val program = "yrrvoovroovyyvvrgvryrrygrryorrvrrovryroyyvoyrorgggoygrrrryyvrrryryogrovvgogvvvyvroroyrooygyyvyygyogyrvyyryyyogvrrygygyroygygrgyorgooyovgvvyrgyrygvgyogrvgrrvyrrgvovvvyyggorvvrryrygyrryyyyggoyyrgyyorvyororovygrrgvogyroogyrvrrrygyvryvryrvgrvggrrrrrrroryrvygrrvgryrvyygovgyyoyrrrvvrrrrvgryrrgyoorgrroyvvvgryyrryyyryyovvvoryvovoyrgryvvgrrggyrvryyvygvyrrrygyyoryrvrrrorryyryvvrggyygyoyvvgvgvvvovrvryvrrrrryvrrgryyvyvyryvovvoryvvgryvrorrrryrrvvyvororggrrvvrvggyvrvyrrvrroyyygryrgyvrroygoyygvvyvyvgrvgrvyovyrrryyoryvrrgoyoyyrrovryovryyoryyroggrrororyrrggovvyovyorrvrryyyorygyyrvrgroovyoyryvrgyorvvgvyryvvgrygyvyyrvovooyvyrvyyrryvvvyrvvyyyoyvvggygyvvrrrrorgyyvgroryvyyovroyrrvgvvvvvoorrvyvygvvyrrooryvvgyvyrrororvrgrogogyrrgvygorrggvyyyoyrrrrrrvyyvggvyyovrrvygyoggyyyoyyvgrvgroyvyvoovvryyyyyogvryvyvrvvvygorvrgvrovryroyoyyvvoyyogyrrrvryryryvyvyyyyyorgyyrgoyroyvovgyrryyrovgvggryvoggryrvrvrrrggyogyrrrrovrovyyyorrgyoygvvyyyvrrovggorgrvyroyyvvyrrrgvvyroryrovrrrggryvrrryoryyorroyyyyooroogvvovyvgrryrgoyoyyyyyvvgyovyrvroryyvrrrygoyryrrvorvyygvrvgyyrrvyroyy"
    //red (r), orange (o), yellow (y), green (g), blue (b), and violet (v)
    val color_pos = Map('r' -> 0, 'o' -> 1, 'y' -> 2, 'g' -> 3, 'b' -> 4, 'v' -> 5)
    println(compute_length(color_pos)('r', program))
    val order = "rvbgyo"
    //val reorderd = program.map[Int]((c :Char)  => order.indexOf(c)).sorted.map(order.charAt)
    //println(compute_length(color_pos)('r', reorderd.mkString))
    println(compute_length(color_pos)('r', program.sortBy(order.indexOf(_))))
