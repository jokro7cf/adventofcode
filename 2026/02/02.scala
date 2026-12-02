package aoc2026.day02;

def colour_dist(colours: Map[Char, Int])(a: Char, b: Char): Int =
    if a == b then
        colours.size
    else
        (colours(b) - colours(a) + colours.size) % colours.size


def compute_length(colours: Map[Char, Int])(start: Char, program: String) : Int =
    // All ideas compute the distance of the next to the previous instruction using a sliding window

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

    // Part 2
    // If you think about it then optimal order is always to go the colour
    // that is "furthest" from the previous.
    // So in the above map we just start at r and then go backwards
    // to get this order
    val order = "rvbgyo"
    // We explicitly sort the string
    println(compute_length(color_pos)('r', program.sortBy(order.indexOf(_))))
    // Alternativey we could count how often each color apears and 
    // compute the total length in a "smart" way
