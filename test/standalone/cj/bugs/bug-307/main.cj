import std.collection.ArrayList
import std.math.Number

@OverflowSaturating
func add<T>(x: T, y: T): T where T <: Number<T> {
    x + y
}

main() {
    let values = ArrayList<UInt8>([250, 22])
    println(add(values[0], values[1]))
}
