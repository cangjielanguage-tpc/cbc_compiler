import support.*

interface Marker<T> {}

extend<T> ExpansionBox<T> <: Marker<ExpansionBox<ExpansionBox<T>>> {}

class Holder<T> {
    func value(): Int64 { 17 }
}

main(): Int64 {
    println(Holder<ExpansionBox<Int64>>().value())
    0
}
