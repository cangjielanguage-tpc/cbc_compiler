interface RequiredValue {
    func value(): Int64
}

interface DefaultValue {
    func value(): Int64 { 23 }
}

class Derived <: RequiredValue & DefaultValue {}

func read(value: RequiredValue): Int64 { value.value() }

main(): Int64 {
    println(read(Derived()))
    0
}
