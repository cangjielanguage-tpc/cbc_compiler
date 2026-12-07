interface Base {
    func value(): Int64 { 10 }
}

interface Left <: Base {}
interface Right <: Base {}

struct Item {}

extend Item <: Left & Right {
    public func value(): Int64 { 21 }
}

func readBase(value: Base): Int64 { value.value() }
func readLeft(value: Left): Int64 { value.value() }
func readRight(value: Right): Int64 { value.value() }

main(): Int64 {
    let item = Item()
    println(readBase(item))
    println(readLeft(item))
    println(readRight(item))
    0
}
