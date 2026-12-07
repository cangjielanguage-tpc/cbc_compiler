interface Snapshot<T> {
    func snapshot(): Array<T> { [] }
}

struct Values<T> {
    let elements: Array<T>

    public init(elements: Array<T>) {
        this.elements = elements
    }
}

extend<T> Values<T> <: Snapshot<T> {
    public func snapshot(): Array<T> { elements.clone() }
}

interface Root {
    func value(): Int64 { 10 }
}

interface Left <: Root {}
interface Right <: Root {}

open class Base <: Left {
    public func value(): Int64 { 42 }
}

class Derived <: Base & Right {}

class Reversed <: Base & Root & Right {}

interface GenericRoot<T> {
    func identity(value: T): T { value }
}

interface GenericLeft<T> <: GenericRoot<T> {}
interface GenericRight<T> <: GenericRoot<T> {}

open class GenericBase<T> <: GenericLeft<T> {
    public func identity(value: T): T {
        println("generic implementation")
        value
    }
}

class GenericDerived<T> <: GenericBase<T> & GenericRight<T> {}

func check<T>(values: Snapshot<T>): Int64 {
    values.snapshot().size
}

func readRoot(value: Root): Int64 { value.value() }
func readLeft(value: Left): Int64 { value.value() }
func readRight(value: Right): Int64 { value.value() }

main(): Int64 {
    let values = Values<Int64>([10, 20, 30])
    println(values.snapshot().size)
    println(check<Int64>(values))

    let frames: Array<StackTraceElement> = []
    let collection: Collection<StackTraceElement> = frames
    println(collection.toArray().size)

    let value = Derived()
    println(readRoot(value))
    println(readLeft(value))
    println(readRight(value))
    println(readRoot(Reversed()))

    let genericInt: GenericRoot<Int64> = GenericDerived<Int64>()
    let genericString: GenericRoot<String> = GenericDerived<String>()
    println(genericInt.identity(73))
    println(genericString.identity("priority"))
    0
}
