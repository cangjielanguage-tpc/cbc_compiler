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
    public func identity(value: T): T { value }
}

class GenericDerived<T> <: GenericBase<T> & GenericRight<T> {}

func readRoot(value: Root): Int64 { value.value() }
func readLeft(value: Left): Int64 { value.value() }
func readRight(value: Right): Int64 { value.value() }

main(): Int64 {
    let value = Derived()
    println(readRoot(value))
    println(readLeft(value))
    println(readRight(value))
    if (readRoot(Reversed()) != 42) { return 1 }
    let genericInt: GenericRoot<Int64> = GenericDerived<Int64>()
    let genericString: GenericRoot<String> = GenericDerived<String>()
    if (genericInt.identity(73) != 73) { return 2 }
    if (genericString.identity("priority") != "priority") { return 3 }
    0
}
