interface First {}
interface Second {}
interface Result {
    func value(): Int64
}
class Both <: First & Second {}
class OnlyFirst <: First {}
class OnlySecond <: Second {}
class Neither {}
class Container<T> {}

extend<T> Container<T> <: Result where T <: First & Second {
    public func value(): Int64 { 42 }
}

func check<T>(value: Container<T>) {
    println(value is Result)
    if (let Some(result) <- (value as Result)) {
        println(result.value())
    }
}

main() {
    check(Container<Both>())
    check(Container<OnlyFirst>())
    check(Container<OnlySecond>())
    check(Container<Neither>())
    0
}
