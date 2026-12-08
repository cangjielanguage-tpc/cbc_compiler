open class A2 {}
interface Marker {}
class A3 <: A2 & Marker {}

func identity<T>(value: T): T { value }

func matches<T, U>(value: T, depth: Int64): Bool {
    if (depth > 0) {
        return matches<T, U>(value, depth - 1)
    }
    return value is U
}

main() {
    let tuple = (A3(), A3())
    let widened = identity<(A2, A2)>(tuple)
    println(widened is (A2, A3))
    println(matches<(A2, A2), (A2, A3)>(widened, 1))
    println(matches<(A2, A2), (A2, A3)>((A3(), A2()), 1))

    let boxed: Any = widened
    println(matches<Any, (A2, A3)>(boxed, 1))
    println(matches<Any, (A2, A3, A2)>(boxed, 1))
    println(matches<Any, A2>(boxed, 1))
    println(matches<Any, Any>(boxed, 1))
    println(matches<Any, (A2, A3)>(A3(), 1))
    println(matches<Any, A2>(A3(), 1))

    let withoutMarker: (A2, A2) = (A3(), A2())
    println(matches<Any, (A2, Marker)>(boxed, 1))
    println(matches<Any, (A2, Marker)>(withoutMarker, 1))

    let nested: (Int64, (A2, A2)) = (7, widened)
    println(matches<(Int64, (A2, A2)), (Int64, (A2, A3))>(nested, 1))
}
