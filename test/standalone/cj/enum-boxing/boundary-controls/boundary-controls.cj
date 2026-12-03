class Ref {
    Ref(let value: Int64) {}
}

// Reversed constructor order and an unused parameter preceding the payload.
enum Reversed<V, K> {
    Empty | Full(K)
}

interface Shapes<T> {
    func optional(x: ?T): ?T
    func reversed(x: Reversed<Int64, T>): Reversed<Int64, T>
    func nested(x: ??T): ??T
}

class GenericShapes<T> <: Shapes<T> {
    public func optional(x: ?T): ?T { x }
    public func reversed(x: Reversed<Int64, T>): Reversed<Int64, T> { x }
    public func nested(x: ??T): ??T { x }
}

class RefShapes <: Shapes<Ref> {
    public func optional(x: ?Ref): ?Ref { x }
    public func reversed(x: Reversed<Int64, Ref>): Reversed<Int64, Ref> { x }
    public func nested(x: ??Ref): ??Ref { x }
}

func show(src: Shapes<Ref>) {
    try {
        match (src.optional(Some(Ref(61)))) {
            case Some(v) => println("optional some ${v.value}")
            case None => println("WRONG")
        }
        match (src.optional(None)) {
            case Some(_) => println("WRONG")
            case None => println("optional none")
        }
    } catch (e: Exception) {
        println("optional FAILED: ${e.message}")
    }
    try {
        match (src.reversed(Reversed.Full(Ref(62)))) {
            case Reversed.Full(v) => println("reversed some ${v.value}")
            case Reversed.Empty => println("WRONG")
        }
        match (src.reversed(Reversed.Empty)) {
            case Reversed.Full(_) => println("WRONG")
            case Reversed.Empty => println("reversed none")
        }
    } catch (e: Exception) {
        println("reversed FAILED: ${e.message}")
    }
    try {
        for (x in [Some(Some(Ref(63))), Some(None<Ref>), None<Option<Ref>>]) {
            match (src.nested(x)) {
                case Some(Some(v)) => println("nested some ${v.value}")
                case Some(None) => println("nested some none")
                case None => println("nested none")
            }
        }
    } catch (e: Exception) {
        println("nested FAILED: ${e.message}")
    }
}

main() {
    show(GenericShapes<Ref>())
    show(RefShapes())
    0
}
