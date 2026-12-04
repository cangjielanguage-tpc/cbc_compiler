interface Src<T> {
    func next(present: Bool): ?T
}

class GenericSrc<T> <: Src<T> {
    GenericSrc(let value: T) {}

    public func next(present: Bool): ?T {
        if (present) { Some(value) } else { None }
    }
}

class IntSrc <: Src<Int64> {
    public func next(present: Bool): ?Int64 {
        if (present) { Some(42) } else { None }
    }
}

func show(src: Src<Int64>) {
    for (present in [true, false]) {
        match (src.next(present)) {
            case Some(v) => println(v)
            case None => println("none")
        }
    }
}

main() {
    show(GenericSrc<Int64>(41))
    show(IntSrc())
    0
}
