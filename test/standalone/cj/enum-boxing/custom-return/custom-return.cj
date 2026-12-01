enum MyOption2<K, V> {
    Some(K) | None
}

interface Src<T> {
    func next(present: Bool): MyOption2<T, Int64>
}

class IntSrc <: Src<Int64> {
    public func next(present: Bool): MyOption2<Int64, Int64> {
        if (present) { MyOption2.Some(44) } else { MyOption2.None }
    }
}

func show(src: Src<Int64>) {
    for (present in [true, false]) {
        match (src.next(present)) {
            case MyOption2.Some(v) => println(v)
            case MyOption2.None => println("none")
        }
    }
}

main() {
    show(IntSrc())
    0
}
