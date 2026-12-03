interface Src<T> {
    func next(): ?T
}

class It <: Src<(Int64, Int64)> {
    public func next(): ?(Int64, Int64) { None }
}

main() {
    let src: Src<(Int64, Int64)> = It()
    match (src.next()) {
        case Some(v) => println("got ${v[0]}")
        case None => println("none")
    }
    0
}
