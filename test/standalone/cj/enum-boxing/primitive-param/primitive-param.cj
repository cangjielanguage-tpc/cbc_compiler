interface Sink<T> {
    func accept(x: ?T): Int64
}

class IntSink <: Sink<Int64> {
    public func accept(x: ?Int64): Int64 {
        match (x) {
            case Some(v) => v
            case None => -1
        }
    }
}

func show(sink: Sink<Int64>) {
    println(sink.accept(Some(43)))
    println(sink.accept(None))
}

main() {
    show(IntSink())
    0
}
