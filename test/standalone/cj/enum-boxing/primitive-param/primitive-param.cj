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

class PairSink <: Sink<(Int64, Int64)> {
    public func accept(x: ?(Int64, Int64)): Int64 {
        match (x) {
            case Some(v) => v[0] + v[1]
            case None => -2
        }
    }
}

func showInt(sink: Sink<Int64>) {
    try {
        println(sink.accept(Some(43)))
        println(sink.accept(None))
    } catch (e: Exception) {
        println("IntSink FAILED: ${e.message}")
    }
}

func showPair(sink: Sink<(Int64, Int64)>) {
    try {
        println(sink.accept(Some((19, 27))))
        println(sink.accept(None))
    } catch (e: Exception) {
        println("PairSink FAILED: ${e.message}")
    }
}

main() {
    showInt(IntSink())
    showPair(PairSink())
    0
}
