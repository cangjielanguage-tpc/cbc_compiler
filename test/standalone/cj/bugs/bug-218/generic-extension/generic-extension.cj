interface Member {
    func value(): Int64
    static func offset(): Int64
    static func id<T>(x: T): T
}

extend CString <: Member {
    public func value(): Int64 { 1 }
    public static func offset(): Int64 { 2 }
    public static func id<T>(x: T): T { x }
}

interface Apply<M> where M <: Member {
    func run(x: M, f: (M) -> M): M {
        viaStatic<Int64>(x, f, 3)
    }

    static func viaStatic<K>(x: M, f: (M) -> M, _: K): M {
        if (x is Option<M> || x.value() + M.offset() + M.id<Int64>(4) != 7) {
            throw Exception("wrong member dispatch")
        }
        f(x)
    }
}

enum Holder<M> where M <: Member {
    Hold(M)
}

extend<M> Holder<M> <: Apply<M> {}

main() {
    let x = unsafe { LibC.mallocCString("hello") }
    try {
        let result = Holder.Hold(x).run(x, { v: CString => v })
        println(result is CString)
    } finally {
        unsafe { LibC.free(x) }
    }
    0
}
