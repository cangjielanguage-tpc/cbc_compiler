interface Reader<T> {
    func read(): T
}

interface Sum {
    static func sum(a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, h: Int64): Int64
}

class Adder <: Sum {
    public static func sum(a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, h: Int64): Int64 {
        return a + b + c + d + e + f + g + h
    }
}

func dispatch<M>(x: Int64): Int64 where M <: Sum {
    return M.sum(1, 2, 3, 4, 5, 6, 7, x)
}

class Box<T> <: Reader<T> {
    let data: T
    init(data: T) { this.data = data }
    public func read(): T { return data }
}

func readField<T>(box: Box<T>): T {
    return box.data
}

func readGeneric<T>(reader: Reader<T>): T {
    return reader.read()
}

func checkBox(x: Int64): Bool {
    let box = Box<Int64>(x)
    return dispatch<Adder>(x) == x + 28 && readField(box) == x && readGeneric<Int64>(box) == x
}

func runIterations(n: Int64): Int64 {
    for (i in 0..n) {
        if (!checkBox(i)) {
            return 1
        }
    }
    return 0
}

main(): Int64 {
    if (runIterations(50000) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    if (runIterations(100000) != 0) { return 1 }
    println("OK")
    return 0
}
