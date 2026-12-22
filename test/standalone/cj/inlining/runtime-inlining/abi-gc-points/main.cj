import std.runtime.gc

class Root {
    public let value: Int64

    public init(value: Int64) {
        this.value = value
    }
}

@OverflowWrapping
func tailWithGC(
    seed: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, root: Root
): Int64 {
    var n = seed
    var count = 0
    while (n != 0) {
        count++
        n = n >> 1
    }
    return count + a + b + c + d + e + f + g + root.value
}

@OverflowWrapping
func sretWithGC(seed: Int64): VArray<Int64, $2> {
    var n = seed
    var count = 0
    while (n != 0) {
        count++
        n = n >> 1
    }
    return [count, seed + count]
}

@OverflowWrapping
func checkAbiGC(root: Root, seed: Int64): Bool {
    let tail = tailWithGC(seed, 1, 2, 3, 4, 5, 6, 7, root)
    let pair = sretWithGC(seed)
    return tail == root.value + 59 && pair[0] == 31 && pair[1] == seed + 31
}

func runIterations(n: Int64, root: Root): Int64 {
    for (i in 0..n) {
        if (!checkAbiGC(root, 0x40000000 + (i & 63))) {
            return 1
        }
    }

    return 0
}

main(): Int64 {
    let root = Root(11)
    if (runIterations(50000, root) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    let collector = spawn {
        for (_ in 0..16) {
            gc()
            sleep(Duration.millisecond * 5)
        }
        0
    }
    let result = runIterations(100000, root)
    collector.get()
    if (result != 0) { return result }
    println("OK")
    return 0
}
