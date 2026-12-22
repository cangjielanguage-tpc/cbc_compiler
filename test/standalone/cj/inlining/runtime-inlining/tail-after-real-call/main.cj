// Virtual dispatch keeps the call real even after readTailAfterCall is inlined.
open class Leaf {
    public open func realLeaf(seed: Int64): Int64 {
        return seed ^ 73
    }
}

let leaf = Leaf()

@OverflowWrapping
func readTailAfterCall(
    seed: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, tail: Int64
): Int64 {
    let child = leaf.realLeaf(seed)
    return (child ^ tail) + a + b + c + d + e + f + g
}

@OverflowWrapping
func runIterations(n: Int64): Int64 {
    for (i in 0..n) {
        let tail = i ^ 0x76543210
        if (readTailAfterCall(i, 1, 2, 3, 4, 5, 6, 7, tail) != ((i ^ 73) ^ tail) + 28) {
            return 1
        }
    }
    return 0
}

main(): Int64 {
    if (runIterations(50000) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    if (runIterations(200000) != 0) { return 1 }
    println("OK")
    return 0
}
