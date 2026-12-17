@OverflowWrapping
func realLeaf(seed: Int64): Int64 {
    // SPAWN keeps this call out of the RT inliner. The measured path uses only registers.
    if (seed < 0) {
        let task = spawn { 0 }
        task.get()
    }
    return seed ^ 73
}

@OverflowWrapping
func readTailAfterCall(
    seed: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, tail: Int64
): Int64 {
    let child = realLeaf(seed)
    return (child ^ tail) + a + b + c + d + e + f + g
}

@OverflowWrapping
main(): Int64 {
    for (i in 0..200000) {
        let tail = i ^ 0x76543210
        if (readTailAfterCall(i, 1, 2, 3, 4, 5, 6, 7, tail) != ((i ^ 73) ^ tail) + 28) {
            return 1
        }
    }
    println("OK")
    return 0
}
