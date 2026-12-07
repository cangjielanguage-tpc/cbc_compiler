@OverflowThrowing
func traceLeaf(a: Int64, b: Int64): Int64 {
    return a + b
}

func traceCaller(a: Int64, b: Int64): Int64 {
    return traceLeaf(a, b) ^ 1
}

@OverflowWrapping
main(): Int64 {
    for (i in 0..400000) {
        if (traceCaller(i, 2) != ((i + 2) ^ 1)) {
            return 1
        }
    }

    println("Throwing after warmup")
    try {
        traceCaller(Int64.Max, 1)
        return 2
    } catch (e: OverflowException) {
        for (frame in e.getStackTrace()) {
            println("STACK ${frame}")
        }
    }
    return 0
}
