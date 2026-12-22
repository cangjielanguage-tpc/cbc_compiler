foreign func llabs(x: Int64): Int64

let absolute: CFunc<(Int64) -> Int64> = llabs

func nativePair(x: Int64): Int64 {
    return unsafe { llabs(-x) + absolute(-x - 1) }
}

func checkNative(x: Int64): Bool {
    return nativePair(x) + 123456789 == 123456790 + 2 * x
}

func runIterations(n: Int64): Int64 {
    for (i in 0..n) {
        if (!checkNative(i)) {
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
