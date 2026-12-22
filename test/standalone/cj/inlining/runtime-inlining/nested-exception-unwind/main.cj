func coldThrow(seed: Int64, error: Exception): Float64 {
    if (seed >= 0) {
        throw error
    }
    return 1.0
}

@OverflowWrapping
func inner(seed: Int64, shouldThrow: Bool, error: Exception): Float64 {
    var keptInt = seed + 30
    var keptFloat = Float64(seed) + 3.0
    for (_ in 0..((seed & 1) + 1)) {
        keptInt *= 2
        keptFloat *= 2.0
    }
    var result = 0.0
    if (shouldThrow) {
        result = coldThrow(seed, error)
    }
    return result + Float64(keptInt) + keptFloat
}

@OverflowWrapping
func middle(seed: Int64, shouldThrow: Bool, error: Exception): Float64 {
    var keptInt = seed + 20
    var keptFloat = Float64(seed) + 2.0
    for (_ in 0..((seed & 1) + 1)) {
        keptInt *= 2
        keptFloat *= 2.0
    }
    let result = inner(seed, shouldThrow, error)
    return result + Float64(keptInt) + keptFloat
}

@OverflowWrapping
func checkUnwind(seed: Int64, shouldThrow: Bool, error: Exception): Bool {
    var keptInt = seed + 10
    var keptFloat = Float64(seed) + 1.0
    for (_ in 0..((seed & 1) + 1)) {
        keptInt *= 2
        keptFloat *= 2.0
    }
    let factor: Int64 = if ((seed & 1) == 0) { 2 } else { 4 }
    try {
        let result = middle(seed, shouldThrow, error)
        return !shouldThrow && result + Float64(keptInt) + keptFloat == Float64(factor * (6 * seed + 66))
    } catch (actual: Exception) {
        return shouldThrow && refEq(actual, error) && keptInt == factor * (seed + 10) &&
            keptFloat == Float64(factor * (seed + 1))
    }
}

@OverflowWrapping
func runIterations(n: Int64, throwCount: Int64, error: Exception, phase: String): Unit {
    var normalPassed = 0
    var unwindPassed = 0
    for (i in 0..n) {
        let shouldThrow = i >= n - throwCount
        if (checkUnwind(i & 63, shouldThrow, error)) {
            if (shouldThrow) {
                unwindPassed++
            } else {
                normalPassed++
            }
        }
    }
    println("${phase}: normal returns passed = ${normalPassed}")
    println("${phase}: unwinds passed = ${unwindPassed}")
}

main(): Int64 {
    let error = Exception("expected")
    runIterations(50000, 0, error, "warmup")
    sleep(Duration.millisecond * 50)
    // Call coldThrow only eight times, below the default hot-call threshold.
    runIterations(300008, 8, error, "main")
    return 0
}
