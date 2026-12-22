@OverflowWrapping
func makeAdder(base: Int64): (Int64) -> Int64 {
    return {x: Int64 => base + x}
}

@OverflowWrapping
func literalArray(seed: Int64, data: Array<Int64>): Int64 {
    let a: Array<Int64> = [seed, seed + 1, seed + 2]
    return a[seed & 1] + data.size
}

@OverflowWrapping
func runIterations(n: Int64, phase: String): Unit {
    let fixed = makeAdder(4)
    let data: Array<Int64> = [1, 2, 3]
    var capturedPassed = 0
    var fixedPassed = 0
    var arrayPassed = 0
    for (i in 0..n) {
        let add = makeAdder(i)
        if (add(17) == i + 17) {
            capturedPassed++
        }
        if (fixed(17) == 21) {
            fixedPassed++
        }
        if (literalArray(i, data) == i + (i & 1) + 3) {
            arrayPassed++
        }
    }
    println("${phase}: captured closure passed = ${capturedPassed}")
    println("${phase}: fixed closure passed = ${fixedPassed}")
    println("${phase}: literal array passed = ${arrayPassed}")
}

main(): Int64 {
    runIterations(50000, "warmup")
    sleep(Duration.millisecond * 50)
    runIterations(750000, "main")
    return 0
}
