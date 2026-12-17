import std.time.*

const arraySize: Int64 = 100
const iterations: Int64 = 200000

@OverflowWrapping
func my_abs(x: Int64): Int64 {
    if (x < 0) {
        return -x
    } else {
        return x
    }
}

@OverflowWrapping
func compute(
    a: Array<Int64>,
    b: Array<Int64>,
    c: Array<Int64>,
    d: Array<Int64>,
    out: Array<Int64>,
    n: Int64
): Unit {
    for (i in 0..n) {
        let sum = a[i] + b[i] + c[i] + d[i]
        out[i] = my_abs(sum)
    }
}

@OverflowWrapping
func run(
    a: Array<Int64>,
    b: Array<Int64>,
    c: Array<Int64>,
    d: Array<Int64>,
    out: Array<Int64>,
    n: Int64
): Unit {
    for (i in 0..n) {
        compute(a, b, c, d, out, arraySize)
    }
}

@OverflowWrapping
main(): Int64 {
    let a = Array<Int64>(arraySize) { i => i - 50 }
    let b = Array<Int64>(arraySize) { i => i * 2 - 100 }
    let c = Array<Int64>(arraySize) { i => 200 - i * 3 }
    let d = Array<Int64>(arraySize) { i => (i % 2) * 150 - 75 }
    let out = Array<Int64>(arraySize, repeat: 0)

    run(a, b, c, d, out, 100000)
    let started = MonoTime.now()
    run(a, b, c, d, out, iterations)
    let elapsed = MonoTime.now() - started

    if (out[0] != 25 || out[1] != 125) {
        return 1
    }
    println(elapsed.toMilliseconds())
    return 0
}
