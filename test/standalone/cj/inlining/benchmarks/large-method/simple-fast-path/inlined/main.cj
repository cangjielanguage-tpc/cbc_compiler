import std.time.*

const dataSize: Int64 = 100
const iterations: Int64 = 1000000

@OverflowWrapping
func run(data: Array<Int64>, n: Int64): Int64 {
    let imm: Int64 = 7
    var sum: Int64 = 0
    for (iteration in 0..n) {
        data[0] = iteration % 1000

        var result: Int64 = 0
        var i: Int64 = 0
        while (i < dataSize) {
            result += data[i] + imm
            i++
        }
        sum += result
    }
    return sum
}

@OverflowWrapping
main(): Int64 {
    let data = Array<Int64>(dataSize) { i => i * 13 + 17 }
    // The input repeats every 1000 iterations.
    let sumPerPeriod: Int64 = 67232500
    if (run(data, 100000) != sumPerPeriod * 100) {
        return 1
    }

    let started = MonoTime.now()
    let sum = run(data, iterations)
    let elapsed = MonoTime.now() - started

    if (sum != sumPerPeriod * (iterations / 1000)) {
        return 1
    }
    println(elapsed.toMilliseconds())
    return 0
}
