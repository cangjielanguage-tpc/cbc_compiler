import std.time.*

const dataSize: Int64 = 100
const iterations: Int64 = 1000000
const modulus: Int64 = 1000003

@OverflowWrapping
func run(data: Array<Int64>, n: Int64): Int64 {
    var sum: Int64 = 0
    for (iteration in 0..n) {
        data[0] = iteration % 1000

        var result: Int64 = 0
        for (i in 0..dataSize) {
            let x = data[i]
            let t1 = (x * 3 + 7) % modulus
            let t2 = (t1 * 5 + x + 11) % modulus
            let t3 = (t2 * 7 - t1 + modulus) % modulus
            let t4 = (t3 + result * 3 + i) % modulus
            result = (t4 * 11 + t2) % modulus
        }
        sum += result
    }
    return sum
}

@OverflowWrapping
main(): Int64 {
    let data = Array<Int64>(dataSize) { i => i * 13 + 17 }
    // The input repeats every 1000 iterations.
    let sumPerPeriod: Int64 = 499662441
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
