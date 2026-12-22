import std.runtime.*

func withLiveness(value: Int64): Int64 {
    gc()
    return value + 5
}

func withExceptionRegions(value: Int64): Int64 {
    try {
        if (value < 0) {
            throw IllegalArgumentException()
        }
        return value + 6
    } catch (_: IllegalArgumentException) {
        return value
    }
}

func checkMetadata(value: Int64): Int64 {
    if (withLiveness(value) != value + 5 || withExceptionRegions(value) != value + 6) {
        return 1
    }
    return 0
}

func runIterations(n: Int64): Int64 {
    for (iteration in 0..n) {
        if (checkMetadata(iteration & 7) != 0) {
            return 1
        }
    }
    return 0
}

main(): Int64 {
    if (runIterations(50000) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    if (runIterations(500000) != 0) { return 1 }
    println("OK")
    return 0
}
