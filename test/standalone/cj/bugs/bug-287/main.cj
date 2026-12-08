import std.sync.{AtomicBool, SyncCounter}

let exceptionCount = 100000
var garbage: Array<Int64> = [0]

class Marker {
    let value: Int64

    init(value: Int64) {
        this.value = value
    }
}

@OverflowThrowing
func readAfterOverflow(a: Int64, b: Int64, expected: Int64): Int64 {
    let marker = Marker(expected)
    try {
        return a + b
    } catch (e: OverflowException) {
        return marker.value
    }
}

@OverflowThrowing
func readAfterCast(value: Int64, expected: Int64): Int64 {
    let marker = Marker(expected)
    try {
        return Int64(Int8(value))
    } catch (e: OverflowException) {
        return marker.value
    }
}

@OverflowSaturating
func divideOrReadMarker(value: Int64, divisor: Int64, expected: Int64): Int64 {
    let marker = Marker(expected)
    try {
        return value / divisor
    } catch (_: ArithmeticException) {
        return marker.value
    }
}

@OverflowThrowing
func negateOrReadMarker(value: Int64, expected: Int64): Int64 {
    let marker = Marker(expected)
    try {
        return -value
    } catch (_: OverflowException) {
        return marker.value
    }
}

func testOverflow(): Bool {
    for (i in 0..exceptionCount) {
        let actual = readAfterOverflow(Int64.Max, 1, i)
        if (actual != i) {
            println("Wrong value after overflow: expected ${i}, got ${actual}")
            return false
        }
    }
    return true
}

func testCheckedCast(): Bool {
    for (i in 0..exceptionCount) {
        let actual = readAfterCast(Int64.Max, i)
        if (actual != i) {
            println("Wrong value after checked cast: expected ${i}, got ${actual}")
            return false
        }
    }
    return true
}

@OverflowWrapping
func testDivision(): Bool {
    for (i in 0..(2 * exceptionCount)) {
        let divisor = i & 1
        let expected = if (divisor == 0) { i + 1 } else { i }
        let actual = divideOrReadMarker(i, divisor, i + 1)
        if (actual != expected) {
            println("Wrong value after division: expected ${expected}, got ${actual}")
            return false
        }
    }
    return true
}

@OverflowWrapping
func testNegation(): Bool {
    for (i in 0..(2 * exceptionCount)) {
        let overflows = (i & 1) == 0
        let value = if (overflows) { Int64.Min } else { i }
        let expected = if (overflows) { i + 1 } else { -i }
        let actual = negateOrReadMarker(value, i + 1)
        if (actual != expected) {
            println("Wrong value after checked negation: expected ${expected}, got ${actual}")
            return false
        }
    }
    return true
}

@OverflowSaturating
func divideForGC(value: Int64, divisor: Int64): Int64 {
    return value / divisor
}

@OverflowThrowing
func negateForGC(value: Int64): Int64 {
    return -value
}

@OverflowThrowing
func castForGC(value: Int64): Int8 {
    return Int8(value)
}

@OverflowWrapping
func testCheckedCastGCMap(): Bool {
    var caught = 0
    for (i in 0..(2 * exceptionCount)) {
        let value = if ((i & 1) == 0) { Int64.Max } else { i & 127 }
        try {
            if (Int64(castForGC(value)) != value) { return false }
        } catch (_: OverflowException) {
            caught += 1
        }
    }
    if (caught != exceptionCount) {
        println("Wrong checked cast exception count: ${caught}")
        return false
    }
    return true
}

@OverflowWrapping
func testDivisionGCMap(): Bool {
    var caught = 0
    // Repeated exception allocation makes GC visit the throwing CBC frame.
    for (i in 0..(2 * exceptionCount)) {
        try {
            if (divideForGC(i, i & 1) != i) { return false }
        } catch (_: ArithmeticException) {
            caught += 1
        }
    }
    if (caught != exceptionCount) {
        println("Wrong division exception count: ${caught}")
        return false
    }
    return true
}

@OverflowWrapping
func testNegationGCMap(): Bool {
    var caught = 0
    for (i in 0..(2 * exceptionCount)) {
        let value = if ((i & 1) == 0) { Int64.Min } else { i }
        try {
            if (negateForGC(value) != -i) { return false }
        } catch (_: OverflowException) {
            caught += 1
        }
    }
    if (caught != exceptionCount) {
        println("Wrong negation exception count: ${caught}")
        return false
    }
    return true
}

main(): Int64 {
    let stop = AtomicBool(false)
    let started = SyncCounter(1)
    let worker = spawn {
        garbage = Array<Int64>(2048, repeat: 0)
        started.dec()
        while (!stop.load()) {
            garbage = Array<Int64>(2048, repeat: 0)
        }
    }
    started.waitUntilZero()
    try {
        println(testOverflow())
        println(testCheckedCast())
        println(testCheckedCastGCMap())
        println(testDivision())
        println(testNegation())
        println(testDivisionGCMap())
        println(testNegationGCMap())
    } finally {
        stop.store(true)
        worker.get()
    }
    return 0
}
