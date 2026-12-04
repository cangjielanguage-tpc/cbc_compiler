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
    for (i in 0..350000) {
        let actual = readAfterOverflow(Int64.Max, 1, i)
        if (actual != i) {
            println("Wrong value after overflow: expected ${i}, got ${actual}")
            return false
        }
    }
    return true
}

func testCheckedCast(): Bool {
    for (i in 0..350000) {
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
    for (i in 0..700000) {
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
    for (i in 0..700000) {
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

@OverflowWrapping
func testDivisionGCMap(): Bool {
    var caught = 0
    // Repeated exception allocation makes GC visit the throwing CBC frame.
    for (i in 0..700000) {
        try {
            if (divideForGC(i, i & 1) != i) { return false }
        } catch (_: ArithmeticException) {
            caught += 1
        }
    }
    if (caught != 350000) {
        println("Wrong division exception count: ${caught}")
        return false
    }
    return true
}

@OverflowWrapping
func testNegationGCMap(): Bool {
    var caught = 0
    for (i in 0..700000) {
        let value = if ((i & 1) == 0) { Int64.Min } else { i }
        try {
            if (negateForGC(value) != -i) { return false }
        } catch (_: OverflowException) {
            caught += 1
        }
    }
    if (caught != 350000) {
        println("Wrong negation exception count: ${caught}")
        return false
    }
    return true
}

main(): Int64 {
    println(testOverflow())
    println(testCheckedCast())
    println(testDivision())
    println(testNegation())
    println(testDivisionGCMap())
    println(testNegationGCMap())
    return 0
}
