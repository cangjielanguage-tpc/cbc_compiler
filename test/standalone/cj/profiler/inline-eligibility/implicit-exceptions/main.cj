class Marker {
    let value: Int64

    init(value: Int64) {
        this.value = value
    }
}

@OverflowThrowing
func sumCaught(a: Int64, b: Int64, marker: Marker): Int64 {
    try {
        return a + b
    } catch (e: OverflowException) {
        return marker.value
    }
}

@OverflowThrowing
func sumEscapes(a: Int64, b: Int64): Int64 {
    return a + b
}

func checkCaught(a: Int64, b: Int64, marker: Marker, caller: Marker, expected: Int64): Bool {
    return sumCaught(a, b, marker) == expected && caller.value == 17
}

func checkEscapes(a: Int64, b: Int64, caller: Marker, overflow: Bool): Bool {
    try {
        return sumEscapes(a, b) == 3 && !overflow
    } catch (e: OverflowException) {
        return overflow && caller.value == 17
    }
}

@OverflowWrapping
main(): Int64 {
    let marker = Marker(42)
    let caller = Marker(17)
    for (i in 0..200000) {
        let overflow = (i & 255) == 0
        let a = if (overflow) { Int64.Max } else { 1 }
        let expected = if (overflow) { 42 } else { 3 }
        if (!checkCaught(a, 2, marker, caller, expected) || !checkEscapes(a, 2, caller, overflow)) {
            return 1
        }
    }
    println("OK")
    return 0
}
