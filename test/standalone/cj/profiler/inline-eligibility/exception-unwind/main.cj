@OverflowWrapping
func throwReady(seed: Int64, error: Exception): Int64 {
    var n = seed
    var a = seed + 1
    var b = seed + 2
    var c = seed + 3
    var d = seed + 4
    while (n != 0) {
        a = (a ^ n) + b
        b = (b ^ n) + c
        c = (c ^ n) + d
        d = (d ^ n) + a
        n = n >> 1
    }
    if ((seed & 1) != 0) {
        throw error
    }
    return (a ^ b ^ c ^ d) & 1
}

@OverflowWrapping
func checkThrow(seed: Int64, error: Exception): Bool {
    try {
        let result = throwReady(seed, error)
        return (seed & 1) == 0 && (result == 0 || result == 1)
    } catch (actual: Exception) {
        return (seed & 1) != 0 && refEq(actual, error)
    }
}

@OverflowWrapping
func catchInside(seed: Int64, error: Exception): Int64 {
    try {
        if ((seed & 3) != 0) {
            throw error
        }
        return seed + 1
    } catch (actual: IllegalArgumentException) {
        return seed + 2
    }
}

@OverflowWrapping
func checkLocalCatch(seed: Int64, error: Exception): Bool {
    let path = seed & 3
    try {
        let result = catchInside(seed, error)
        return (path == 0 && result == seed + 1) || (path == 1 && result == seed + 2)
    } catch (actual: Exception) {
        return path >= 2 && refEq(actual, error)
    }
}

@OverflowWrapping
main(): Int64 {
    let error = Exception("expected")
    let inner = IllegalArgumentException("handled in callee")
    for (i in 0..300000) {
        if (!checkThrow(0x40000000 + (i & 63), error)) {
            return 1
        }
        if (!checkLocalCatch(i, if ((i & 3) == 1) { inner } else { error })) {
            return 2
        }
    }
    println("OK")
    return 0
}
