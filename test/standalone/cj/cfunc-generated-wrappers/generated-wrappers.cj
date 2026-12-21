@C
public struct Pair {
    var left: Int64 = 0
    var right: Int64 = 0
}

@C
public func mixed(n: UInt8, x: Float32): Float32 {
    return Float32(n) + 2.0f32 * x
}

@C
public func swapPair(p: Pair): Pair {
    var result = Pair()
    result.left = p.right
    result.right = p.left
    return result
}

@C
public func spilled(i0: Int64, f0: Float64, i1: Int64, f1: Float64, i2: Int64, f2: Float64,
                    i3: Int64, f3: Float64, i4: Int64, f4: Float64, i5: Int64, f5: Float64,
                    i6: Int64, f6: Float64, i7: Int64, f7: Float64, i8: Int64, f8: Float64,
                    i9: Int64, f9: Float64): Float64 {
    let integers = i0 + 2 * i1 + 3 * i2 + 4 * i3 + 5 * i4 +
                   6 * i5 + 7 * i6 + 8 * i7 + 9 * i8 + 10 * i9
    let floats = f0 + 2.0 * f1 + 3.0 * f2 + 4.0 * f3 + 5.0 * f4 +
                 6.0 * f5 + 7.0 * f6 + 8.0 * f7 + 9.0 * f8 + 10.0 * f9
    return Float64(integers) + floats
}

var marks: Int64 = 0

@C
public func mark(): Unit {
    marks += 1
}

foreign func runCallbacks(): Int32

main(): Int64 {
    let status = unsafe { runCallbacks() }
    if (status != 0) {
        return 1
    }
    if (marks != 1) {
        println("mark: expected one call, got ${marks}")
        return 1
    }
    println("generated callbacks OK")
    return 0
}
