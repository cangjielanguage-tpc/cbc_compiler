@C
public struct BigArgs {
    var a: Int64 = 0
    var b: Int64 = 0
    var c: Int64 = 0
    var d: Int64 = 0
}

@C
public struct SmallArgs {
    var a: Int64 = 0
    var b: Int64 = 0
}

@C
public func simpleCallback(a: Int64, b: Int64): Int64 {
    println("CBC CFunc: a=${a}, b=${b}")
    let result = a - b
    println("CBC CFunc: returning ${result}")
    return result
}

@C
public func bigCallback(value: BigArgs, marker: Int64): Int64 {
    let result = value.a + 2 * value.b + 3 * value.c + 4 * value.d + marker
    println("CBC CFunc: big struct ${result}")
    return result
}

@C
public func smallCallback(value: SmallArgs, marker: Int64): Int64 {
    let result = value.a + 2 * value.b + marker
    println("CBC CFunc: small struct ${result}")
    return result
}

@C
public func stackCallback(a: Int64, b: Int64, c: Int64, d: Int64, e: Int64,
                         f: Int64, g: Int64, h: Int64, i: Int64, j: Int64): Int64 {
    let result = a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * f + 7 * g + 8 * h + 9 * i + 10 * j
    println("CBC CFunc: stack args ${result}")
    return result
}

@C
public func smallReturnCallback(a: Int64, b: Int64): SmallArgs {
    var result = SmallArgs()
    result.a = a + 1
    result.b = b - 2
    println("CBC CFunc: small return ${result.a}, ${result.b}")
    return result
}

@C
public func bigReturnCallback(a: Int64, b: Int64): BigArgs {
    var result = BigArgs()
    result.a = a
    result.b = b
    result.c = a + b
    result.d = a - b
    println("CBC CFunc: big return ${result.a}, ${result.b}, ${result.c}, ${result.d}")
    return result
}

@C
public func float32Callback(a: Float32, b: Float32): Float32 {
    let result = a - 2.0f32 * b
    println("CBC CFunc: Float32 ${result}")
    return result
}

@C
public func mixedCallback(a: Int64, b: Float64, c: Int64, d: Float64): Float64 {
    let result = Float64(a) + 2.0 * b + 2.0 * Float64(c) + 4.0 * d
    println("CBC CFunc: mixed args ${result}")
    return result
}

@C
public func floatIntCallback(a: Float64, b: Float64): Int64 {
    let result = Int64(a - b)
    println("CBC CFunc: float args integer return ${result}")
    return result
}

@C
public func floatReturnCallback(): Float64 {
    println("CBC CFunc: no args float return")
    return -3.25
}

@C
public func mixedStackCallback(
    a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, h: Int64,
    x0: Float64, x1: Float64, x2: Float64, x3: Float64, x4: Float64,
    x5: Float64, x6: Float64, x7: Float64, x8: Float64, x9: Float64): Float64 {
    let integers = a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * f + 7 * g + 8 * h
    let floats = x0 + 2.0 * x1 + 3.0 * x2 + 4.0 * x3 + 5.0 * x4 +
                 6.0 * x5 + 7.0 * x6 + 8.0 * x7 + 9.0 * x8 + 10.0 * x9
    let result = Float64(integers) + floats
    println("CBC CFunc: mixed stack args ${result}")
    return result
}

foreign func callSimpleCallback(callback: CFunc<(Int64, Int64) -> Int64>): Int32
foreign func callBigCallback(callback: CFunc<(BigArgs, Int64) -> Int64>): Int32
foreign func callSmallCallback(callback: CFunc<(SmallArgs, Int64) -> Int64>): Int32
foreign func callStackCallback(callback: CFunc<(Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64) -> Int64>): Int32
foreign func callSmallReturnCallback(callback: CFunc<(Int64, Int64) -> SmallArgs>): Int32
foreign func callBigReturnCallback(callback: CFunc<(Int64, Int64) -> BigArgs>): Int32
foreign func callFloat32Callback(callback: CFunc<(Float32, Float32) -> Float32>): Int32
foreign func callMixedCallback(callback: CFunc<(Int64, Float64, Int64, Float64) -> Float64>): Int32
foreign func callFloatIntCallback(callback: CFunc<(Float64, Float64) -> Int64>): Int32
foreign func callFloatReturnCallback(callback: CFunc<() -> Float64>): Int32
foreign func callMixedStackCallback(
    callback: CFunc<(Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64,
                    Float64, Float64, Float64, Float64, Float64,
                    Float64, Float64, Float64, Float64, Float64) -> Float64>): Int32

main(): Int64 {
    println("CBC: calling C")
    var failures: Int32 = 0
    unsafe {
        failures += callSimpleCallback(simpleCallback)
        failures += callBigCallback(bigCallback)
        failures += callSmallCallback(smallCallback)
        failures += callStackCallback(stackCallback)
        failures += callSmallReturnCallback(smallReturnCallback)
        failures += callBigReturnCallback(bigReturnCallback)
        failures += callFloat32Callback(float32Callback)
        failures += callMixedCallback(mixedCallback)
        failures += callFloatIntCallback(floatIntCallback)
        failures += callFloatReturnCallback(floatReturnCallback)
        failures += callMixedStackCallback(mixedStackCallback)
    }
    println("CBC: callback failures ${failures}")
    return Int64(failures)
}
