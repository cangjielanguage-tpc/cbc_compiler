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

foreign func callInterpretedCallback(): Int64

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

main(): Int64 {
    println("CBC: calling C")
    let result = unsafe { callInterpretedCallback() }
    println("CBC: C returned ${result}")
    if (result == -42) {
        return 0
    }
    return 1
}
