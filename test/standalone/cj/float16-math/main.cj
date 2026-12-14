import std.math.{abs, ceil, cos, exp, exp2, floor, log, log10, log2, sin, sqrt, trunc}

func halfSqrt(x: Float32): Float32 {
    Float32(sqrt(Float16(x)))
}

func halfAbs(x: Float32): Float32 {
    Float32(abs(Float16(x)))
}

func halfMath(x: Float32): Unit {
    let h = Float16(x)
    println(Float32(sin(h)))
    println(Float32(cos(h)))
    println(Float32(log(h)))
    println(Float32(log10(h)))
    println(Float32(log2(h)))
    println(Float32(exp(h)))
    println(Float32(exp2(h)))
    println(Float32(ceil(h)))
    println(Float32(floor(h)))
    println(Float32(trunc(h)))
}

// math on literal Float16 constants: whatever is computed at compile time
// in any compiler stage must agree with the run time results below
func halfConst(): Unit {
    println(Float32(sqrt(Float16(4.0))))
    println(Float32(abs(Float16(-2.5))))
    println(Float32(sin(Float16(0.0))))
    println(Float32(cos(Float16(0.0))))
    println(Float32(log(Float16(1.0))))
    println(Float32(log10(Float16(100.0))))
    println(Float32(log2(Float16(8.0))))
    println(Float32(exp(Float16(0.0))))
    println(Float32(exp2(Float16(-3.0))))
    println(Float32(ceil(Float16(-2.5))))
    println(Float32(floor(Float16(2.5))))
    println(Float32(trunc(Float16(-2.5))))
}

main(): Int64 {
    println(halfSqrt(9.0))
    println(halfSqrt(2.0))
    println(halfSqrt(0.000000059604644775390625))
    println(halfAbs(-0.0))
    println(halfAbs(-1.5))
    halfMath(2.25)
    halfMath(-0.5)
    halfConst()
    // subnormal and boundary values
    println(Float32(exp(Float16(0.000000059604644775390625))))
    println(Float32(log2(Float16(0.000000059604644775390625))))
    println(Float32(exp2(Float16(-14.0))))
    println(Float32(sqrt(Float16(65504.0))))
    println(Float32(log2(Float16(65504.0))))
    0
}
