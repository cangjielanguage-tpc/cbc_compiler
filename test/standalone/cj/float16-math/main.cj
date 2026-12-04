import std.math.{abs, ceil, cos, exp, exp2, floor, log, log10, log2, logBase, round, sin, sqrt, trunc}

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

func halfLogBase(x: Float16, base: Float16): Unit {
    let result = log(x) / log(base)
    println(abs(Float32(result) - 3.0f32) < 0.01f32)
    println(abs(Float32(logBase(x, base)) - Float32(result)) < 0.01f32)
}

func halfRound(x: Float16, rounded: Float16, floored: Float16): Unit {
    println(round(x) == rounded && floor(x) == floored && Float32(abs(x)) == abs(Float32(x)))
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
    halfLogBase(8.0f16, 2.0f16)
    // std.math.round uses ties to even, including negative halfway values.
    halfRound(2.25f16, 2.0f16, 2.0f16)
    halfRound(2.5f16, 2.0f16, 2.0f16)
    halfRound(2.75f16, 3.0f16, 2.0f16)
    halfRound(3.5f16, 4.0f16, 3.0f16)
    halfRound(-2.25f16, -2.0f16, -3.0f16)
    halfRound(-2.5f16, -2.0f16, -3.0f16)
    halfRound(-2.75f16, -3.0f16, -3.0f16)
    halfRound(-3.5f16, -4.0f16, -4.0f16)
    halfRound(0.0f16, 0.0f16, 0.0f16)
    halfRound(-0.25f16, 0.0f16, -1.0f16)
    halfRound(10000.0f16, 10000.0f16, 10000.0f16)
    0
}
