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

main(): Int64 {
    println(halfSqrt(9.0))
    println(halfSqrt(2.0))
    println(halfSqrt(0.000000059604644775390625))
    println(halfAbs(-0.0))
    println(halfAbs(-1.5))
    halfMath(2.25)
    halfMath(-0.5)
    0
}
