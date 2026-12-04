import std.math.*

// Keep inputs opaque so O2 also exercises runtime math operations.
foreign func opaqueFloat(value: Float32): Float32

func close(actual: Float32, expected: Float32): Bool {
    abs(actual - expected) < 0.00001f32
}

func check(value: Float32): Bool {
    let x = unsafe { opaqueFloat(value) }
    return close(logBase(x, 2.0f32), 3.0f32) &&
        close(log10(x), 0.90309f32) && close(log2(x), 3.0f32) &&
        close(exp(x), 2980.958f32) && close(exp2(x), 256.0f32) &&
        ceil(x + 0.25f32) == 9.0f32 && floor(x + 0.25f32) == 8.0f32 &&
        trunc(-x - 0.25f32) == -8.0f32 &&
        close(sin(x), 0.98935825f32) && close(cos(x), -0.14550003f32) &&
        pow(x, Int32(-1)) == 0.125f32 && pow(x, 2.0f32) == 64.0f32
}

main(): Int64 {
    println(check(8.0f32))
    let zero = unsafe { opaqueFloat(0.0f32) }
    let negative = unsafe { opaqueFloat(-1.0f32) }
    println(log2(zero) == -Float32.Inf && log2(negative).isNaN())
    0
}
