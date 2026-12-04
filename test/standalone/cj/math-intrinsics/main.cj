import std.math.*

func check64(x: Float64, n: Int64): Unit {
  println("log_10 (${x}) = ${log10(x)}")
  println("log_2 (${x}) = ${log2(x)}")
  println("exp (${x}) = ${exp(x)}")
  println("exp_2 (${x}) = ${exp2(x)}")
  println("trunc (${x}) = ${trunc(x)}")
  println("pow (${x}, ${n}) = ${pow(x, n)}")
}

func check32(x: Float32, n: Int32): Unit {
  println("sin (${x}) = ${sin(x)}")
  println("cos (${x}) = ${cos(x)}")
  println("log (${x}) = ${log(x)}")
  println("log_10 (${x}) = ${log10(x)}")
  println("log_2 (${x}) = ${log2(x)}")
  println("exp (${x}) = ${exp(x)}")
  println("exp_2 (${x}) = ${exp2(x)}")
  println("ceil (${x}) = ${ceil(x)}")
  println("floor (${x}) = ${floor(x)}")
  println("trunc (${x}) = ${trunc(x)}")
  println("abs (${x}) = ${abs(x)}")
  println("pow (${x}, ${n}) = ${pow(x, n)}")
  println("pow (${x}, 0.5) = ${pow(x, 0.5)}")
}

func check32sqrt(x: Float32): Unit {
  println("sqrt (${x}) = ${sqrt(x)}")
}

func check64abs(x: Float64): Unit {
  println("abs (${x}) = ${abs(x)}")
}

func check32abs(x: Float32): Unit {
  println("abs (${x}) = ${abs(x)}")
}

func check32powi(base: Float32, exponent: Int32): Unit {
  println("Float32 pow (${base}, ${exponent}) = ${pow(base, exponent)}")
}

func check64pow(base: Float64, exponent: Float64): Unit {
  println("Float64 pow (${base}, ${exponent}) = ${pow(base, exponent)}")
}

func check64Extra(x: Float64): Unit {
  let tolerance = 0.000000000001
  println(abs(sqrt(x) - 1.5) < tolerance)
  println(abs(sin(x) - 0.778073196887921) < tolerance)
  println(abs(cos(x) + 0.628173622722739) < tolerance)
  println(abs(log(x) - 0.810930216216329) < tolerance)
  println(ceil(x) == 3.0 && ceil(-x) == -2.0)
  println(floor(x) == 2.0 && floor(-x) == -3.0)
}

func checkLog32(x: Float32, base: Float32): Unit {
  let result = log(x) / log(base)
  println(abs(result - 3.0f32) < 0.00001f32)
  println(abs(logBase(x, base) - result) < 0.00001f32)
}

func checkLog64(x: Float64, base: Float64): Unit {
  let result = log(x) / log(base)
  println(abs(result - 3.0) < 0.000000000001)
  println(abs(logBase(x, base) - result) < 0.000000000001)
}

func close(actual: Float32, expected: Float32): Bool {
  abs(actual - expected) < 0.00001f32
}

func checkMath32(x: Float32): Bool {
  return close(logBase(x, 2.0f32), 3.0f32) &&
    close(log10(x), 0.90309f32) && close(log2(x), 3.0f32) &&
    close(exp(x), 2980.958f32) && close(exp2(x), 256.0f32) &&
    ceil(x + 0.25f32) == 9.0f32 && floor(x + 0.25f32) == 8.0f32 &&
    trunc(-x - 0.25f32) == -8.0f32 &&
    close(sin(x), 0.98935825f32) && close(cos(x), -0.14550003f32) &&
    pow(x, Int32(-1)) == 0.125f32 && pow(x, 2.0f32) == 64.0f32
}

func checkRound(x: Float64, rounded: Float64, floored: Float64): Unit {
  let x32 = Float32(x)
  println(round(x32) == Float32(rounded) && floor(x32) == Float32(floored))
  println(round(x) == rounded && floor(x) == floored)
}

main(): Int64 {
  check64(100.0, 10)
  check64(2.0, -2)
  check64(0.0, 5)
  check64(-2.0, 3)
  check64(1.0e300, 2)
  check64(0.5, 0)
  check32(2.25, 3)
  check32sqrt(2.25)
  check32(0.5, 0)
  check32sqrt(0.5)
  check32(-1.5, 4)
  check32powi(-2.0, -3)
  check32powi(2.0, -2)
  check32powi(2.0, 0)
  check32powi(-2.0, 3)
  check64pow(9.0, 0.5)
  check64abs(-0.0)
  check32abs(-0.0)
  check64Extra(2.25)
  checkLog32(8.0f32, 2.0f32)
  checkLog64(8.0, 2.0)
  println(checkMath32(8.0f32))
  let zero = 0.0f32
  let negative = -1.0f32
  println(log2(zero) == -Float32.Inf && log2(negative).isNaN())
  // std.math.round uses ties to even, including negative halfway values.
  checkRound(2.25, 2.0, 2.0)
  checkRound(2.5, 2.0, 2.0)
  checkRound(2.75, 3.0, 2.0)
  checkRound(3.5, 4.0, 3.0)
  checkRound(-2.25, -2.0, -3.0)
  checkRound(-2.5, -2.0, -3.0)
  checkRound(-2.75, -3.0, -3.0)
  checkRound(-3.5, -4.0, -4.0)
  checkRound(0.0, 0.0, 0.0)
  checkRound(-0.25, 0.0, -1.0)
  checkRound(10000.0, 10000.0, 10000.0)
  0
}
