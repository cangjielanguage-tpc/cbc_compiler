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
  0
}
