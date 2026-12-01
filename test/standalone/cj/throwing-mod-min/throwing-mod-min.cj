// Regression: a throwing signed mod must raise OverflowException for the
// only overflowing case `min % -1`. User-level try-mod keeps the cjc
// semantics (`min % -1 == 0`, only a zero divisor throws), while the
// checked-mod Arith bridge (whose pure mod binaries are lowered via the
// checked division identity) must report the overflow.
import std.overflow.*

// runtime-valued operands: cjc constant-folds literal `x % 0` into a
// compile-time error, the tests need the runtime checks instead
var gZero: Int64 = 0
var gMinusOne: Int64 = -1

main(): Int64 {
    let zero = gZero
    let minusOne = gMinusOne
    // user-level try-mod: min % -1 == 0, no exception (cjc semantics)
    try {
        println("try mod ${Int64.Min % minusOne}")
    } catch (e: Exception) {
        println("try mod threw ${e.message}")
    }
    // zero divisor still throws ArithmeticException
    try {
        Int64.Min % zero
        println("try mod0 fail")
    } catch (e: ArithmeticException) {
        println("try mod0 pass")
    }
    // user-level throwingMod intrinsic: min % -1 == 0, no exception
    println("throwing mod ${Int64.Min.throwingMod(minusOne)}")
    // checked mod via the Arith bridge: min % -1 overflows
    match (Int64.Min.checkedMod(minusOne)) {
        case Some(v) => println("chk mod i64 Some(${v})")
        case None => println("chk mod i64 None")
    }
    match (Int8.Min.checkedMod(-1)) {
        case Some(v) => println("chk mod i8 Some(${v})")
        case None => println("chk mod i8 None")
    }
    // non-overflowing mod stays Some(...)
    println("chk mod i64 ${Int64(7).checkedMod(3)}")
    0
}
