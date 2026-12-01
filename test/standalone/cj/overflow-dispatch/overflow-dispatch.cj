// Regression: interface dispatch of spelled overflow operators on boxed
// builtins must resolve the vtable entry by its own overflow-strategy
// spelling (`~`, `&`, `%`), not by whichever alias was bound last.
// All `checked*` ops go through the cbcengine-helper Arith bridge, whose
// `try` blocks make the operator calls throwing; a misresolved slot
// dispatches to the saturating implementation and reports no overflow.
import std.overflow.*

main(): Int64 {
    // add: Int64.Max + 1 and Int8.Max + 1 overflow
    match (Int64.Max.checkedAdd(1)) {
        case Some(v) => println("chk add i64 Some(${v})")
        case None => println("chk add i64 None")
    }
    match (Int8.Max.checkedAdd(1)) {
        case Some(v) => println("chk add i8 Some(${v})")
        case None => println("chk add i8 None")
    }
    // sub: Int64.Min - 1 overflows
    match (Int64.Min.checkedSub(1)) {
        case Some(v) => println("chk sub i64 Some(${v})")
        case None => println("chk sub i64 None")
    }
    // mul: Int64.Min * -1 overflows
    match (Int64.Min.checkedMul(-1)) {
        case Some(v) => println("chk mul i64 Some(${v})")
        case None => println("chk mul i64 None")
    }
    // inc/dec/neg unary ops dispatch through the same vtable slots
    match (Int64.Max.checkedInc()) {
        case Some(v) => println("chk inc i64 Some(${v})")
        case None => println("chk inc i64 None")
    }
    match (Int64.Min.checkedDec()) {
        case Some(v) => println("chk dec i64 Some(${v})")
        case None => println("chk dec i64 None")
    }
    match (Int64.Min.checkedNeg()) {
        case Some(v) => println("chk neg i64 Some(${v})")
        case None => println("chk neg i64 None")
    }
    // non-overflowing calls stay Some(...)
    println("chk add i64 ${Int64(7).checkedAdd(20)}")
    println("chk sub i8 ${Int8(10).checkedSub(3)}")
    0
}
