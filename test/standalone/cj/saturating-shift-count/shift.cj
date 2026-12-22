@OverflowSaturating
public func shlU8(lhs: UInt8, count: Int64): UInt8 {
    lhs << count
}

@OverflowSaturating
public func shrU8(lhs: UInt8, count: Int64): UInt8 {
    lhs >> count
}

@OverflowSaturating
public func shlI8(lhs: Int8, count: Int64): Int8 {
    lhs << count
}

@OverflowSaturating
public func asrI8(lhs: Int8, count: Int64): Int8 {
    lhs >> count
}

@OverflowSaturating
public func shlU8ByU8(lhs: UInt8, count: UInt8): UInt8 {
    lhs << count
}

@OverflowSaturating
public func shlU8ByU32(lhs: UInt8, count: UInt32): UInt8 {
    lhs << count
}

@OverflowSaturating
public func shlU8ByU64(lhs: UInt8, count: UInt64): UInt8 {
    lhs << count
}

@OverflowSaturating
public func shlU16(lhs: UInt16, count: Int64): UInt16 {
    lhs << count
}

@OverflowSaturating
public func shlI16(lhs: Int16, count: Int64): Int16 {
    lhs << count
}

@OverflowSaturating
public func shlI32(lhs: Int32, count: Int64): Int32 {
    lhs << count
}

@OverflowSaturating
public func shlI64(lhs: Int64, count: Int64): Int64 {
    lhs << count
}

@OverflowSaturating
public func shlU64(lhs: UInt64, count: UInt64): UInt64 {
    lhs << count
}

@OverflowSaturating
public func shlImm(lhs: Int8): Int8 {
    lhs << 4i8
}

@OverflowSaturating
public func shlImmWide(lhs: Int64): Int64 {
    lhs << 3
}

@OverflowSaturating
public func localCatch(lhs: UInt8, count: Int64): Unit {
    try {
        println("localCatch=${lhs << count}")
    } catch (e: ArithmeticException) {
        println("localCatch=${e.message}")
    }
}

func tryShift(name: String, action: () -> Unit): Unit {
    try {
        action()
        println("${name}=no-throw")
    } catch (e: ArithmeticException) {
        println("${name}=${e.message}")
    }
}

main(): Int64 {
    println("shlU8(87,0)=${shlU8(87, 0)}")
    println("shlU8(87,7)=${shlU8(87, 7)}")
    println("shlU8(128,1)=${shlU8(128, 1)}")
    tryShift("shlU8(87,8)", { => shlU8(87, 8); () })
    tryShift("shlU8(87,-5)", { => shlU8(87, -5); () })
    println("shrU8(240,4)=${shrU8(240, 4)}")
    tryShift("shrU8(240,8)", { => shrU8(240, 8); () })
    tryShift("shrU8(240,-1)", { => shrU8(240, -1); () })
    println("shlI8(64,1)=${shlI8(64, 1)}")
    println("shlI8(-65,1)=${shlI8(-65, 1)}")
    println("shlI8(-65,7)=${shlI8(-65, 7)}")
    tryShift("shlI8(-65,8)", { => shlI8(-65, 8); () })
    tryShift("shlI8(-65,-1)", { => shlI8(-65, -1); () })
    println("asrI8(-16,2)=${asrI8(-16, 2)}")
    tryShift("asrI8(-16,8)", { => asrI8(-16, 8); () })
    println("shlU8ByU8(87,7)=${shlU8ByU8(87, 7)}")
    tryShift("shlU8ByU8(87,200)", { => shlU8ByU8(87, 200); () })
    tryShift("shlU8ByU32(87,3000000000)", { => shlU8ByU32(87, 3000000000); () })
    tryShift("shlU8ByU64(87,9223372036854775809)", { => shlU8ByU64(87, 9223372036854775809); () })
    println("shlU16(87,4)=${shlU16(87, 4)}")
    tryShift("shlU16(87,16)", { => shlU16(87, 16); () })
    tryShift("shlU16(87,-2)", { => shlU16(87, -2); () })
    println("shlI16(-1,1)=${shlI16(-1, 1)}")
    tryShift("shlI16(-1,16)", { => shlI16(-1, 16); () })
    println("shlI32(87,5)=${shlI32(87, 5)}")
    tryShift("shlI32(87,32)", { => shlI32(87, 32); () })
    tryShift("shlI32(87,-3)", { => shlI32(87, -3); () })
    println("shlI64(1,62)=${shlI64(1, 62)}")
    tryShift("shlI64(1,64)", { => shlI64(1, 64); () })
    tryShift("shlI64(1,-9)", { => shlI64(1, -9); () })
    println("shlU64(1,63)=${shlU64(1, 63)}")
    tryShift("shlU64(1,64)", { => shlU64(1, 64); () })
    tryShift("shlU64(1,UInt64.Max)", { => shlU64(1, UInt64.Max); () })
    println("shlImm(-65)=${shlImm(-65)}")
    println("shlImmWide(-1)=${shlImmWide(-1)}")
    localCatch(87, 4)
    localCatch(87, 18949)
    localCatch(87, -5)
    0
}
