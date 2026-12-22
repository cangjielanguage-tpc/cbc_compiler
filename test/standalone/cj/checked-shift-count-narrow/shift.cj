@OverflowThrowing
public func shlU8(lhs: UInt8, count: Int16): UInt8 {
    lhs << count
}

@OverflowThrowing
public func shlU8ByU8(lhs: UInt8, count: UInt8): UInt8 {
    lhs << count
}

@OverflowThrowing
public func shlU8ByU32(lhs: UInt8, count: UInt32): UInt8 {
    lhs << count
}

@OverflowThrowing
public func shlU8ByI64(lhs: UInt8, count: Int64): UInt8 {
    lhs << count
}

@OverflowThrowing
public func shlI8(lhs: Int8, count: Int32): Int8 {
    lhs << count
}

@OverflowThrowing
public func shlU16(lhs: UInt16, count: Int32): UInt16 {
    lhs << count
}

@OverflowThrowing
public func shlI32(lhs: Int32, count: Int64): Int32 {
    lhs << count
}

@OverflowThrowing
public func asrI8(lhs: Int8, count: Int16): Int8 {
    lhs >> count
}

@OverflowThrowing
public func shlImm(lhs: UInt8): UInt8 {
    lhs << 4u8
}

@OverflowThrowing
public func signedLeft(x: Int8): Int8 { x << 1i64 }

@OverflowThrowing
public func signedZero(x: Int8): Int8 { x << 0i64 }

@OverflowThrowing
public func unsignedZero(x: UInt8): UInt8 { x >> 0i64 }

@OverflowThrowing
public func unused(x: Int8, count: Int64): Unit { x << count; () }

@OverflowThrowing
public func shlU64(lhs: UInt64, count: UInt64): UInt64 {
    lhs << count
}

@OverflowThrowing
public func asrI64(lhs: Int64, count: Int64): Int64 {
    lhs >> count
}

@OverflowThrowing
public func lsrU16(lhs: UInt16, count: UInt8): UInt16 {
    lhs >> count
}

@OverflowThrowing
public func localCatch(lhs: UInt8, count: Int64): Unit {
    try {
        println("localCatch=${lhs << count}")
    } catch (e: ArithmeticException) {
        println("localCatch=${e.message}")
    }
}

@OverflowThrowing
public func twoShifts(lhs: UInt8, count: Int16): UInt8 {
    (lhs << count) >> count
}

@OverflowThrowing
public func shiftLoop(lhs: UInt8, count: Int16): UInt8 {
    var result = lhs
    for (_ in 0..3) {
        result = result >> count
    }
    result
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
    println("shlU8(87,7)=${shlU8(87, 7)}")
    tryShift("shlU8(87,8)", { => shlU8(87, 8); () })
    tryShift("shlU8(87,-5)", { => shlU8(87, -5); () })
    tryShift("shlU8ByU8(87,200)", { => shlU8ByU8(87, 200); () })
    tryShift("shlU8ByU32(87,UInt32.Max)", { => shlU8ByU32(87, UInt32.Max); () })
    tryShift("shlU8ByU32(87,3000000000)", { => shlU8ByU32(87, 3000000000); () })
    tryShift("shlU8ByI64(87,4294967303)", { => shlU8ByI64(87, 4294967303); () })
    println("shlI8(12,2)=${shlI8(12, 2)}")
    tryShift("shlI8(12,8)", { => shlI8(12, 8); () })
    tryShift("shlI8(12,-1)", { => shlI8(12, -1); () })
    println("shlU16(87,4)=${shlU16(87, 4)}")
    tryShift("shlU16(87,16)", { => shlU16(87, 16); () })
    tryShift("shlU16(87,65540)", { => shlU16(87, 65540); () })
    println("shlI32(87,5)=${shlI32(87, 5)}")
    tryShift("shlI32(87,32)", { => shlI32(87, 32); () })
    println("asrI8(-16,2)=${asrI8(-16, 2)}")
    tryShift("asrI8(-16,8)", { => asrI8(-16, 8); () })
    tryShift("asrI8(-16,-2)", { => asrI8(-16, -2); () })
    println("shlImm(87)=${shlImm(87)}")
    println("signedLeft(87)=${signedLeft(87)}")
    println("signedZero(-16)=${signedZero(-16)}")
    println("unsignedZero(240)=${unsignedZero(240)}")
    tryShift("unused valid", { => unused(87, 7) })
    tryShift("unused negative", { => unused(87, -1) })
    tryShift("unused oversized", { => unused(87, 4294967303) })
    tryShift("shlU8(87,260)", { => shlU8(87, 260); () })
    println("shlU64(1,63)=${shlU64(1, 63)}")
    tryShift("shlU64(1,64)", { => shlU64(1, 64); () })
    tryShift("shlU64(1,UInt64.Max)", { => shlU64(1, UInt64.Max); () })
    println("asrI64(-16,2)=${asrI64(-16, 2)}")
    tryShift("asrI64(-16,64)", { => asrI64(-16, 64); () })
    tryShift("asrI64(-16,Int64.Min)", { => asrI64(-16, Int64.Min); () })
    println("lsrU16(65535,15)=${lsrU16(65535, 15)}")
    tryShift("lsrU16(65535,16)", { => lsrU16(65535, 16); () })
    tryShift("lsrU16(65535,200)", { => lsrU16(65535, 200); () })
    localCatch(87, 4)
    localCatch(87, 18949)
    localCatch(87, -5)
    println("twoShifts(87,1)=${twoShifts(87, 1)}")
    tryShift("twoShifts(87,18949)", { => twoShifts(87, 18949); () })
    println("shiftLoop(240,1)=${shiftLoop(240, 1)}")
    tryShift("shiftLoop(240,18949)", { => shiftLoop(240, 18949); () })
    0
}
