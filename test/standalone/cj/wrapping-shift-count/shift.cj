@OverflowWrapping
public func left(x: UInt8, n: Int64): UInt8 { x << n }

@OverflowWrapping
public func right(x: UInt8, n: Int64): UInt8 { x >> n }

@OverflowWrapping
public func signedRight(x: Int8, n: Int64): Int8 { x >> n }

@OverflowWrapping
public func unsignedCount(x: UInt8, n: UInt8): UInt8 { x << n }

@OverflowWrapping
public func wideLeft(x: UInt64, n: UInt64): UInt64 { x << n }

@OverflowWrapping
public func shortCount(x: UInt16, n: Int16): UInt16 { x << n }

@OverflowWrapping
public func localCatch(x: UInt8, n: Int64): Unit {
    try {
        println("localCatch=${x << n}")
    } catch (e: ArithmeticException) {
        println("localCatch=${e.message}")
    }
}

@OverflowWrapping
public func immediate(x: UInt8): UInt8 { x << 7u8 }

func probe(name: String, action: () -> Unit): Unit {
    print("${name}: ")
    try {
        action()
    } catch (e: ArithmeticException) {
        println(e.message)
    }
}

main(): Int64 {
    for (n in [0i64, 7i64, 8i64, 32i64, 18949i64, 4294967303i64, -1i64, -256i64]) {
        probe("left ${n}", { => println(left(87, n)) })
        probe("right ${n}", { => println(right(240, n)) })
        probe("signedRight ${n}", { => println(signedRight(-16, n)) })
    }
    probe("unsignedCount 127", { => println(unsignedCount(87, 127)) })
    probe("unsignedCount 128", { => println(unsignedCount(87, 128)) })
    probe("unsignedCount 200", { => println(unsignedCount(87, 200)) })
    probe("wideLeft 63", { => println(wideLeft(1, 63)) })
    probe("wideLeft 64", { => println(wideLeft(1, 64)) })
    probe("wideLeft max", { => println(wideLeft(1, UInt64.Max)) })
    probe("shortCount 15", { => println(shortCount(1, 15)) })
    probe("shortCount 16", { => println(shortCount(1, 16)) })
    probe("shortCount -1", { => println(shortCount(1, -1)) })
    localCatch(87, 7)
    localCatch(87, 18949)
    localCatch(87, -1)
    println("immediate=${immediate(87)}")
    0
}
