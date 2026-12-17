import std.sync.AtomicInt64

func checkedPow1(): Unit {
    var a = 1
    a = 1 ** UInt64(a)
}

@OverflowThrowing
func checkedPow2(seed: AtomicInt64): Unit {
    let v0 = seed.load()
    let v1 = seed.load()
    let v2 = seed.load()
    let v3 = seed.load()
    let v4 = seed.load()
    let v5 = seed.load()
    let v6 = seed.load()
    let v7 = seed.load()
    println(v0 ** UInt64(v7))
    println(v1)
    println(v2)
    println(v3)
    println(v4)
    println(v5)
    println(v6)
}

@OverflowSaturating
func saturatingDiv(seed: AtomicInt64): Unit {
    let v0 = seed.load()
    let v1 = seed.load()
    let v2 = seed.load()
    let v3 = seed.load()
    let v4 = seed.load()
    let v5 = seed.load()
    let v6 = seed.load()
    let v7 = seed.load()
    println(v0 / v7)
    println(v1)
    println(v2)
    println(v3)
    println(v4)
    println(v5)
    println(v6)
}

@OverflowSaturating
func saturatingSub(seed: AtomicInt64): Unit {
    let v0 = seed.load()
    let v1 = seed.load()
    let v2 = seed.load()
    let v3 = seed.load()
    let v4 = seed.load()
    let v5 = seed.load()
    let v6 = seed.load()
    let v7 = seed.load()
    println(v0 - v7)
    println(v1)
    println(v2)
    println(v3)
    println(v4)
    println(v5)
    println(v6)
}

@OverflowSaturating
func saturatingMod(seed: AtomicInt64): Unit {
    let v0 = seed.load()
    let v1 = seed.load()
    let v2 = seed.load()
    let v3 = seed.load()
    let v4 = seed.load()
    let v5 = seed.load()
    let v6 = seed.load()
    let v7 = seed.load()
    println(v0 % v7)
    println(v1)
    println(v2)
    println(v3)
    println(v4)
    println(v5)
    println(v6)
}

@OverflowSaturating
func saturatingPow(seed: AtomicInt64): Unit {
    let v0 = seed.load()
    let v1 = seed.load()
    let v2 = seed.load()
    let v3 = seed.load()
    let v4 = seed.load()
    let v5 = seed.load()
    let v6 = seed.load()
    let v7 = seed.load()
    println(v0 ** UInt64(v7))
    println(v1)
    println(v2)
    println(v3)
    println(v4)
    println(v5)
    println(v6)
}

@OverflowSaturating
func saturatingDivLiveDivisor(dividend: Int64, divisor: Int64): Unit {
    println(dividend / divisor)
    println(divisor)
}

@OverflowWrapping
func wrappingDivRem(dividend: Int64, divisor: Int64): Unit {
    println(dividend / divisor)
    println(dividend % divisor)
    println(dividend / 5)
    println(dividend % 5)
    println(dividend)
}

@OverflowThrowing
func checkedDivSub(dividend: Int64, divisor: Int64): Unit {
    println(dividend / divisor)
    println(dividend - divisor)
    println(dividend)
}

func floatingDivSub(left: Float64, right: Float64): Unit {
    println(Int64(left / right))
    println(Int64(left - right))
    println(Int64(left))
}

main(): Int64 {
    checkedPow1()
    checkedPow2(AtomicInt64(3))
    saturatingDiv(AtomicInt64(17))
    saturatingSub(AtomicInt64(3))
    saturatingMod(AtomicInt64(3))
    saturatingPow(AtomicInt64(3))

    let divisor = AtomicInt64(7).load()
    saturatingDivLiveDivisor(AtomicInt64(42).load(), divisor)
    let dividend = AtomicInt64(43).load()
    wrappingDivRem(dividend, divisor)
    checkedDivSub(dividend, divisor)
    floatingDivSub(Float64(dividend), Float64(divisor))
    return 0
}
