var halfGlobal: Float16 = Float16(1.5)

class HalfFields {
    var value: Float16 = Float16(-0.5)
    var neighbor: Float16 = Float16(17.5)
}

func storeHalf(object: HalfFields, value: Float16): Unit {
    object.value = value
    halfGlobal = value
}

func readField(object: HalfFields): Float16 { object.value }
func readGlobal(): Float16 { halfGlobal }

func fromSigned(value: Int16): Float16 { Float16(value) }
func fromUnsigned(value: UInt16): Float16 { Float16(value) }

@OverflowThrowing
func toSigned(value: Float16): Int16 { Int16(value) }

func toUnsigned(value: Float16): UInt16 { UInt16(value) }
func fromWideUnsigned(value: UInt64): Float16 { Float16(value) }
func toWideUnsigned(value: Float16): UInt64 { UInt64(value) }
func fromDouble(value: Float64): Float16 { Float16(value) }

@OverflowWrapping
func wrappingSigned(value: Float16): Int16 { Int16(value) }

@OverflowWrapping
func wrappingUnsigned(value: Float16): UInt16 { UInt16(value) }

func addAndNegate(left: Float16, right: Float16): Float16 { -(left + right) }
func lessThan(left: Float16, right: Float16): Bool { left < right }

func checkDoubleCast(value: Float64, expected: UInt16): Bool { fromDouble(value).toBits() == expected }

func checkDoubleRounding(): Unit {
    let cases: Array<(Float64, UInt16)> = [
        (1.0004882812500002, 0x3c01),
        (1.0014648437499998, 0x3c01),
        (1.00048828125, 0x3c00),
        (1.00146484375, 0x3c02),
        (65519.99999999999, 0x7bff),
        (65520.0, 0x7c00),
        (2.980232238769532e-8, 0x0001),
        (2.98023223876953125e-8, 0x0000),
        (0.0, 0x0000),
    ]
    for ((value, bits) in cases) {
        println(checkDoubleCast(value, bits))
        println(checkDoubleCast(-value, bits | 0x8000))
    }
}

main() {
    let object = HalfFields()
    println(Int64(Float64(readField(object)) * 2.0))
    println(Int64(Float64(readGlobal()) * 2.0))
    storeHalf(object, fromSigned(-2049))
    println(toSigned(readField(object)))
    println(toSigned(readGlobal()))
    println(Int64(Float64(object.neighbor) * 2.0))
    println(toUnsigned(fromUnsigned(2049)))
    println(toWideUnsigned(fromWideUnsigned(2049)))
    println(fromDouble(1.75) > Float16(1.0))
    try {
        println(toSigned(Float16(32768.0)))
    } catch (e: OverflowException) {
        println("overflow")
    }
    println(wrappingSigned(Float16(32768.0)))
    println(wrappingUnsigned(Float16(-1.5)))
    println(wrappingUnsigned(Float16.Inf))
    println(wrappingSigned(Float16.NaN))
    println(Int64(Float64(addAndNegate(readField(object), object.neighbor)) * 2.0))
    println(lessThan(readField(object), object.neighbor))
    println(lessThan(Float16.NaN, object.neighbor))
    checkDoubleRounding()
}
