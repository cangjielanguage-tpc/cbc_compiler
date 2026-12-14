func halfAdd(x: Float32): Float32 {
    let offset: Float16 = 0.5
    Float32(Float16(x) + offset)
}

func roundTrip(x: Float32): Float32 {
    Float32(Float16(x))
}

main(): Int64 {
    println(roundTrip(2049.0))
    println(roundTrip(-0.0))
    println(halfAdd(-1.5))
    0
}
