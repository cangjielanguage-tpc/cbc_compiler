@OverflowWrapping
func makeAdder(base: Int64): (Int64) -> Int64 {
    return {x: Int64 => base + x}
}

@OverflowWrapping
func literalArray(seed: Int64, data: Array<Int64>): Int64 {
    let a: Array<Int64> = [seed, seed + 1, seed + 2]
    return a[seed & 1] + data.size
}

@OverflowWrapping
main(): Int64 {
    let fixed = makeAdder(4)
    let data: Array<Int64> = [1, 2, 3]
    for (i in 0..750000) {
        let add = makeAdder(i)
        if (add(17) != i + 17 || fixed(17) != 21 || literalArray(i, data) != i + (i & 1) + 3) {
            return 1
        }
    }
    println("OK")
    return 0
}
