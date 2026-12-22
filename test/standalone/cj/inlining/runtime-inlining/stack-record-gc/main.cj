class Root {
    let value: Int64

    init(value: Int64) {
        this.value = value
    }
}

struct Payload {
    let value: Int64
    let root: Root

    init(value: Int64, root: Root) {
        this.value = value
        this.root = root
    }
}

@OverflowWrapping
func readStackRecordAtGC(
    seed: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, record: Payload
): Int64 {
    var n = seed
    var count = 0
    while (n != 0) {
        count++
        n >>= 1
    }
    return record.value + record.root.value + count + a + b + c + d + e + f + g
}

@OverflowWrapping
func checkStackRecord(record: Payload, seed: Int64): Int64 {
    let actual = readStackRecordAtGC(seed, 1, 2, 3, 4, 5, 6, 7, record)
    return actual + record.value
}

@OverflowWrapping
func runIterations(n: Int64): Int64 {
    let record = Payload(23, Root(11))
    let expected = 23 + 11 + 31 + 28 + 23
    for (i in 0..n) {
        if (checkStackRecord(record, 0x40000000 + (i & 63)) != expected) {
            return 1
        }
    }
    return 0
}

main(): Int64 {
    if (runIterations(50000) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    if (runIterations(100000) != 0) { return 1 }
    println("OK")
    return 0
}
