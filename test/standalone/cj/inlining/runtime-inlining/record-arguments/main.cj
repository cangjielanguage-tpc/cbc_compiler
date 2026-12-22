class Root {
    let value: Int64

    init(value: Int64) {
        this.value = value
    }
}

struct Payload {
    let number: Int64
    let root: Root

    init(number: Int64, root: Root) {
        this.number = number
        this.root = root
    }
}

@OverflowThrowing
func readRecord(
    seed: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, record: Payload
): Int64 {
    let number = record.number
    try {
        let next = seed + 1
        return number ^ record.root.value ^ next ^ a ^ b ^ c ^ d ^ e ^ f ^ g
    } catch (e: OverflowException) {
        return number ^ record.root.value
    }
}

@OverflowWrapping
func checkRecord(seed: Int64, root: Root): Bool {
    let record = Payload(seed & 63, root)
    let actual = readRecord(seed, 1, 2, 3, 4, 5, 6, 7, record)
    let base = record.number ^ root.value
    let expected = if (seed == Int64.Max) { base } else { base ^ (seed + 1) }
    return actual == expected
}

@OverflowWrapping
func runIterations(n: Int64, warmup: Bool): Int64 {
    let root = Root(11)
    for (i in 0..n) {
        let seed = if (warmup || (i & 1) == 0) { i } else { Int64.Max }
        if (!checkRecord(seed, root)) {
            return 1
        }
    }
    return 0
}

main(): Int64 {
    if (runIterations(50000, true) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    if (runIterations(750000, false) != 0) { return 1 }
    println("OK")
    return 0
}
