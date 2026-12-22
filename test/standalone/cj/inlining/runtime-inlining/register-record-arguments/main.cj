class Root {
    let value: Int64

    init(value: Int64) {
        this.value = value
    }
}

struct Payload {
    let root: Root
    let number: Int64

    init(root: Root, number: Int64) {
        this.root = root
        this.number = number
    }

    @OverflowWrapping
    func readReceiver(seed: Int64): Int64 {
        var n = seed
        var sum = 0
        while (n != 0) {
            sum += n & 1
            n >>= 1
        }
        return root.value ^ number ^ sum
    }
}

@OverflowWrapping
func readArgument(record: Payload, seed: Int64): Int64 {
    var n = seed
    var sum = 0
    while (n != 0) {
        sum += n & 1
        n >>= 1
    }
    return record.root.value ^ record.number ^ sum
}

func readLeaf(record: Payload): Int64 {
    return record.number
}

@OverflowThrowing
func readChecked(record: Payload, seed: Int64): Int64 {
    let number = record.number
    try {
        let next = seed + 1
        return number ^ record.root.value ^ next
    } catch (e: OverflowException) {
        return number ^ record.root.value
    }
}

func checkArguments(record: Payload, seed: Int64): Bool {
    let leaf = readLeaf(record)
    let argument = readArgument(record, seed)
    let receiver = record.readReceiver(seed)
    let checked = readChecked(record, seed)
    let overflow = readChecked(record, Int64.Max)
    return leaf == 23 && argument == receiver && argument == (11 ^ 23 ^ 2) &&
        checked == (11 ^ 23 ^ (seed + 1)) && overflow == (11 ^ 23)
}

func runIterations(n: Int64): Int64 {
    let record = Payload(Root(11), 23)
    for (i in 0..n) {
        let seed = if ((i & 1) == 0) { 0x40000001 } else { 0x80000001 }
        if (!checkArguments(record, seed)) {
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
