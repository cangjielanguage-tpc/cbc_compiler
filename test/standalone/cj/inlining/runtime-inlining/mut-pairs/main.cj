import std.runtime.gc

struct Counter {
    public var value: Int64 = 0

    @OverflowWrapping
    public mut func advanceMutPair(seed: Int64): Int64 {
        var n = seed
        var count = 0
        while (n != 0) {
            count++
            n = n >> 1
        }
        value += count
        return value
    }
}

class Owner {
    public var counter: Counter = Counter()
}

func checkMutPair(owner: Owner, seed: Int64): Int64 {
    return owner.counter.advanceMutPair(seed)
}

func runIterations(n: Int64, owner: Owner, initial: Int64): Int64 {
    var expected = initial
    for (i in 0..n) {
        expected += 31
        if (checkMutPair(owner, 0x40000000 + (i & 63)) != expected) {
            return 1
        }
    }

    return 0
}

main(): Int64 {
    let owner = Owner()
    let warmup: Int64 = 50000
    let iterations: Int64 = 100000
    if (runIterations(warmup, owner, 0) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    let collector = spawn {
        for (_ in 0..16) {
            gc(heavy: true)
            sleep(Duration.millisecond * 5)
        }
        0
    }
    let result = runIterations(iterations, owner, warmup * 31)
    collector.get()
    if (result != 0 || owner.counter.value != (warmup + iterations) * 31) {
        return 1
    }
    println("OK")
    return 0
}
