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

main(): Int64 {
    let owner = Owner()
    var expected = 0
    for (i in 0..100000) {
        expected += 31
        if (checkMutPair(owner, 0x40000000 + (i & 63)) != expected) {
            return 1
        }
    }

    let collector = spawn {
        for (_ in 0..16) {
            gc(heavy: true)
            sleep(Duration.millisecond * 5)
        }
        0
    }
    for (i in 0..100000) {
        expected += 31
        if (checkMutPair(owner, 0x40000000 + (i & 63)) != expected) {
            return 1
        }
    }
    collector.get()
    if (owner.counter.value != expected) {
        return 1
    }
    println("OK")
    return 0
}
