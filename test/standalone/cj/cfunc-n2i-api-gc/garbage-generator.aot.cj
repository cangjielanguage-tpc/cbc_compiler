package aot

import std.sync.SyncCounter

var garbage: Array<Int64> = [0]

public func startGarbageGenerator(): Int64 {
    let counter = SyncCounter(1)
    spawn { =>
        counter.dec()
        while (true) {
            garbage = Array<Int64>(2048, repeat: 0)
        }
    }
    counter.waitUntilZero()
    return 0
}
