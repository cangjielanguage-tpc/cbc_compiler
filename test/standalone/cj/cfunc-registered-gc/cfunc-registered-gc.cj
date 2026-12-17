import aot.*

foreign func callGcCallback(callback: CFunc<(Int64) -> Int64>, seed: Int64): Int64

class Box {
    var value: Int64

    init(value: Int64) {
        this.value = value
    }
}

var garbage: Array<Int64> = [0]

@C
public func gcCallback(seed: Int64): Int64 {
    let first = Box(seed + 1)
    let second = Box(seed + 2)
    let values = Array<Int64>(128, repeat: seed + 3)
    let result = allocateGarbage(seed)
    return result + first.value + second.value + values[0] + values[127]
}

func allocateGarbage(seed: Int64): Int64 {
    let first = Box(seed + 4)
    let second = Box(seed + 5)
    let values = Array<Int64>(128, repeat: seed + 6)
    var i: Int64 = 0
    while (i < 10000) {
        garbage = Array<Int64>(2048, repeat: i)
        i += 1
    }
    return first.value + second.value + values[0] + values[127]
}

func callForeign(seed: Int64): Int64 {
    let first = Box(seed + 7)
    let second = Box(seed + 8)
    let values = Array<Int64>(128, repeat: seed + 9)
    let result = unsafe { callGcCallback(gcCallback, seed) }
    return result + first.value + second.value + values[0] + values[127]
}

main(): Int64 {
    startGarbageGenerator()
    let root = Box(12345)
    let values = Array<Int64>(128, repeat: 67890)
    let result = callForeign(42)
    if (result != 567 || root.value != 12345 ||
        values[0] != 67890 || values[127] != 67890) {
        println("GC callback failed: ${result}")
        return 1
    }
    println("GC callback passed")
    return 0
}
