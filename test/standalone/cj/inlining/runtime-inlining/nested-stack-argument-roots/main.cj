import std.runtime.gc

class Root {
    let value: Int64
    init(value: Int64) { this.value = value }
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
func grow(depth: Int64): Int64 {
    if (depth == 0) {
        return 0
    }
    return grow(depth - 1) + (depth & 1)
}

// Virtual dispatch keeps a real call with outgoing roots in scratch.
open class Leaf {
    @OverflowWrapping
    public open func realStackLeaf(
        depth: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64,
        innerRef: Root, innerRec: Payload, tail: Int64
    ): Int64 {
        var count: Int64 = 0
        if (depth > 0) {
            gc(heavy: true)
            count = grow(depth)
            gc(heavy: true)
        }
        return count + innerRef.value + innerRec.value + innerRec.root.value + a + b + c + d + e + f + g + tail
    }
}

let leaf = Leaf()

@OverflowWrapping
func nestedStackChild(
    depth: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64,
    childRef: Root, childRec: Payload, tail: Int64
): Int64 {
    let result = leaf.realStackLeaf(depth, a, b, c, d, e, f, g, Root(71), Payload(73, Root(79)), 83)
    return result + childRef.value + childRec.value + childRec.root.value + tail
}

@OverflowWrapping
func nestedStackMiddle(
    depth: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64,
    outerRef: Root, outerRec: Payload, innerRef: Root, innerRec: Payload, tail: Int64
): Int64 {
    let child = nestedStackChild(depth, a, b, c, d, e, f, g, innerRef, innerRec, 89)
    return child + outerRef.value + outerRec.value + outerRec.root.value + tail
}

@OverflowWrapping
func nestedStackCaller(depth: Int64): Int64 {
    let outerRef = Root(11)
    let outerRec = Payload(23, Root(37))
    let innerRef = Root(41)
    let innerRec = Payload(53, Root(67))
    return nestedStackMiddle(depth, 1, 2, 3, 4, 5, 6, 7, outerRef, outerRec, innerRef, innerRec, 97)
}

@OverflowWrapping
func runIterations(n: Int64, expected: Int64): Int64 {
    for (_ in 0..n) {
        if (nestedStackCaller(0) != expected) {
            return 1
        }
    }
    return 0
}

@OverflowWrapping
main(): Int64 {
    let expected: Int64 = 11 + 23 + 37 + 41 + 53 + 67 + 28 + 71 + 73 + 79 + 83 + 89 + 97
    if (runIterations(50000, expected) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    if (runIterations(100000, expected) != 0) { return 1 }
    // A fresh fiber grows its stack while all three argument areas are live.
    let task = spawn { nestedStackCaller(16000) }
    if (task.get() != expected + 8000) {
        return 2
    }
    println("OK")
    return 0
}
