struct Payload {
    let value: Int64
    let tag: Int64

    init(value: Int64, tag: Int64) {
        this.value = value
        this.tag = tag
    }
}

@OverflowWrapping
// The integer arguments force the record address into a stack argument slot.
func descend(
    depth: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, record: Payload
): Int64 {
    if (depth == 0) {
        return record.tag
    }
    let result = descend(depth - 1, a, b, c, d, e, f, g, record)
    // Keep the record address live across the recursive call that can grow the stack.
    return result + record.value + (a ^ b ^ c ^ d ^ e ^ f ^ g)
}

@OverflowWrapping
public func descendWithTail(
    depth: Int64, a: Int64, b: Int64, c: Int64, d: Int64, e: Int64, f: Int64, g: Int64, tail: Int64
): Int64 {
    if (depth == 0) {
        return 0
    }
    let child = descendWithTail(depth - 1, a, b, c, d, e, f, g, depth)
    // Load the incoming stack argument after the recursive call can move the stack.
    return child + tail + (a ^ b ^ c ^ d ^ e ^ f ^ g)
}

@OverflowWrapping
main(): Int64 {
    let depth = 16000
    let record = Payload(23, 11)
    println(descend(depth, 1, 2, 3, 4, 5, 6, 7, record) == record.tag + depth * record.value)

    let tailResult = spawn {
        descendWithTail(depth, 1, 2, 3, 4, 5, 6, 7, depth + 1)
    }
    println(tailResult.get() == depth * (depth + 3) / 2)
    return 0
}
