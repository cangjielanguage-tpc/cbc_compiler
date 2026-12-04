interface Snapshot<T> {
    func snapshot(): Array<T> {
        // The extension implementation must win over this fallback.
        return []
    }
}

struct Values<T> {
    let elements: Array<T>

    public init(elements: Array<T>) {
        this.elements = elements
    }
}

extend<T> Values<T> <: Snapshot<T> {
    public func snapshot(): Array<T> {
        return elements.clone()
    }
}

func check<T>(values: Snapshot<T>): Int64 {
    return values.snapshot().size
}

main() {
    let values = Values<Int64>([10, 20, 30])
    println(values.snapshot().size)
    println(check<Int64>(values))

    // Exception metadata also instantiates the Array<StackTraceElement>
    // extension paths that originally exposed the default/override collision.
    let frames: Array<StackTraceElement> = []
    let collection: Collection<StackTraceElement> = frames
    println(collection.toArray().size)
    0
}
