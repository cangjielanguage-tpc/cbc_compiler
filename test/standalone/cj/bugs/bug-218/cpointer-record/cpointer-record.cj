struct PointerBox<T> where T <: CType {
    PointerBox(let value: CPointer<T>) {}
}

interface PointerSource<T> where T <: CType {
    func get(): PointerBox<T>
}

class DoubleSource <: PointerSource<Float64> {
    public func get(): PointerBox<Float64> { PointerBox(CPointer<Float64>()) }
}

func read(src: PointerSource<Float64>): UIntNative {
    src.get().value.toUIntNative()
}

main() {
    let src = DoubleSource()
    println(src.get().value.toUIntNative())
    println(read(src))
    0
}
