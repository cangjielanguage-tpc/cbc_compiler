struct Foo<T> {
    Foo(let value: T) {}
}

enum MyOption<T> {
    Some(Foo<T>) | None
}

enum MyOption2<K, V> {
    Some(K) | None
}

interface Roundtrip<T> {
    func optionFoo(x: ?Foo<T>): ?Foo<T>
    func myOption(x: MyOption<T>): MyOption<T>
    func myOptionFoo(x: MyOption<Foo<T>>): MyOption<Foo<T>>
    func myOption2Foo(x: MyOption2<Foo<T>, Int64>): MyOption2<Foo<T>, Int64>
}

class IntRoundtrip <: Roundtrip<Int64> {
    public func optionFoo(x: ?Foo<Int64>): ?Foo<Int64> { x }
    public func myOption(x: MyOption<Int64>): MyOption<Int64> { x }
    public func myOptionFoo(x: MyOption<Foo<Int64>>): MyOption<Foo<Int64>> { x }
    public func myOption2Foo(x: MyOption2<Foo<Int64>, Int64>): MyOption2<Foo<Int64>, Int64> { x }
}

func show(src: Roundtrip<Int64>) {
    for (present in [true, false]) {
        let a: ?Foo<Int64> = if (present) { Some(Foo(51)) } else { None }
        let b: MyOption<Int64> = if (present) { MyOption.Some(Foo(52)) } else { MyOption.None }
        let c: MyOption<Foo<Int64>> = if (present) { MyOption.Some(Foo(Foo(53))) } else { MyOption.None }
        let d: MyOption2<Foo<Int64>, Int64> = if (present) { MyOption2.Some(Foo(54)) } else { MyOption2.None }

        try {
            match (src.optionFoo(a)) {
                case Some(v) => println(v.value)
                case None => println("none")
            }
        } catch (e: Exception) {
            println("optionFoo FAILED: ${e.message}")
        }
        try {
            match (src.myOption(b)) {
                case MyOption.Some(v) => println(v.value)
                case MyOption.None => println("none")
            }
        } catch (e: Exception) {
            println("myOption FAILED: ${e.message}")
        }
        try {
            match (src.myOptionFoo(c)) {
                case MyOption.Some(v) => println(v.value.value)
                case MyOption.None => println("none")
            }
        } catch (e: Exception) {
            println("myOptionFoo FAILED: ${e.message}")
        }
        try {
            match (src.myOption2Foo(d)) {
                case MyOption2.Some(v) => println(v.value)
                case MyOption2.None => println("none")
            }
        } catch (e: Exception) {
            println("myOption2Foo FAILED: ${e.message}")
        }
    }
}

main() {
    show(IntRoundtrip())
    0
}
