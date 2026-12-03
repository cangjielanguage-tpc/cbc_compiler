struct Foo<T> {
    let value: T
    Foo(value: T) { this.value = value }
}

enum MyOption<T> {
    Some(Foo<T>) | None
}

enum MyOption2<K, V> {
    Some(K) | None
}

// Nonvirtual controls: the same shapes cross a generic call boundary.
func option<T>(x: ?T): ?T { x }

func optionFoo<T>(x: ?Foo<T>): ?Foo<T> { x }

func myOption<T>(x: MyOption<T>): MyOption<T> { x }

func myOptionFoo<T>(x: MyOption<Foo<T>>): MyOption<Foo<T>> { x }

func myOption2<T>(x: MyOption2<T, Int64>): MyOption2<T, Int64> { x }

func myOption2Foo<T>(x: MyOption2<Foo<T>, Int64>): MyOption2<Foo<T>, Int64> { x }

main() {
    for (present in [true, false]) {
        let a: ?Int64 = if (present) { Some(11) } else { None }
        let b: ?Foo<Int64> = if (present) { Some(Foo(12)) } else { None }
        let c: MyOption<Int64> = if (present) { MyOption.Some(Foo(13)) } else { MyOption.None }
        let d: MyOption<Foo<Int64>> = if (present) { MyOption.Some(Foo(Foo(14))) } else { MyOption.None }
        let e: MyOption2<Int64, Int64> = if (present) { MyOption2.Some(15) } else { MyOption2.None }
        let f: MyOption2<Foo<Int64>, Int64> = if (present) { MyOption2.Some(Foo(16)) } else { MyOption2.None }

        println("Option<T>: ${option(a).getOrDefault({ => -1 })}")
        println("Option<Foo<T>>: ${optionFoo(b).getOrDefault({ => Foo(-1) }).value}")
        let cv = match (myOption(c)) {
            case MyOption.Some(v) => v.value
            case MyOption.None => -1
        }
        println("MyOption<T>: ${cv}")
        let dv = match (myOptionFoo(d)) {
            case MyOption.Some(v) => v.value.value
            case MyOption.None => -1
        }
        println("MyOption<Foo<T>>: ${dv}")
        let ev = match (myOption2(e)) {
            case MyOption2.Some(v) => v
            case MyOption2.None => -1
        }
        println("MyOption2<T, Int64>: ${ev}")
        let fv = match (myOption2Foo(f)) {
            case MyOption2.Some(v) => v.value
            case MyOption2.None => -1
        }
        println("MyOption2<Foo<T>, Int64>: ${fv}")
    }
    0
}
