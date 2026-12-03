class Ref {
    Ref(let value: Int64) {}
}

struct Foo<T> {
    Foo(let value: T) {}
}

interface Identity<T> {
    func echo(x: T): T
}

class GenericIdentity<T> <: Identity<T> {
    public func echo(x: T): T { x }
}

func showInt(src: Identity<Int64>) { println(src.echo(64)) }

func showRecord(src: Identity<Foo<Int64>>) { println(src.echo(Foo(65)).value) }

func showRef(src: Identity<Ref>) { println(src.echo(Ref(66)).value) }

func showOption(src: Identity<Option<Int64>>) {
    println(src.echo(Some(67)).getOrDefault({ => -1 }))
    println(src.echo(None).getOrDefault({ => -1 }))
}

func showRefOption(src: Identity<Option<Ref>>) {
    match (src.echo(Some(Ref(68)))) {
        case Some(v) => println(v.value)
        case None => println("WRONG")
    }
    match (src.echo(None)) {
        case Some(_) => println("WRONG")
        case None => println("identity none")
    }
}

main() {
    showInt(GenericIdentity<Int64>())
    showRecord(GenericIdentity<Foo<Int64>>())
    showRef(GenericIdentity<Ref>())
    showOption(GenericIdentity<Option<Int64>>())
    showRefOption(GenericIdentity<Option<Ref>>())
    0
}
