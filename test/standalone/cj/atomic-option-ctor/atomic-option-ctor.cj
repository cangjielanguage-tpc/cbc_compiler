import std.sync.*

class Marker <: ToString {
    Marker(let id: Int64) {}
    public override func toString(): String {
        "Marker${id}"
    }
}

class Token <: ToString {
    Token(let id: Int64) {}
    public override func toString(): String {
        "Token${id}"
    }
}

main() {
    defaultCtor()
    swapFromNone()
    casNone()
    secondType()
    0
}

// R1: the default field initializer (None) must not leak a None-carrier
// into the field: load() after the default constructor must return None.
func defaultCtor() {
    println("defaultCtor")
    let a = AtomicOptionReference<Marker>()
    println(a.load())
    a.store(None)
    println(a.load())
}

// R2: the field holds the erased payload word: swapping None out returns
// None (Some(null) is None for the collapsed representation).
func swapFromNone() {
    println("swapFromNone")
    let a = AtomicOptionReference<Marker>()
    println(a.swap(Marker(1)))
    println(a.swap(Marker(2)))
    println(a.load())
}

// R3: CAS compares erased payload words, None == None.
func casNone() {
    println("casNone")
    let a = AtomicOptionReference<Marker>()
    println(a.compareAndSwap(None, Marker(1)))
    println(a.load())
    println(a.compareAndSwap(None, Marker(2)))
}

// R4: a second instantiation of the same generic class def.
func secondType() {
    println("secondType")
    let a = AtomicOptionReference<Token>()
    println(a.load())
    a.store(Token(7))
    println(a.load())
    println(a.swap(None))
    println(a.load())
}
