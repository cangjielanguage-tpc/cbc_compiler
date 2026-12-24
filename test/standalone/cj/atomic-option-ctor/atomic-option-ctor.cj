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
    storeAndLoad()
    swapAndLoad()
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

// CAS checks that store writes the payload itself. Load after a successful CAS
// checks that the raw payload is converted back to the generic Option result.
func storeAndLoad() {
    println("storeAndLoad")
    let first = Marker(10)
    let second = Marker(11)
    let a = AtomicOptionReference<Marker>(first)
    println(a.compareAndSwap(first, None))
    println(a.load())
    a.store(first)
    println(a.compareAndSwap(first, second))
    println(a.load())
    a.store(None)
    println(a.compareAndSwap(None, first))
    println(a.load())
}

// Start with the raw payload written by CAS, then check both the value returned
// by swap and the slot it writes for Some and None.
func swapAndLoad() {
    println("swapAndLoad")
    let first = Marker(20)
    let second = Marker(21)
    let a = AtomicOptionReference<Marker>()
    println(a.compareAndSwap(None, first))
    println(a.swap(second))
    println(a.compareAndSwap(second, None))
    println(a.swap(first))
    println(a.swap(None))
    println(a.compareAndSwap(None, second))
    println(a.load())
}
