package default

class Fields {
    let a: Int64
    let b: Int64
    let c: Int64
    let d: Int64
    let e: Int64
    let f: Int64
    let g: Int64
    let h: Int64
    let i: Int64
    let j: Int64
    let k: Int64
    let l: Int64
    let m: Int64
    let n: Int64
    let o: Int64
    let p: Int64

    init(x: Int64) {
        a = x
        b = x + 1
        c = x + 2
        d = x + 3
        e = x + 4
        f = x + 5
        g = x + 6
        h = x + 7
        i = x + 8
        j = x + 9
        k = x + 10
        l = x + 11
        m = x + 12
        n = x + 13
        o = x + 14
        p = x + 15
    }
}

func pressure4(x: Fields): Int64 {
    let a = x.a
    let b = x.b
    let c = x.c
    let d = x.d
    a * b + c * d
}

func pressure16(x: Fields): Int64 {
    let a = x.a
    let b = x.b
    let c = x.c
    let d = x.d
    let e = x.e
    let f = x.f
    let g = x.g
    let h = x.h
    let i = x.i
    let j = x.j
    let k = x.k
    let l = x.l
    let m = x.m
    let n = x.n
    let o = x.o
    let p = x.p
    a * b + c * d + e * f + g * h + i * j + k * l + m * n + o * p
}

main(): Int64 {
    let x = Fields(1)
    println(pressure4(x))
    println(pressure16(x))
    0
}
