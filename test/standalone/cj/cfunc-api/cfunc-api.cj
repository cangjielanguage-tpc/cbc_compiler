foreign func callInterpretedCallback(): Int64

@C
public func cfuncN2iCallback(a: Int64, b: Int64): Int64 {
    a - b
}

main(): Int64 {
    let result = unsafe { callInterpretedCallback() }
    println(result)
    if (result == -42) {
        return 0
    }
    return 1
}
