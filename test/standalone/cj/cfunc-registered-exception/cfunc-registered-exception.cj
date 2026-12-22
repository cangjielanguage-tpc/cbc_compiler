foreign func callThrowingCallback(callback: CFunc<() -> Int64>): Int64

@C
public func throwingCallback(): Int64 {
    println("CBC CFunc: calling thrower")
    throwFromCallback()
}

func throwFromCallback(): Int64 {
    println("CBC: throwing exception")
    throw IllegalArgumentException("N2I callback exception")
}

func callForeign(): Int64 {
    println("CBC: calling foreign function")
    return unsafe { callThrowingCallback(throwingCallback) }
}

main(): Int64 {
    try {
        callForeign()
        println("CBC: exception was not thrown")
        return 1
    } catch (e: IllegalArgumentException) {
        println("CBC: caught ${e.message}")
        return 0
    }
}
