func checkedLeaf(value: Int64): Int64 {
    return value + 1
}

@OverflowWrapping
func nestedCall(value: Int64): Int64 {
    return checkedLeaf(value) + 2
}

func runIterations(n: Int64): Int64 {
    for (iteration in 0..n) {
        let value = iteration & 7
        if (nestedCall(value) != value + 3) {
            return 1
        }
    }
    return 0
}

main(): Int64 {
    if (runIterations(50000) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    if (runIterations(500000) != 0) { return 1 }
    println("OK")
    return 0
}
