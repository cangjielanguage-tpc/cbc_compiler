func launch(x: Int64, active: Bool): Int64 {
    if (active) {
        let task = spawn { x + 1 }
        return task.get()
    }
    return x
}

func checkTask(i: Int64): Bool {
    let active = (i & 1023) == 0
    return launch(i, active) == (if (active) { i + 1 } else { i })
}

func runIterations(n: Int64): Int64 {
    for (i in 0..n) {
        if (!checkTask(i)) {
            return 1
        }
    }
    return 0
}

main(): Int64 {
    if (runIterations(50000) != 0) { return 1 }
    sleep(Duration.millisecond * 50)
    if (runIterations(100000) != 0) { return 1 }
    println("OK")
    return 0
}
